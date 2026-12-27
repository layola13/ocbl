/* fast_kernel.c -- --fast drawing mode (upstream render/draw.rt
 * counterpart): rasterization, no rays.  8 subsamples per pixel
 * (depth + triangle id + barycentrics), shadow maps with PCF
 * soft shadows per light, hemisphere environment from the world
 * plus light-derived ambient (the room lamps of draw.rt, here
 * folded into a directional ambient table), screen-space ambient
 * occlusion + contact shadow (SSAO: depth-neighbour taps darken
 * corners / furniture bases / wall-floor junctions -- the cheap
 * fake shadow; BOB_FAST_AO=0 disables, =<float> sets strength,
 * default 0.6), screen-space glass
 * refraction, pthreads row bands (deterministic: bands are
 * disjoint and every subsample is independent of thread count).
 * No true GI, motion blur, depth of field, snow or rain: the
 * caller warns loudly, as upstream does.
 *
 * Layout (all float arrays from OCaml):
 *  tris:   19/tri  pos9 normal9 mat
 *  mats:   14/mat  color3 metal rough emissive3 emit transmission
 *                  alpha color2_3
 *  lights: 15/light kind pos3 dir3 color3 power size size2 angle
 *                  radius
 *  params: w h eye3 right3 up3 fwd3 tan_half aspect ortho_h
 *          ground_z ground_on ground_color3 ground_rough
 *          world_top3 horizon3 bottom3 strength sun_dir3
 *          sun_strength sun_color3 exposure transparent threads
 *          ambient_scale
 * Output: RGB bytes (RGBA when transparent). */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <pthread.h>
#include <stdio.h>
#include <time.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>

typedef struct { float x, y, z; } V3;
static V3 v3(float x, float y, float z) { V3 r = {x, y, z}; return r; }
static V3 vadd(V3 a, V3 b) { return v3(a.x+b.x, a.y+b.y, a.z+b.z); }
static V3 vsub(V3 a, V3 b) { return v3(a.x-b.x, a.y-b.y, a.z-b.z); }
static V3 vmul(V3 a, float s) { return v3(a.x*s, a.y*s, a.z*s); }
static V3 vmulv(V3 a, V3 b) { return v3(a.x*b.x, a.y*b.y, a.z*b.z); }
static float vdot(V3 a, V3 b) { return a.x*b.x + a.y*b.y + a.z*b.z; }
static V3 vcross(V3 a, V3 b) {
  return v3(a.y*b.z-a.z*b.y, a.z*b.x-a.x*b.z, a.x*b.y-a.y*b.x);
}
static float vlen(V3 a) { return sqrtf(vdot(a, a)); }
static V3 vnorm(V3 a) {
  float l = vlen(a);
  return l > 0 ? vmul(a, 1.0f/l) : a;
}
static float clampf(float x, float lo, float hi) {
  return x < lo ? lo : x > hi ? hi : x;
}

#define TRI_STRIDE 19
#define MAT_STRIDE 14
#define LIGHT_STRIDE 15
#define INST_STRIDE 21 /* + bbox lo3 hi3 */
#define MAX_LIGHTS 8
#define SHADOW_N 512

typedef struct {
  const float *tris; int ntris;
  const float *mats; int nmats;
  const float *lights; int nlights;
  const float *insts; int ninsts; /* 15/inst: start count mat mat12 */
  int *inst_id;
  int w, h;
  V3 eye, right, up, fwd;
  float tan_half, aspect, ortho_h;
  float ground_z; int ground_on; V3 ground_color; float ground_rough;
  V3 wtop, whor, wbot; float wstrength;
  V3 sun_dir; float sun_strength; V3 sun_color;
  float exposure; int transparent; float ambient_scale;
  float ao_strength; /* SSAO/contact-shadow strength 0..1 */
  float shift_y; /* shift lens: principal-point offset / half-h */
  /* subsample buffers: 8 per pixel */
  float *depth;      /* 1/z, 0 = empty */
  int *tri_id;       /* -1 empty, -2 ground */
  float *bary;       /* 2 per subsample */
  float *shadow[MAX_LIGHTS];
  V3 sh_eye[MAX_LIGHTS], sh_right[MAX_LIGHTS], sh_up[MAX_LIGHTS],
     sh_fwd[MAX_LIGHTS];
  float sh_half[MAX_LIGHTS], sh_near[MAX_LIGHTS], sh_far[MAX_LIGHTS];
  /* per-light constants hoisted out of shade_point (was:
     vnorm + cosf per pixel per light) */
  int lkind[MAX_LIGHTS]; V3 lpos[MAX_LIGHTS], ldir[MAX_LIGHTS],
     lcol[MAX_LIGHTS]; float lpower[MAX_LIGHTS], lsize[MAX_LIGHTS],
     louter[MAX_LIGHTS];
  int sh_ok[MAX_LIGHTS];
  const float *sky; int sky_w, sky_h;
  float sky_rot, sky_blend; /* equirect panorama, rot in turns */
  unsigned char *out;
  float *hdr;        /* linear rgb per pixel, for glass pass */
  float *izmax;      /* per-pixel max subsample depth (AO taps) */
  int glass_only;    /* shade pass 2: skip non-glass pixels */
  int ss;            /* subsamples/pixel 1..8 (BOB_FAST_SS) */
  V3 sky_axis[6];    /* ambient sky for axis normals, cached */
} Fast;

/* 8 subsample offsets (deterministic, upstream-like spread) */
static const float SUB[8][2] = {
  {0.125f,0.375f},{0.375f,0.875f},{0.625f,0.125f},{0.875f,0.625f},
  {0.375f,0.125f},{0.875f,0.375f},{0.125f,0.625f},{0.625f,0.875f}
};

typedef struct { Fast *f; int y0, y1, pass; } Band;

/* Project a world point: returns screen x,y (pixels) and 1/z. */
static int project(Fast *f, V3 p, float *sx, float *sy, float *iz) {
  V3 q = vsub(p, f->eye);
  float z = vdot(q, f->fwd);
  if (f->ortho_h > 0) {
    float s = (float)f->h / (2.0f * f->ortho_h);
    *sx = f->w * 0.5f + vdot(q, f->right) * s;
    *sy = f->h * 0.5f - vdot(q, f->up) * s + f->shift_y * f->h * 0.5f;
    *iz = 1.0f - z * 0.001f;
    return 1;
  }
  if (z < 1e-4f) return 0;
  float s = (float)f->h * 0.5f / (f->tan_half * z);
  *sx = f->w * 0.5f + vdot(q, f->right) * s;
  *sy = f->h * 0.5f - vdot(q, f->up) * s + f->shift_y * f->h * 0.5f;
  *iz = 1.0f / z;
  return 1;
}

static V3 xform_p(const float *a, V3 q) {
  if (!a) return q;
  return v3(a[0]*q.x+a[1]*q.y+a[2]*q.z+a[3],
            a[4]*q.x+a[5]*q.y+a[6]*q.z+a[7],
            a[8]*q.x+a[9]*q.y+a[10]*q.z+a[11]);
}
static V3 xform_n(const float *a, V3 q) {
  if (!a) return q;
  return vnorm(v3(a[0]*q.x+a[1]*q.y+a[2]*q.z,
                  a[4]*q.x+a[5]*q.y+a[6]*q.z,
                  a[8]*q.x+a[9]*q.y+a[10]*q.z));
}
/* frustum planes from camera: normal, d (inside: n.p + d >= 0) */
static void frustum_planes(Fast *f, float pl[6][4]) {
  float th = f->tan_half, ta = th * f->aspect;
  V3 dirs[4] = {
    vnorm(vadd(f->fwd, vmul(f->right, -ta))),
    vnorm(vadd(f->fwd, vmul(f->right, ta))),
    vnorm(vadd(f->fwd, vmul(f->up, -th))),
    vnorm(vadd(f->fwd, vmul(f->up, th))) };
  V3 ns[4] = { vcross(dirs[0], f->up), vcross(f->up, dirs[1]),
               vcross(f->right, dirs[2]), vcross(dirs[3], f->right) };
  for (int i = 0; i < 4; i++) {
    V3 n = vnorm(ns[i]);
    if (vdot(n, f->fwd) < 0) n = vmul(n, -1.0f);
    /* side planes pass through eye, inward normal has
       positive dot with fwd after the flip check below */
    pl[i][0]=n.x; pl[i][1]=n.y; pl[i][2]=n.z;
    pl[i][3]=-vdot(n, f->eye);
  }
  /* verify centre of view is inside; flip if not */
  V3 c = vadd(f->eye, vmul(f->fwd, 10.0f));
  for (int i = 0; i < 4; i++) {
    float d = pl[i][0]*c.x+pl[i][1]*c.y+pl[i][2]*c.z+pl[i][3];
    if (d < 0) { pl[i][0]*=-1; pl[i][1]*=-1; pl[i][2]*=-1; pl[i][3]*=-1; }
  }
  pl[4][0]=f->fwd.x; pl[4][1]=f->fwd.y; pl[4][2]=f->fwd.z;
  pl[4][3]=-vdot(f->fwd, f->eye) - 0.01f;
  pl[5][0]=-f->fwd.x; pl[5][1]=-f->fwd.y; pl[5][2]=-f->fwd.z;
  pl[5][3]=vdot(f->fwd, f->eye) + 1000.0f;
}
static int bbox_outside(float pl[6][4], V3 lo, V3 hi) {
  for (int i = 0; i < 6; i++) {
    V3 pv = v3(pl[i][0] > 0 ? hi.x : lo.x,
               pl[i][1] > 0 ? hi.y : lo.y,
               pl[i][2] > 0 ? hi.z : lo.z);
    if (pl[i][0]*pv.x+pl[i][1]*pv.y+pl[i][2]*pv.z+pl[i][3] < 0)
      return 1;
  }
  return 0;
}
static void raster_band(void *arg) {
  Band *b = arg; Fast *f = b->f;
  float pl[6][4]; frustum_planes(f, pl);
  for (int ii = 0; ii < f->ninsts; ii++) {
   const float *inst = f->insts + (size_t)ii * INST_STRIDE;
   int tstart = (int)inst[0], tcount = (int)inst[1];
   const float *xa = inst + 3;
   int identity = xa[0]==1 && xa[5]==1 && xa[10]==1
     && xa[1]==0 && xa[2]==0 && xa[3]==0 && xa[4]==0 && xa[6]==0
     && xa[7]==0 && xa[8]==0 && xa[9]==0 && xa[11]==0;
   if (identity) xa = NULL;
   /* instance bbox frustum cull (bbox precomputed) */
   if (tcount > 0 && f->ortho_h <= 0
       && bbox_outside(pl, v3(inst[15],inst[16],inst[17]),
                       v3(inst[18],inst[19],inst[20])))
     continue;
   /* screen-bbox cull: each band otherwise re-projects every
    * tri of every instance; skip instances whose bbox misses
    * this band's rows (or the screen) entirely */
   if (tcount > 0) {
     float mnx=1e30f,mxx=-1e30f,mny=1e30f,mxy=-1e30f; int okc=1;
     for (int cix = 0; cix < 8 && okc; cix++) {
       V3 q = v3(cix&1?inst[18]:inst[15], cix&2?inst[19]:inst[16],
                 cix&4?inst[20]:inst[17]);
       float sx, sy, iz;
       if (!project(f, q, &sx, &sy, &iz)) { okc = 0; break; }
       mnx=fminf(mnx,sx); mxx=fmaxf(mxx,sx);
       mny=fminf(mny,sy); mxy=fmaxf(mxy,sy);
     }
     if (okc && (mxy < b->y0 || mny >= b->y1 || mxx < 0 || mnx >= f->w))
       continue;
   }
   /* glass is per-instance (one material): hoist out of tri loop */
   { const float *m = f->mats + (size_t)(int)inst[2] * MAT_STRIDE;
     int glass = m[9] > 0.01f || m[10] < 0.99f;
     if ((b->pass == 0 && glass) || (b->pass == 1 && !glass))
       continue; }
  for (int ti = tstart; ti < tstart + tcount; ti++) {
    const float *t = f->tris + (size_t)ti * TRI_STRIDE;
    /* near-plane clip: a big floor/wall tri with a vertex
       behind the eye must still draw its visible part
       (first-person walkthrough).  Clip polygon in world
       space against dot(p-eye,fwd) >= 0.02, carrying the
       original barycentric weights for shading. */
    V3 cp[5]; float cwgt[5][3]; int cn = 3;
    for (int k = 0; k < 3; k++) {
      cp[k] = xform_p(xa, v3(t[k*3], t[k*3+1], t[k*3+2]));
      cwgt[k][0] = k == 0; cwgt[k][1] = k == 1; cwgt[k][2] = k == 2;
    }
    if (f->ortho_h <= 0) {
      V3 op[5]; float ow[5][3]; int on = 0;
      for (int k = 0; k < cn; k++) {
        int k2 = (k + 1) % cn;
        float d0 = vdot(vsub(cp[k], f->eye), f->fwd) - 0.02f;
        float d1 = vdot(vsub(cp[k2], f->eye), f->fwd) - 0.02f;
        if (d0 >= 0) {
          op[on] = cp[k];
          ow[on][0]=cwgt[k][0]; ow[on][1]=cwgt[k][1]; ow[on][2]=cwgt[k][2];
          on++;
        }
        if ((d0 >= 0) != (d1 >= 0)) {
          float u = d0 / (d0 - d1);
          op[on] = vadd(cp[k], vmul(vsub(cp[k2], cp[k]), u));
          for (int j = 0; j < 3; j++)
            ow[on][j] = cwgt[k][j] + (cwgt[k2][j]-cwgt[k][j]) * u;
          on++;
        }
      }
      cn = on;
      for (int k = 0; k < cn; k++) {
        cp[k] = op[k];
        cwgt[k][0]=ow[k][0]; cwgt[k][1]=ow[k][1]; cwgt[k][2]=ow[k][2];
      }
      if (cn < 3) continue;
    }
    for (int fan = 1; fan + 1 < cn; fan++) {
    int idx3[3] = {0, fan, fan + 1};
    V3 p[3]; float sx[3], sy[3], iz[3]; float vw[3][3];
    int ok = 1;
    for (int k = 0; k < 3; k++) {
      p[k] = cp[idx3[k]];
      vw[k][0]=cwgt[idx3[k]][0]; vw[k][1]=cwgt[idx3[k]][1];
      vw[k][2]=cwgt[idx3[k]][2];
      if (!project(f, p[k], &sx[k], &sy[k], &iz[k])) ok = 0;
    }
    if (!ok) continue;
    float minx = fminf(sx[0], fminf(sx[1], sx[2]));
    float maxx = fmaxf(sx[0], fmaxf(sx[1], sx[2]));
    float miny = fminf(sy[0], fminf(sy[1], sy[2]));
    float maxy = fmaxf(sy[0], fmaxf(sy[1], sy[2]));
    int x0 = (int)floorf(minx), x1 = (int)ceilf(maxx);
    int y0 = (int)floorf(miny), y1 = (int)ceilf(maxy);
    if (x1 < 0 || y1 < b->y0 || x0 >= f->w || y0 >= b->y1) continue;
    x0 = x0 < 0 ? 0 : x0; x1 = x1 >= f->w ? f->w - 1 : x1;
    y0 = y0 < b->y0 ? b->y0 : y0; y1 = y1 >= b->y1 ? b->y1 - 1 : y1;
    float area = (sx[1]-sx[0])*(sy[2]-sy[0])
               - (sy[1]-sy[0])*(sx[2]-sx[0]);
    if (fabsf(area) < 1e-9f) continue;
    float inv_area = 1.0f / area;
    /* edge functions: w0/w1 linear in px,py; incremental */
    float dw0x = (sy[1]-sy[2]) * inv_area;
    float dw0y = (sx[2]-sx[1]) * inv_area;
    float dw1x = (sy[2]-sy[0]) * inv_area;
    float dw1y = (sx[0]-sx[2]) * inv_area;
    float so0[8], so1[8];
    for (int s = 0; s < f->ss; s++) {
      so0[s] = SUB[s][0]*dw0x + SUB[s][1]*dw0y;
      so1[s] = SUB[s][0]*dw1x + SUB[s][1]*dw1y;
    }
    float rw0 = ((sx[1]-x0)*(sy[2]-y0)
                - (sy[1]-y0)*(sx[2]-x0)) * inv_area;
    float rw1 = ((sx[2]-x0)*(sy[0]-y0)
                - (sy[2]-y0)*(sx[0]-x0)) * inv_area;
    for (int y = y0; y <= y1; y++, rw0 += dw0y, rw1 += dw1y) {
      float cw0 = rw0, cw1 = rw1;
      for (int x = x0; x <= x1; x++, cw0 += dw0x, cw1 += dw1x) {
        size_t base = ((size_t)y * f->w + x) * 8;
        for (int s = 0; s < f->ss; s++) {
          float w0 = cw0 + so0[s];
          float w1 = cw1 + so1[s];
          float w2 = 1.0f - w0 - w1;
          if (w0 < -1e-6f || w1 < -1e-6f || w2 < -1e-6f) continue;
          float d = w0*iz[0] + w1*iz[1] + w2*iz[2];
          if (d > f->depth[base+s]) {
            f->depth[base+s] = d;
            f->tri_id[base+s] = ti;
            f->inst_id[base+s] = ii;
            f->bary[(base+s)*2] =
              w0*vw[0][1] + w1*vw[1][1] + w2*vw[2][1];
            f->bary[(base+s)*2+1] =
              w0*vw[0][2] + w1*vw[1][2] + w2*vw[2][2];
          }
        }
      }
    }
    } /* fan */
  }
  }
  /* ground plane as one big quad in pass 0 */
  if (b->pass == 0 && f->ground_on && !f->transparent) {
    float R = 200.0f;
    V3 c = f->eye; c.z = f->ground_z;
    V3 quad[4] = { v3(c.x-R,c.y-R,f->ground_z), v3(c.x+R,c.y-R,f->ground_z),
                   v3(c.x+R,c.y+R,f->ground_z), v3(c.x-R,c.y+R,f->ground_z) };
    /* two triangles through the same raster path by hand */
    for (int tri = 0; tri < 2; tri++) {
      int idx[3] = {0, 1, 2};
      if (tri) { idx[0]=0; idx[1]=2; idx[2]=3; }
      float sx[3], sy[3], iz[3]; int ok = 1;
      for (int k = 0; k < 3; k++)
        if (!project(f, quad[idx[k]], &sx[k], &sy[k], &iz[k])) ok = 0;
      if (!ok) continue;
      float area = (sx[1]-sx[0])*(sy[2]-sy[0])
                 - (sy[1]-sy[0])*(sx[2]-sx[0]);
      if (fabsf(area) < 1e-9f) continue;
      float inv_area = 1.0f / area;
      int x0 = 0, x1 = f->w - 1, y0 = b->y0, y1 = b->y1 - 1;
      for (int y = y0; y <= y1; y++)
        for (int x = x0; x <= x1; x++) {
          size_t base = ((size_t)y * f->w + x) * 8;
          for (int s = 0; s < f->ss; s++) {
            float px = x + SUB[s][0], py = y + SUB[s][1];
            float w0 = ((sx[1]-px)*(sy[2]-py)
                      - (sy[1]-py)*(sx[2]-px)) * inv_area;
            float w1 = ((sx[2]-px)*(sy[0]-py)
                      - (sy[2]-py)*(sx[0]-px)) * inv_area;
            float w2 = 1.0f - w0 - w1;
            if (w0 < -1e-6f || w1 < -1e-6f || w2 < -1e-6f) continue;
            float d = w0*iz[0] + w1*iz[1] + w2*iz[2];
            if (d > f->depth[base+s]) {
              f->depth[base+s] = d;
              f->tri_id[base+s] = -2;
              f->bary[(base+s)*2] = w1;
              f->bary[(base+s)*2+1] = w2;
            }
          }
        }
    }
  }
}

static void *band_thread(void *arg) {
  raster_band(arg);
  return NULL;
}

static void run_bands(Fast *f, int pass, int nthreads) {
  if (nthreads < 1) nthreads = 1;
  if (nthreads > 16) nthreads = 16;
  Band bands[16]; pthread_t th[16];
  int rows = (f->h + nthreads - 1) / nthreads;
  for (int i = 0; i < nthreads; i++) {
    bands[i].f = f; bands[i].pass = pass;
    bands[i].y0 = i * rows;
    bands[i].y1 = bands[i].y0 + rows;
    if (bands[i].y1 > f->h) bands[i].y1 = f->h;
    if (bands[i].y0 > f->h) bands[i].y0 = f->h;
  }
  if (nthreads == 1) { raster_band(&bands[0]); return; }
  for (int i = 0; i < nthreads; i++)
    pthread_create(&th[i], NULL, band_thread, &bands[i]);
  for (int i = 0; i < nthreads; i++) pthread_join(th[i], NULL);
}

/* shadow maps: orthographic depth from each light */
typedef struct { Fast *f; int li, y0, y1; } ShadowBand;
static void shadow_band(void *arg) {
  ShadowBand *b = arg; Fast *f = b->f; int li = b->li;
  V3 eye = f->sh_eye[li], right = f->sh_right[li];
  V3 up = f->sh_up[li], dir = f->sh_fwd[li];
  float half = f->sh_half[li];
  for (int ii = 0; ii < f->ninsts; ii++) {
   const float *inst = f->insts + (size_t)ii * INST_STRIDE;
   int tstart = (int)inst[0], tcount = (int)inst[1];
   const float *xa = inst + 3;
   int identity = xa[0]==1 && xa[5]==1 && xa[10]==1
     && xa[1]==0 && xa[2]==0 && xa[3]==0 && xa[4]==0 && xa[6]==0
     && xa[7]==0 && xa[8]==0 && xa[9]==0 && xa[11]==0;
   if (identity) xa = NULL;
   {
     const float *m0 = f->mats + (size_t)(int)inst[2] * MAT_STRIDE;
     if (m0[9] > 0.01f || m0[10] < 0.5f) continue;
     if ((m0[5]+m0[6]+m0[7]) * m0[8] > 0.01f) continue;
   }
  for (int ti = tstart; ti < tstart + tcount; ti++) {
    const float *t = f->tris + (size_t)ti * TRI_STRIDE;
    float sx[3], sy[3], sz[3];
    for (int k = 0; k < 3; k++) {
      V3 q = vsub(xform_p(xa, v3(t[k*3], t[k*3+1], t[k*3+2])), eye);
      sx[k] = (vdot(q, right) / half * 0.5f + 0.5f) * SHADOW_N;
      sy[k] = (0.5f - vdot(q, up) / half * 0.5f) * SHADOW_N;
      sz[k] = vdot(q, dir);
    }
    if (fmaxf(sz[0], fmaxf(sz[1], sz[2])) < 0.02f) continue;
    float area = (sx[1]-sx[0])*(sy[2]-sy[0])
               - (sy[1]-sy[0])*(sx[2]-sx[0]);
    if (fabsf(area) < 1e-9f) continue;
    float inv = 1.0f / area;
    int x0 = (int)floorf(fminf(sx[0], fminf(sx[1], sx[2])));
    int x1 = (int)ceilf(fmaxf(sx[0], fmaxf(sx[1], sx[2])));
    int y0 = (int)floorf(fminf(sy[0], fminf(sy[1], sy[2])));
    int y1 = (int)ceilf(fmaxf(sy[0], fmaxf(sy[1], sy[2])));
    x0 = x0 < 0 ? 0 : x0; x1 = x1 >= SHADOW_N ? SHADOW_N-1 : x1;
    y0 = y0 < b->y0 ? b->y0 : y0; y1 = y1 >= b->y1 ? b->y1-1 : y1;
    if (y1 < y0 || x1 < x0) continue;
    float dw0x = (sy[1]-sy[2]) * inv, dw0y = (sx[2]-sx[1]) * inv;
    float dw1x = (sy[2]-sy[0]) * inv, dw1y = (sx[0]-sx[2]) * inv;
    float rw0 = ((sx[1]-x0-0.5f)*(sy[2]-y0-0.5f)
                - (sy[1]-y0-0.5f)*(sx[2]-x0-0.5f)) * inv;
    float rw1 = ((sx[2]-x0-0.5f)*(sy[0]-y0-0.5f)
                - (sy[2]-y0-0.5f)*(sx[0]-x0-0.5f)) * inv;
    for (int y = y0; y <= y1; y++, rw0 += dw0y, rw1 += dw1y) {
      float cw0 = rw0, cw1 = rw1;
      for (int x = x0; x <= x1; x++, cw0 += dw0x, cw1 += dw1x) {
        float w0 = cw0, w1 = cw1;
        float w2 = 1.0f - w0 - w1;
        if (w0 < 0 || w1 < 0 || w2 < 0) continue;
        float z = w0*sz[0] + w1*sz[1] + w2*sz[2];
        float *cell = &f->shadow[li][(size_t)y * SHADOW_N + x];
        if (*cell == 0 || z < *cell) *cell = z;
      }
    }
  }
  }
}


static void *shadow_thread(void *arg) { shadow_band(arg); return NULL; }
static void build_shadow(Fast *f, int li, V3 lo, V3 hi, int nthreads) {
  const float *L = f->lights + (size_t)li * LIGHT_STRIDE;
  int kind = (int)L[0];
  V3 pos = v3(L[1], L[2], L[3]);
  V3 dir = vnorm(v3(L[4], L[5], L[6]));
  V3 center = vmul(vadd(lo, hi), 0.5f);
  float radius = fmaxf(vlen(vsub(hi, lo)) * 0.5f, 0.1f);
  V3 eye;
  if (kind == 0) { /* sun: dir is direction of travel */
    eye = vsub(center, vmul(dir, radius * 2.0f));
  } else {
    eye = pos;
    dir = vnorm(vsub(center, pos));
    if (vlen(dir) == 0) dir = v3(0, 0, -1);
  }
  V3 right = vcross(dir, v3(0, 0, 1));
  if (vlen(right) < 1e-6f) right = v3(1, 0, 0);
  right = vnorm(right);
  V3 up = vcross(right, dir);
  f->sh_eye[li] = eye; f->sh_right[li] = right;
  f->sh_up[li] = up; f->sh_fwd[li] = dir;
  f->sh_half[li] = radius * 1.2f;
  f->sh_near[li] = 0.01f;
  f->sh_far[li] = radius * 4.0f + vlen(vsub(center, eye));
  f->shadow[li] = calloc((size_t)SHADOW_N * SHADOW_N, sizeof(float));
  f->sh_ok[li] = f->shadow[li] != NULL;
  if (!f->sh_ok[li]) return;
  float half = f->sh_half[li];
  if (nthreads < 1) nthreads = 1;
  if (nthreads > 16) nthreads = 16;
  ShadowBand bands[16]; pthread_t th[16];
  int rows = (SHADOW_N + nthreads - 1) / nthreads;
  for (int i = 0; i < nthreads; i++) {
    bands[i].f = f; bands[i].li = li;
    bands[i].y0 = i * rows; bands[i].y1 = bands[i].y0 + rows;
    if (bands[i].y1 > SHADOW_N) bands[i].y1 = SHADOW_N;
    if (bands[i].y0 > SHADOW_N) bands[i].y0 = SHADOW_N;
  }
  if (nthreads == 1) { shadow_band(&bands[0]); return; }
  for (int i = 0; i < nthreads; i++)
    pthread_create(&th[i], NULL, shadow_thread, &bands[i]);
  for (int i = 0; i < nthreads; i++) pthread_join(th[i], NULL);
}

static float shadow_factor(Fast *f, int li, V3 p, float soft) {
  if (!f->sh_ok[li]) return 1.0f;
  V3 q = vsub(p, f->sh_eye[li]);
  float half = f->sh_half[li];
  float u = (vdot(q, f->sh_right[li]) / half * 0.5f + 0.5f) * SHADOW_N;
  float v = (0.5f - vdot(q, f->sh_up[li]) / half * 0.5f) * SHADOW_N;
  float z = vdot(q, f->sh_fwd[li]);
  if (u < 0 || v < 0 || u >= SHADOW_N || v >= SHADOW_N) return 1.0f;
  float bias = 0.01f + half * 0.01f;
  int rad = soft > 0.5f ? 2 : 1;
  int sum = 0;
  int cx = (int)u, cy = (int)v;
  float zb = z - bias;
  for (int dy = -rad; dy <= rad; dy++) {
    int y = cy + dy;
    const float *row = (y >= 0 && y < SHADOW_N)
      ? f->shadow[li] + (size_t)y * SHADOW_N : NULL;
    for (int dx = -rad; dx <= rad; dx++) {
      int x = cx + dx;
      if (!row || x < 0 || x >= SHADOW_N) { sum++; continue; }
      float d = row[x];
      sum += (d == 0 || zb <= d);
    }
  }
  return sum / (float)((2*rad+1) * (2*rad+1));
}

static V3 sky_color_k(Fast *f, V3 dir, float k_scale) {
  float t = clampf(dir.z * 0.5f + 0.5f, 0, 1);
  V3 c = t > 0.5f
    ? vadd(vmul(f->whor, 2-2*t), vmul(f->wtop, 2*t-1))
    : vadd(vmul(f->wbot, 1-2*t), vmul(f->whor, 2*t));
  c = vmul(c, f->wstrength);
  if (f->sky_w > 0 && f->sky_blend > 0.001f) {
    /* equirectangular panorama, bilinear, u wraps */
    float u = atan2f(dir.y, dir.x) / 6.2831853f + 0.5f + f->sky_rot;
    float v = acosf(clampf(dir.z, -1, 1)) / 3.14159265f;
    u -= floorf(u);
    float fx = u * f->sky_w - 0.5f;
    float fy = clampf(v, 0, 1) * f->sky_h - 0.5f;
    int x0 = (int)floorf(fx), y0 = (int)floorf(fy);
    float tx = fx - x0, ty = fy - y0;
    int xa = ((x0 % f->sky_w) + f->sky_w) % f->sky_w;
    int xb = (xa + 1) % f->sky_w;
    int ya = y0 < 0 ? 0 : y0 >= f->sky_h ? f->sky_h - 1 : y0;
    int yb = ya + 1 >= f->sky_h ? f->sky_h - 1 : ya + 1;
    const float *p00 = f->sky + ((size_t)ya * f->sky_w + xa) * 3;
    const float *p10 = f->sky + ((size_t)ya * f->sky_w + xb) * 3;
    const float *p01 = f->sky + ((size_t)yb * f->sky_w + xa) * 3;
    const float *p11 = f->sky + ((size_t)yb * f->sky_w + xb) * 3;
    V3 img = v3(0,0,0);
    img.x = (p00[0]*(1-tx)+p10[0]*tx)*(1-ty)
          + (p01[0]*(1-tx)+p11[0]*tx)*ty;
    img.y = (p00[1]*(1-tx)+p10[1]*tx)*(1-ty)
          + (p01[1]*(1-tx)+p11[1]*tx)*ty;
    img.z = (p00[2]*(1-tx)+p10[2]*tx)*(1-ty)
          + (p01[2]*(1-tx)+p11[2]*tx)*ty;
    img = vmul(img, f->wstrength);
    float k = clampf(f->sky_blend * k_scale, 0, 1);
    c = vadd(vmul(c, 1-k), vmul(img, k));
  }
  return c;
}

static float aces(float x) {
  x = fmaxf(x, 0);
  return clampf(x * (2.51f*x + 0.03f) / (x * (2.43f*x + 0.59f) + 0.14f),
                0, 1);
}
static unsigned char to_byte(float linear, float exposure) {
  float c = aces(linear * exposure);
  c = c > 0 ? exp2f(log2f(c) * (1.0f/2.2f)) : 0;
  return (unsigned char)(clampf(c, 0, 1) * 255.0f + 0.5f);
}

typedef struct { Fast *f; int y0, y1; } ShadeBand;

/* Screen-space AO + contact shadow from the subsample depth
 * buffer (iz: larger = closer, both perspective 1/z and ortho
 * 1-0.001*z_along).  Neighbour pixels closer than the centre by
 * 2cm..1.2m occlude: tight taps = contact shadow at furniture
 * bases, wide taps = corner AO.  Returns 1 (open) .. ~0.35. */
static float ssao_factor(Fast *f, int x, int y) {
  if (f->ao_strength <= 0) return 1.0f;
  float izc = f->izmax[(size_t)y * f->w + x];
  if (izc <= 0) return 1.0f;
  float dc = f->ortho_h > 0 ? (1.0f - izc) / 0.001f : 1.0f / izc;
  /* Wide multi-ring taps: at 720px a room corner / furniture base
   * shadow must span tens of pixels to read at all.  Rings at
   * 3/7/14/24/36 px = contact -> corner -> ceiling-edge AO. */
  static const int TAPS[40][2] = {
    {3,0},{-3,0},{0,3},{0,-3},{3,3},{-3,-3},{3,-3},{-3,3},
    {7,0},{-7,0},{0,7},{0,-7},{7,7},{-7,-7},{7,-7},{-7,7},
    {14,0},{-14,0},{0,14},{0,-14},{10,10},{-10,-10},{10,-10},{-10,10},
    {24,0},{-24,0},{0,24},{0,-24},{17,17},{-17,-17},{17,-17},{-17,17},
    {36,0},{-36,0},{0,36},{0,-36},{25,25},{-25,-25},{25,-25},{-25,25}};
  float occ = 0, wsum = 0;
  for (int i = 0; i < 40; i++) {
    int nx = x + TAPS[i][0], ny = y + TAPS[i][1];
    if (nx < 0 || ny < 0 || nx >= f->w || ny >= f->h) continue;
    float wgt = i < 8 ? 1.0f : i < 16 ? 0.85f : i < 24 ? 0.65f
              : i < 32 ? 0.45f : 0.30f;
    wsum += wgt;
    float izn = f->izmax[(size_t)ny * f->w + nx];
    if (izn <= izc) continue;
    float dn = f->ortho_h > 0 ? (1.0f - izn) / 0.001f : 1.0f / izn;
    float dz = dc - dn; /* neighbour closer by dz metres */
    if (dz < 0.02f || dz > 2.5f) continue;
    /* tall occluders (wardrobe/wall vs floor) occlude most;
     * shallow steps still count, saturating by ~0.8 m */
    float hgt = clampf(dz / 0.8f, 0.25f, 1.0f);
    occ += wgt * hgt * (1.0f - 0.35f * dz / 2.5f);
  }
  if (wsum <= 0) return 1.0f;
  /* Saturating normalisation: ~20% weighted occluded taps already
   * reads as a full contact shadow (linear occ/wsum gave only a
   * few percent darkening = invisible). */
  float norm = clampf(occ / (0.20f * wsum), 0, 1);
  norm = norm * norm * (3.0f - 2.0f * norm); /* smoothstep */
  float ao = 1.0f - f->ao_strength * norm;
  return clampf(ao, 0.12f, 1.0f);
}

static V3 shade_point(Fast *f, V3 p, V3 n, const float *m, V3 view,
                      float ao) {
  V3 base = v3(m[0], m[1], m[2]);
  float metal = m[3], rough = clampf(m[4], 0.03f, 1.0f);
  V3 emit = vmul(v3(m[5], m[6], m[7]), m[8]);
  /* environment ambient: hemisphere table by normal z */
  /* ambient: picture dampened so sunset colours do not
     dye white walls; background uses the full picture */
  V3 amb;
  if (n.x > 0.999f) amb = f->sky_axis[0];
  else if (n.x < -0.999f) amb = f->sky_axis[1];
  else if (n.y > 0.999f) amb = f->sky_axis[2];
  else if (n.y < -0.999f) amb = f->sky_axis[3];
  else if (n.z > 0.999f) amb = f->sky_axis[4];
  else if (n.z < -0.999f) amb = f->sky_axis[5];
  else amb = sky_color_k(f, n, 0.35f);
  /* AO fully gates ambient; direct light below is gated by
   * sqrt(ao) so contact areas darken without going black */
  float ao_pow = powf(ao, 0.85f);
  V3 col = vmulv(base, vmul(amb, 0.55f * f->ambient_scale * ao));
  /* light-derived room ambient (draw.rt soft lamps all round) */
  col = vadd(col, vmul(base, 0.02f * f->ambient_scale * ao));
  for (int li = 0; li < f->nlights && li < MAX_LIGHTS; li++) {
    int kind = f->lkind[li];
    V3 lpos = f->lpos[li];
    V3 ldir0 = f->ldir[li];
    V3 lcol = f->lcol[li];
    float power = f->lpower[li], size = f->lsize[li];
    V3 to_l; float dist, atten;
    if (kind == 0) { /* sun */
      to_l = vmul(ldir0, -1.0f);
      dist = 1e9f; atten = power;
    } else {
      V3 d = vsub(lpos, p);
      dist = vlen(d);
      to_l = vmul(d, 1.0f / fmaxf(dist, 1e-6f));
      atten = power / fmaxf(dist * dist, 0.01f);
      if (kind == 1) { /* area: facing term */
        float facing = clampf(vdot(ldir0, vmul(to_l, -1.0f)), 0, 1);
        atten *= facing;
      } else if (kind == 3) { /* spot */
        float cosang = vdot(ldir0, vmul(to_l, -1.0f));
        float outer = f->louter[li];
        atten *= clampf((cosang - outer) / fmaxf(1-outer, 1e-4f), 0, 1);
      }
    }
    float ndl = vdot(n, to_l);
    if (ndl <= 0 || atten * ndl < 0.0015f) continue;
    float sh = shadow_factor(f, li, vadd(p, vmul(n, 0.003f)),
                             size);
    sh = 0.12f + 0.88f * sh; /* bounce floor, no true GI */
    sh *= ao_pow; /* contact shadow on direct light too */
    float k = ndl * atten * sh / 3.14159265f;
    V3 diff = vmulv(base, vmul(lcol, k * (1.0f - metal * 0.85f)));
    /* GGX-ish specular */
    V3 hv = vnorm(vadd(to_l, view));
    float ndh = clampf(vdot(n, hv), 0, 1);
    float alpha = rough * rough;
    float denom = ndh*ndh*(alpha*alpha-1.0f) + 1.0f;
    float D = alpha*alpha / (3.14159265f * denom * denom);
    float ft = 1.0f - clampf(vdot(hv, view),0,1);
    float fres = 0.04f + 0.96f * ft*ft*ft*ft*ft;
    V3 f0 = vadd(vmul(v3(1,1,1), (1-metal)*fres), vmul(base, metal));
    V3 spec = vmulv(f0, vmul(lcol, D * ndl * atten * sh * 0.25f));
    col = vadd(col, vadd(diff, spec));
  }
  if (f->sun_strength > 0) {
    V3 to_l = vnorm(f->sun_dir);
    float ndl = clampf(vdot(n, to_l), 0, 1);
    col = vadd(col, vmulv(base,
      vmul(f->sun_color, ndl * f->sun_strength * 0.35f * ao_pow)));
  }
  return vadd(col, emit);
}

static void shade_band(void *arg) {
  ShadeBand *b = arg; Fast *f = b->f;
  int ch = f->transparent ? 4 : 3;
  for (int y = b->y0; y < b->y1; y++) {
    for (int x = 0; x < f->w; x++) {
      size_t base = ((size_t)y * f->w + x) * 8;
      /* group the 8 subsamples by triangle: depth/id at 8x,
         shading once per distinct surface in the pixel,
         weighted by coverage (upstream draw.rt shape) */
      int ids[8]; int iids[8]; int cnt[8];
      float bw1[8], bw2[8]; int ng = 0;
      for (int s = 0; s < f->ss; s++) {
        int ti = f->tri_id[base+s];
        int ii = f->inst_id[base+s];
        int g = 0;
        while (g < ng && !(ids[g] == ti && iids[g] == ii)) g++;
        if (g == ng) { ids[ng] = ti; iids[ng] = ii; cnt[ng] = 0;
                       bw1[ng] = 0; bw2[ng] = 0; ng++; }
        cnt[g]++;
        bw1[g] += f->bary[(base+s)*2];
        bw2[g] += f->bary[(base+s)*2+1];
      }
      if (f->glass_only) {
        int any_glass = 0;
        for (int g = 0; g < ng && !any_glass; g++) {
          if (ids[g] < 0) continue;
          const float *inst = f->insts
            + (size_t)iids[g] * INST_STRIDE;
          const float *m = f->mats
            + (size_t)(int)inst[2] * MAT_STRIDE;
          if (m[9] > 0.01f || m[10] < 0.99f) any_glass = 1;
        }
        if (!any_glass) continue;
      }
      V3 acc = v3(0,0,0); float alpha_acc = 0;
      float ao = ssao_factor(f, x, y);
      float px = x + 0.5f, py = y + 0.5f;
      V3 dir;
      if (f->ortho_h > 0) dir = f->fwd;
      else {
        float u = (2.0f*px/f->w - 1.0f) * f->tan_half * f->aspect;
        float v = (1.0f - 2.0f*py/f->h + f->shift_y) * f->tan_half;
        dir = vnorm(vadd(f->fwd,
                    vadd(vmul(f->right, u), vmul(f->up, v))));
      }
      for (int g = 0; g < ng; g++) {
        int ti = ids[g];
        float wgt = cnt[g] / (float)f->ss;
        if (ti == -1) {
          if (!f->transparent)
            acc = vadd(acc, vmul(sky_color_k(f, dir, 1.0f), wgt));
          continue;
        }
        alpha_acc += wgt;
        float w1 = bw1[g] / cnt[g], w2 = bw2[g] / cnt[g];
        float w0 = 1.0f - w1 - w2;
        if (ti == -2) {
          /* ground point from the pixel ray */
          float t = 10.0f;
          if (fabsf(dir.z) > 1e-9f)
            t = (f->ground_z - f->eye.z) / dir.z;
          if (t < 0) t = 10.0f;
          V3 p = vadd(f->eye, vmul(dir, t));
          float gm[MAT_STRIDE] = {f->ground_color.x, f->ground_color.y,
            f->ground_color.z, 0, f->ground_rough, 0,0,0, 0, 0, 1,
            0,0,0};
          acc = vadd(acc, vmul(shade_point(f, p, v3(0,0,1), gm,
                                           vmul(dir, -1.0f), ao), wgt));
          continue;
        }
        const float *t = f->tris + (size_t)ti * TRI_STRIDE;
        const float *inst = f->insts
          + (size_t)iids[g] * INST_STRIDE;
        const float *m = f->mats
          + (size_t)(int)inst[2] * MAT_STRIDE;
        const float *xa = inst + 3;
        int identity = xa[0]==1 && xa[5]==1 && xa[10]==1
          && xa[1]==0 && xa[2]==0 && xa[3]==0 && xa[4]==0
          && xa[6]==0 && xa[7]==0 && xa[8]==0 && xa[9]==0
          && xa[11]==0;
        if (identity) xa = NULL;
        V3 p = v3(0,0,0), n = v3(0,0,0);
        float ws[3] = {w0, w1, w2};
        for (int k = 0; k < 3; k++) {
          p = vadd(p, vmul(v3(t[k*3],t[k*3+1],t[k*3+2]), ws[k]));
          n = vadd(n, vmul(v3(t[9+k*3],t[9+k*3+1],t[9+k*3+2]), ws[k]));
        }
        p = xform_p(xa, p);
        n = xform_n(xa, vnorm(n));
        if (vdot(n, dir) > 0 && m[9] <= 0.01f) n = vmul(n, -1.0f);
        V3 c = shade_point(f, p, n, m, vmul(dir, -1.0f), ao);
        if (m[9] > 0.01f || m[10] < 0.99f) {
          float ft = 1.0f - clampf(vdot(n, vmul(dir,-1.0f)),0,1);
          float fres = 0.04f + 0.96f * ft*ft*ft*ft*ft;
          int gx = x + (int)(n.x * 24.0f);
          int gy = y - (int)(n.z * 24.0f);
          gx = gx < 0 ? 0 : gx >= f->w ? f->w-1 : gx;
          gy = gy < 0 ? 0 : gy >= f->h ? f->h-1 : gy;
          size_t gi = ((size_t)gy * f->w + gx) * 3;
          V3 behind = v3(f->hdr[gi], f->hdr[gi+1], f->hdr[gi+2]);
          /* alpha is opacity (1 = opaque): blend weight is
             alpha plus fresnel reflection, not 1-alpha */
          float a = clampf(fres + m[10] * (1.0f - fres), 0.02f, 0.95f);
          if (m[9] > 0.01f) a = clampf(fres + 0.15f, 0.05f, 0.9f);
          c = vadd(vmul(behind, 1.0f-a), vmul(c, a));
        }
        acc = vadd(acc, vmul(c, wgt));
      }
      size_t hi = ((size_t)y * f->w + x) * 3;
      f->hdr[hi] = acc.x; f->hdr[hi+1] = acc.y; f->hdr[hi+2] = acc.z;
      size_t oi = ((size_t)y * f->w + x) * ch;
      f->out[oi] = to_byte(acc.x, f->exposure);
      f->out[oi+1] = to_byte(acc.y, f->exposure);
      f->out[oi+2] = to_byte(acc.z, f->exposure);
      if (ch == 4)
        f->out[oi+3] = (unsigned char)(alpha_acc * 255.0f);
    }
  }
}

static void *shade_thread(void *arg) { shade_band(arg); return NULL; }

CAMLprim value caml_fast_render(value tris_v, value mats_v,
                                value lights_v, value params_v,
                                value out_v, value insts_v,
                                value sky_v) {
  CAMLparam5(tris_v, mats_v, lights_v, params_v, out_v);
  CAMLxparam2(insts_v, sky_v);
  Fast f; memset(&f, 0, sizeof f);
  int ntris = Wosize_val(tris_v) / TRI_STRIDE;
  int nmats = Wosize_val(mats_v) / MAT_STRIDE;
  int nlights = Wosize_val(lights_v) / LIGHT_STRIDE;
  int ninsts = Wosize_val(insts_v) / INST_STRIDE;
  float *tris = malloc(sizeof(float) * (Wosize_val(tris_v) + 1));
  float *mats = malloc(sizeof(float) * (Wosize_val(mats_v) + 1));
  float *lights = malloc(sizeof(float) * (Wosize_val(lights_v) + 1));
  float *insts = malloc(sizeof(float) * (Wosize_val(insts_v) + 1));
  double prm[64];
  for (int i = 0; i < Wosize_val(tris_v); i++)
    tris[i] = (float)Double_field(tris_v, i);
  for (int i = 0; i < Wosize_val(mats_v); i++)
    mats[i] = (float)Double_field(mats_v, i);
  for (int i = 0; i < Wosize_val(lights_v); i++)
    lights[i] = (float)Double_field(lights_v, i);
  for (int i = 0; i < Wosize_val(insts_v); i++)
    insts[i] = (float)Double_field(insts_v, i);
  for (int i = 0; i < 64 && i < Wosize_val(params_v); i++)
    prm[i] = Double_field(params_v, i);
  f.tris = tris; f.ntris = ntris;
  f.mats = mats; f.nmats = nmats;
  f.lights = lights; f.nlights = nlights;
  f.insts = insts; f.ninsts = ninsts;
  f.w = (int)prm[0]; f.h = (int)prm[1];
  f.eye = v3(prm[2],prm[3],prm[4]);
  f.right = vnorm(v3(prm[5],prm[6],prm[7]));
  f.up = vnorm(v3(prm[8],prm[9],prm[10]));
  f.fwd = vnorm(v3(prm[11],prm[12],prm[13]));
  f.tan_half = prm[14]; f.aspect = prm[15]; f.ortho_h = prm[16];
  f.ground_z = prm[17]; f.ground_on = prm[18] != 0;
  f.ground_color = v3(prm[19],prm[20],prm[21]);
  f.ground_rough = prm[22];
  f.wtop = v3(prm[23],prm[24],prm[25]);
  f.whor = v3(prm[26],prm[27],prm[28]);
  f.wbot = v3(prm[29],prm[30],prm[31]);
  f.wstrength = prm[32];
  f.sun_dir = v3(prm[33],prm[34],prm[35]);
  f.sun_strength = prm[36];
  f.sun_color = v3(prm[37],prm[38],prm[39]);
  f.exposure = prm[40] > 0 ? prm[40] : 1.0f;
  f.transparent = prm[41] != 0;
  int nthreads = (int)prm[42];
  f.ambient_scale = prm[43] > 0 ? prm[43] : 1.0f;
  { const char *e = getenv("BOB_FAST_AO");
    f.ao_strength = e ? clampf((float)atof(e), 0, 1.5f) : 0.7f; }
  { const char *e = getenv("BOB_FAST_SS");
    f.ss = e ? atoi(e) : 8;
    if (f.ss < 1) f.ss = 1; if (f.ss > 8) f.ss = 8; }
  f.sky_w = (int)prm[44]; f.sky_h = (int)prm[45];
  f.sky_rot = prm[46]; f.sky_blend = prm[47];
  f.shift_y = Wosize_val(params_v) > 48 ? (float)prm[48] : 0.0f;
  float *sky = NULL;
  if (f.sky_w > 0 && f.sky_h > 0) {
    size_t nsky = (size_t)f.sky_w * f.sky_h * 3;
    if (Wosize_val(sky_v) < nsky) { f.sky_w = 0; }
    else {
      /* converted-sky cache across frames: same OCaml float
       * array object (sky_pixels caches it) -> reuse floats;
       * spot-check values guard against in-place mutation */
      static float *sky_cache = NULL;
      static void *sky_key = NULL;
      static size_t sky_n = 0;
      static double sky_probe[3] = {0,0,0};
      if (sky_cache && sky_key == (void *)sky_v && sky_n == nsky
          && sky_probe[0] == Double_field(sky_v, 0)
          && sky_probe[1] == Double_field(sky_v, nsky/2)
          && sky_probe[2] == Double_field(sky_v, nsky-1)) {
        sky = sky_cache;
      } else {
        free(sky_cache);
        sky = malloc(sizeof(float) * nsky);
        for (size_t i = 0; i < nsky; i++)
          sky[i] = (float)Double_field(sky_v, i);
        sky_cache = sky; sky_key = (void *)sky_v; sky_n = nsky;
        sky_probe[0] = Double_field(sky_v, 0);
        sky_probe[1] = Double_field(sky_v, nsky/2);
        sky_probe[2] = Double_field(sky_v, nsky-1);
      }
    }
  }
  f.sky = sky;
  { static const float AX[6][3] = {{1,0,0},{-1,0,0},{0,1,0},
      {0,-1,0},{0,0,1},{0,0,-1}};
    for (int i = 0; i < 6; i++)
      f.sky_axis[i] = sky_color_k(&f, v3(AX[i][0],AX[i][1],AX[i][2]),
                                  0.35f); }
  for (int li = 0; li < nlights && li < MAX_LIGHTS; li++) {
    const float *L = lights + (size_t)li * LIGHT_STRIDE;
    f.lkind[li] = (int)L[0];
    f.lpos[li] = v3(L[1], L[2], L[3]);
    f.ldir[li] = vnorm(v3(L[4], L[5], L[6]));
    f.lcol[li] = v3(L[7], L[8], L[9]);
    f.lpower[li] = L[10];
    f.lsize[li] = fmaxf(L[11], 0.01f);
    f.louter[li] = cosf(L[13] * 3.14159265f / 180.0f);
  }
  f.out = (unsigned char *)Bytes_val(out_v);
  size_t npix = (size_t)f.w * f.h;
  f.depth = calloc(npix * 8, sizeof(float));
  f.tri_id = malloc(npix * 8 * sizeof(int));
  f.inst_id = malloc(npix * 8 * sizeof(int));
  f.bary = malloc(npix * 8 * 2 * sizeof(float));
  f.hdr = malloc(npix * 3 * sizeof(float));
  f.izmax = malloc(npix * sizeof(float)); f.glass_only = 0;
  memset(f.tri_id, 0xff, npix * 8 * sizeof(int));
  memset(f.inst_id, 0xff, npix * 8 * sizeof(int));
  /* scene bounds for shadow maps: instance bboxes (precomputed
   * in OCaml) instead of walking every tri vertex */
  V3 lo = v3(1e30f,1e30f,1e30f), hi = v3(-1e30f,-1e30f,-1e30f);
  for (int ii = 0; ii < ninsts; ii++) {
    const float *inst = insts + (size_t)ii * INST_STRIDE;
    if ((int)inst[1] <= 0) continue;
    lo = v3(fminf(lo.x,inst[15]), fminf(lo.y,inst[16]),
            fminf(lo.z,inst[17]));
    hi = v3(fmaxf(hi.x,inst[18]), fmaxf(hi.y,inst[19]),
            fmaxf(hi.z,inst[20]));
  }
  if (ntris == 0) { lo = v3(-1,-1,-1); hi = v3(1,1,1); }
  /* BOB_FAST_TIMING=1: per-phase ms to stderr (profiling) */
  struct timespec ft0, ft1;
  int ftiming = getenv("BOB_FAST_TIMING") != NULL;
  FILE *ftlog = ftiming ? fopen("/tmp/bob_fast_timing.log", "a") : NULL;
  if (ftiming) clock_gettime(CLOCK_MONOTONIC, &ft0);
  for (int li = 0; li < nlights && li < MAX_LIGHTS; li++)
    /* shadow bands re-project every tri per band: parallel
     only when fill dominates projection (few tris, big
     surfaces); many-tri scenes stay single-threaded */
    build_shadow(&f, li, lo, hi, ntris < 8192 ? nthreads : 1);
  if (ftiming) { clock_gettime(CLOCK_MONOTONIC, &ft1);
    fprintf(ftlog ? ftlog : stderr, "fast shadow %.1fms\n",
      (ft1.tv_sec-ft0.tv_sec)*1e3+(ft1.tv_nsec-ft0.tv_nsec)/1e6);
    ft0 = ft1; if (ftlog) fflush(ftlog); }
  /* pass 0 opaque, shade, pass 1 glass over hdr */
  run_bands(&f, 0, nthreads);
  for (size_t i = 0; i < npix; i++) {
    float m = 0;
    for (int s2 = 0; s2 < f.ss; s2++)
      if (f.tri_id[i*8+s2] != -1 && f.depth[i*8+s2] > m)
        m = f.depth[i*8+s2];
    f.izmax[i] = m;
  }
  if (ftiming) { clock_gettime(CLOCK_MONOTONIC, &ft1);
    fprintf(ftlog ? ftlog : stderr, "fast raster %.1fms\n",
      (ft1.tv_sec-ft0.tv_sec)*1e3+(ft1.tv_nsec-ft0.tv_nsec)/1e6);
    ft0 = ft1; if (ftlog) fflush(ftlog); }
  {
    ShadeBand bands[16]; pthread_t th[16];
    int nt = nthreads < 1 ? 1 : nthreads > 16 ? 16 : nthreads;
    int rows = (f.h + nt - 1) / nt;
    for (int i = 0; i < nt; i++) {
      bands[i].f = &f; bands[i].y0 = i*rows;
      bands[i].y1 = bands[i].y0 + rows;
      if (bands[i].y1 > f.h) bands[i].y1 = f.h;
      if (bands[i].y0 > f.h) bands[i].y0 = f.h;
    }
    if (nt == 1) shade_band(&bands[0]);
    else {
      for (int i = 0; i < nt; i++)
        pthread_create(&th[i], NULL, shade_thread, &bands[i]);
      for (int i = 0; i < nt; i++) pthread_join(th[i], NULL);
    }
  }
  if (ftiming) { clock_gettime(CLOCK_MONOTONIC, &ft1);
    fprintf(ftlog ? ftlog : stderr, "fast shade %.1fms\n",
      (ft1.tv_sec-ft0.tv_sec)*1e3+(ft1.tv_nsec-ft0.tv_nsec)/1e6);
    ft0 = ft1; if (ftlog) fflush(ftlog); }
  /* glass pass: re-rasterize glass tris into a fresh depth/id
     layer is costly; instead rasterize over the same buffers
     (depth test keeps nearer glass), then shade only pixels
     whose subsamples changed is complex -- shade whole frame
     again; hdr behind is the opaque frame (read before write
     per pixel is safe as glass samples neighbours already
     shaded this pass only when they were opaque). */
  int has_glass = 0;
  for (int i = 0; i < nmats; i++)
    if (mats[i*MAT_STRIDE+9] > 0.01f
        || mats[i*MAT_STRIDE+10] < 0.99f) has_glass = 1;
  if (has_glass) {
    run_bands(&f, 1, nthreads);
    for (size_t i = 0; i < npix; i++) {
      float m = 0;
      for (int s2 = 0; s2 < f.ss; s2++)
        if (f.tri_id[i*8+s2] != -1 && f.depth[i*8+s2] > m)
          m = f.depth[i*8+s2];
      f.izmax[i] = m;
    }
    f.glass_only = 1;
    ShadeBand bands[16]; pthread_t th[16];
    int nt = nthreads < 1 ? 1 : nthreads > 16 ? 16 : nthreads;
    int rows = (f.h + nt - 1) / nt;
    for (int i = 0; i < nt; i++) {
      bands[i].f = &f; bands[i].y0 = i*rows;
      bands[i].y1 = bands[i].y0 + rows;
      if (bands[i].y1 > f.h) bands[i].y1 = f.h;
      if (bands[i].y0 > f.h) bands[i].y0 = f.h;
    }
    if (nt == 1) shade_band(&bands[0]);
    else {
      for (int i = 0; i < nt; i++)
        pthread_create(&th[i], NULL, shade_thread, &bands[i]);
      for (int i = 0; i < nt; i++) pthread_join(th[i], NULL);
    }
  }
  for (int li = 0; li < MAX_LIGHTS; li++) free(f.shadow[li]);
  free(f.depth); free(f.tri_id); free(f.inst_id);
  free(f.bary); free(f.hdr);
  free(tris); free(mats); free(lights); free(insts);
  /* sky owned by static cache */ free(f.izmax);
  CAMLreturn(Val_unit);
}
CAMLprim value caml_fast_render_bc(value *argv, int argn) {
  (void)argn;
  return caml_fast_render(argv[0], argv[1], argv[2], argv[3],
                          argv[4], argv[5], argv[6]);
}
