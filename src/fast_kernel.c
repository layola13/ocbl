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
 *  mats:   30/mat  color3 metal rough emissive3 emit transmission
 *                  alpha color2_3 shader_kind shader_scale bump
 *                  rough_var uv_axis0_3 uv_axis1_3 uv_axis2_3 origin3
 *                  (soft kinds: triplanar in the part frame)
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
#define MAT_STRIDE 38 /* + uv axes/origin + clearcoat sheen ior depth edge3 dirt */
#define LIGHT_STRIDE 17 /* + soft blend */
#define INST_STRIDE 21 /* + bbox lo3 hi3 */
#define MAX_LIGHTS 12
#define WAYS 32
#define WAY_N 256
#define SHADOW_N 1024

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
  V3 sweep; /* studio backdrop centre, z = radius (0 = none) */
  /* subsample buffers: 8 per pixel */
  float *depth;      /* 1/z, 0 = empty */
  int *tri_id;       /* -1 empty, -2 ground */
  float *bary;       /* 2 per subsample */
  float *shadow[MAX_LIGHTS];
  float *shadow_mip[MAX_LIGHTS][2];
  V3 sh_eye[MAX_LIGHTS], sh_right[MAX_LIGHTS], sh_up[MAX_LIGHTS],
     sh_fwd[MAX_LIGHTS];
  float sh_half[MAX_LIGHTS], sh_near[MAX_LIGHTS], sh_far[MAX_LIGHTS];
  float sh_focal[MAX_LIGHTS]; /* >0: perspective (point/area/spot) */
  /* per-light constants hoisted out of shade_point (was:
     vnorm + cosf per pixel per light) */
  int lkind[MAX_LIGHTS]; V3 lpos[MAX_LIGHTS], ldir[MAX_LIGHTS],
     lcol[MAX_LIGHTS]; float lpower[MAX_LIGHTS], lsize[MAX_LIGHTS],
     lsize2[MAX_LIGHTS], louter[MAX_LIGHTS], linner[MAX_LIGHTS],
     lradius[MAX_LIGHTS], lblend[MAX_LIGHTS];
  int lsoft[MAX_LIGHTS], lrect[MAX_LIGHTS];
  float dim;
  /* upstream around(): 32 ways, their sky/room gather, shadow maps */
  V3 mid; float ball;
  V3 way_dir[WAYS], way_sky[WAYS], way_room[WAYS];
  float *way_shadow[WAYS];
  float *way_mip[WAYS][2];
  V3 way_eye[WAYS], way_right[WAYS], way_up[WAYS];
  V3 room_down;
  V3 far_table[512]; int far_ready;
  V3 sky_table[4][512]; int sky_ready;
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

/* upstream draw.rt ACROSS/DOWN subsample points */
static const float SUB[8][2] = {
  {0.5625f,0.3125f},{0.4375f,0.6875f},{0.8125f,0.5625f},
  {0.3125f,0.1875f},{0.1875f,0.8125f},{0.0625f,0.4375f},
  {0.6875f,0.9375f},{0.9375f,0.0625f}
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
typedef struct { Fast *f; int li, y0, y1;
  float *buf; int n; V3 eye, right, up, dir; float half, focal;
} ShadowBand;

/* upstream small(): 4x4 nearest pooling; empty below 32 */
static float *mip_of(const float *buf,int N){
  int n=N/4;
  if(n<32) return NULL;
  float *out=calloc((size_t)n*n,sizeof(float));
  if(!out) return NULL;
  for(int y=0;y<n;y++) for(int x=0;x<n;x++){
    float m=0;
    for(int j=0;j<4;j++) for(int i=0;i<4;i++){
      float d=buf[(size_t)(y*4+j)*N+(x*4+i)];
      if(d>0&&(m==0||d<m)) m=d;
    }
    out[(size_t)y*n+x]=m;
  }
  return out;
}
static void build_mips(const float *buf,int N,float *out[2]){
  out[0]=mip_of(buf,N);
  out[1]=out[0]?mip_of(out[0],N/4):NULL;
}
static void shadow_band(void *arg) {
  ShadowBand *b = arg; Fast *f = b->f;
  V3 eye = b->eye, right = b->right;
  V3 up = b->up, dir = b->dir;
  float half = b->half; int N = b->n;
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
      sz[k] = vdot(q, dir);
      if (b->focal > 0) {
        float iz = 1.0f / fmaxf(sz[k], 0.02f);
        sx[k] = N*0.5f + vdot(q, right) * iz * b->focal;
        sy[k] = N*0.5f - vdot(q, up) * iz * b->focal;
      } else {
        sx[k] = (vdot(q, right) / half * 0.5f + 0.5f) * N;
        sy[k] = (0.5f - vdot(q, up) / half * 0.5f) * N;
      }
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
    x0 = x0 < 0 ? 0 : x0; x1 = x1 >= N ? N-1 : x1;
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
        float *cell = &b->buf[(size_t)y * N + x];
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
  if (kind == 0) f->sh_focal[li] = 0;
  else {
    float dc = fmaxf(vlen(vsub(center, eye)), 0.05f);
    float ang = atan2f(radius * 1.15f, dc);
    if (ang > 1.35f) ang = 1.35f;
    f->sh_focal[li] = SHADOW_N * 0.5f / tanf(ang);
  }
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
    bands[i].buf = f->shadow[li]; bands[i].n = SHADOW_N;
    bands[i].eye = f->sh_eye[li]; bands[i].right = f->sh_right[li];
    bands[i].up = f->sh_up[li]; bands[i].dir = f->sh_fwd[li];
    bands[i].half = f->sh_half[li]; bands[i].focal = f->sh_focal[li];
    bands[i].y0 = i * rows; bands[i].y1 = bands[i].y0 + rows;
    if (bands[i].y1 > SHADOW_N) bands[i].y1 = SHADOW_N;
    if (bands[i].y0 > SHADOW_N) bands[i].y0 = SHADOW_N;
  }
  if (nthreads == 1) shadow_band(&bands[0]);
  else {
    for (int i = 0; i < nthreads; i++)
      pthread_create(&th[i], NULL, shadow_thread, &bands[i]);
    for (int i = 0; i < nthreads; i++) pthread_join(th[i], NULL);
  }
  build_mips(f->shadow[li],SHADOW_N,f->shadow_mip[li]);
}

/* upstream lit(): three map levels, each nearer point takes its
   part of a square as wide as its shadow is soft there. Depth
   here is stored as metres ahead; upstream depth is 1/ahead
   (perspective) or 1-far*ahead (ortho sun/way maps). */
static float map_factor(const float *buf, float *mip1, float *mip2,
                        int N, V3 eye, V3 right,
                        V3 up, V3 fwd, float half, float focal,
                        V3 p, float soft, float ndl, V3 ng) {
  (void)ndl;
  if (!buf) return -1.0f;
  float size = focal > 0 ? focal : N/(2.0f*half);
  float far = focal > 0 ? 0.0f : 0.54f/half;
  V3 q = vsub(p, eye);
  float ahead = vdot(q, fwd);
  float z = focal > 0 ? (ahead > 0 ? 1.0f/ahead : -1.0f)
                      : 1.0f - far*ahead;
  if (fmaxf(z, far) <= 0) return -1.0f;
  float one = far > 0 ? 1.0f : z;
  float e = far > 0 ? far : z;
  V3 pa = vadd(p, vmul(ng, 1.5f/(size*one)));
  V3 qa = vsub(pa, eye);
  float aahead = vdot(qa, fwd);
  float ax, ay, az;
  if (focal > 0) {
    if (aahead <= 0) return -1.0f;
    ax = N*0.5f + focal*vdot(qa,right)/aahead;
    ay = N*0.5f - focal*vdot(qa,up)/aahead;
    az = 1.0f/aahead;
  } else {
    ax = (vdot(qa,right)/half*0.5f+0.5f)*N;
    ay = (0.5f-vdot(qa,up)/half*0.5f)*N;
    az = 1.0f-far*aahead;
  }
  if (!(fmaxf(az,far) > 0 && fminf(ax,ay) >= 4.5f
        && fmaxf(ax,ay) <= N-4.5f)) return -1.0f;
  /* plane depth gradient s (upstream View::plane) */
  float kk = vdot(ng, q);
  float sx, sy;
  if (far > 0) {
    float qq = vdot(ng,fwd)/far;
    if (fabsf(qq) < 1e-12f) { sx = 0; sy = 0; }
    else { sx = vdot(ng,right)/(size*qq);
           sy = -vdot(ng,up)/(size*qq); }
  } else {
    if (fabsf(kk) < 1e-12f) { sx = 0; sy = 0; }
    else { sx = vdot(ng,right)/(focal*kk);
           sy = -vdot(ng,up)/(focal*kk); }
  }
  const float *maps[3] = {buf, mip1, mip2};
  float dark = 0; int had = 0;
  for (int lvl = 0; lvl < 3; lvl++) {
    int n = 2-lvl;
    int last = lvl == 2;
    const float *m = maps[n];
    if (!m) continue;
    float c = n==0 ? 1.0f : n==1 ? 0.25f : 0.0625f;
    int row = N >> (2*n);
    float x = ax*c, y = ay*c;
    if (!(fminf(x,y) >= 4.5f && fmaxf(x,y) <= row-4.5f)) continue;
    float k0 = 0.7f/(size*c)*e;
    float tsx = clampf(sx/c, -40.0f*k0, 40.0f*k0);
    float tsy = clampf(sy/c, -40.0f*k0, 40.0f*k0);
    float k = last ? k0*0.5f : k0 + (fabsf(tsx)+fabsf(tsy))*0.6f;
    float x0 = floorf(x-3.5f), y0 = floorf(y-3.5f);
    float wide = soft*size*c*one/e;
    float least = last ? 0.0f : 1.6f;
    float most = had ? 7.5f : 1e9f;
    float floor_ = last ? fmaxf(az,0.0f) : 0.0f;
    float sum = 0, any = 0;
    for (int i = 0; i < 8; i++) {
      float base = az + (x0-x)*tsx + (y0-y)*tsy
                 + tsy*(i+0.5f);
      for (int j = 0; j < 8; j++) {
        float dm = m[(size_t)((int)y0+i)*row + ((int)x0+j)];
        float d = dm <= 0 ? 0.0f
                : focal > 0 ? 1.0f/dm : 1.0f-far*dm;
        float over = d - fmaxf(base + tsx*(j+0.5f), floor_);
        if (over > any) any = over;
        float w = over*wide/fmaxf(d, one);
        if (over > k && w >= least && w < most) {
          float h = clampf(w,1.5f,7.0f)*0.5f;
          float shx = clampf(h+0.5f-fabsf(x-x0-(j+0.5f)),0,1)
                      /(2.0f*h);
          float shy = clampf(h+0.5f-fabsf(y-y0-(i+0.5f)),0,1)
                      /(2.0f*h);
          sum += shx*shy;
        }
      }
    }
    dark += sum;
    if (dark >= 0.999f) return 0.0f;
    if (any <= 0) break;
    had = 1;
  }
  return had ? fminf(1.0f-dark, 0.999f) : 1.0f;
}
static float shadow_factor(Fast *f, int li, V3 p, float soft,
                           float ndl, V3 ng) {
  if (!f->sh_ok[li]) return 1.0f;
  return map_factor(f->shadow[li], f->shadow_mip[li][0],
    f->shadow_mip[li][1], SHADOW_N, f->sh_eye[li],
    f->sh_right[li], f->sh_up[li], f->sh_fwd[li], f->sh_half[li],
    f->sh_focal[li], p, soft, ndl, ng);
}
/* upstream aim() ways: suns with one 256 map; no map where the
   ground is under an upward way (free = 0 there in around()). */
typedef struct { Fast *f; int k0, k1; } WayBand;
static void way_band(void *arg) {
  WayBand *b = arg; Fast *f = b->f;
  for (int k = b->k0; k < b->k1; k++) {
    if (!f->way_shadow[k]) continue;
    ShadowBand sb; memset(&sb, 0, sizeof sb);
    sb.f = f; sb.buf = f->way_shadow[k]; sb.n = WAY_N;
    sb.eye = f->way_eye[k]; sb.right = f->way_right[k];
    sb.up = f->way_up[k]; sb.dir = f->way_dir[k];
    sb.half = f->ball * 1.08f; sb.focal = 0;
    sb.y0 = 0; sb.y1 = WAY_N;
    shadow_band(&sb);
    build_mips(f->way_shadow[k],WAY_N,f->way_mip[k]);
  }
}
static void *way_thread(void *arg) { way_band(arg); return NULL; }
static void build_ways(Fast *f, int nthreads) {
  for (int k = 0; k < WAYS; k++) {
    float z = 1.0f - (2.0f*k + 1.0f) / 32.0f;
    float r = sqrtf(fmaxf(1.0f - z*z, 0.0f));
    float a = 6.2831853f * (k * 0.6180339887f + 0.13f);
    V3 d = v3(r*cosf(a), r*sinf(a), z);
    f->way_dir[k] = d;
    f->way_eye[k] = vsub(f->mid, vmul(d, f->ball));
    V3 right = vcross(d, v3(0,0,1));
    if (vlen(right) < 1e-6f) right = v3(1,0,0);
    f->way_right[k] = vnorm(right);
    f->way_up[k] = vcross(f->way_right[k], d);
    f->way_shadow[k] = (f->ground_on && d.z >= 0) ? NULL
      : calloc((size_t)WAY_N * WAY_N, sizeof(float));
  }
  if (nthreads < 1) nthreads = 1;
  if (nthreads > 16) nthreads = 16;
  WayBand bands[16]; pthread_t th[16];
  int rows = (WAYS + nthreads - 1) / nthreads;
  for (int i = 0; i < nthreads; i++) {
    bands[i].f = f; bands[i].k0 = i*rows;
    bands[i].k1 = bands[i].k0 + rows;
    if (bands[i].k1 > WAYS) bands[i].k1 = WAYS;
    if (bands[i].k0 > WAYS) bands[i].k0 = WAYS;
  }
  if (nthreads == 1) { way_band(&bands[0]); return; }
  for (int i = 0; i < nthreads; i++)
    pthread_create(&th[i], NULL, way_thread, &bands[i]);
  for (int i = 0; i < nthreads; i++) pthread_join(th[i], NULL);
}

static V3 sky_color_k(Fast *f, V3 dir, float k_scale) {
  /* upstream sky(): horizon->top by z^0.6, horizon->bottom
     by (-z)^0.4 */
  V3 c = dir.z >= 0
    ? vadd(vmul(f->whor, 1-powf(dir.z, 0.6f)),
           vmul(f->wtop, powf(dir.z, 0.6f)))
    : vadd(vmul(f->whor, 1-powf(-dir.z, 0.4f)),
           vmul(f->wbot, powf(-dir.z, 0.4f)));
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

/* Hemisphere-mean sky radiance about n: (1/pi) int L cos dOmega,
   as upstream draw.rt around() gathers (SKY/pi in shade()).
   Was sky colour along n itself, far too dark for up-facing
   surfaces under a dim zenith, which the meter then undid by
   over-gaining the whole picture. */
static V3 sky_hemi(Fast *f, V3 n) {
  V3 t1 = vnorm(vcross(n, fabsf(n.z) < 0.9f ? v3(0,0,1)
                                               : v3(1,0,0)));
  V3 t2 = vcross(n, t1);
  static const float MU[4] = {0.125f, 0.375f, 0.625f, 0.875f};
  V3 sum = v3(0,0,0);
  for (int r = 0; r < 4; r++) {
    float mu = MU[r], s = sqrtf(1 - mu*mu);
    for (int a = 0; a < 8; a++) {
      float ph = a * 0.78539816f;
      V3 d = vadd(vmul(n, mu),
                  vadd(vmul(t1, s*cosf(ph)), vmul(t2, s*sinf(ph))));
      sum = vadd(sum, vmul(sky_color_k(f, d, 0.35f), mu));
    }
  }
  return vmul(sum, 2.0f * 0.25f / 8.0f);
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

/* Contact AO only (user rule): proximity/contact areas, no
 * global AO. Tight taps only (3/7 px) and neighbours closer
 * by 0.5cm..35cm occlude -- furniture bases, foot rings,
 * cushion seams. Wide corner/ceiling rings removed: room
 * corners get their shading from lights/shadows, not AO.
 * Returns 1 (open) .. ~0.55 (full contact). */
static float ssao_factor(Fast *f, int x, int y) {
  if (f->ao_strength <= 0) return 1.0f;
  float izc = f->izmax[(size_t)y * f->w + x];
  if (izc <= 0) return 1.0f;
  float dc = f->ortho_h > 0 ? (1.0f - izc) / 0.001f : 1.0f / izc;
  static const int TAPS[16][2] = {
    {3,0},{-3,0},{0,3},{0,-3},{3,3},{-3,-3},{3,-3},{-3,3},
    {7,0},{-7,0},{0,7},{0,-7},{5,5},{-5,-5},{5,-5},{-5,5}};
  float occ = 0, wsum = 0;
  for (int i = 0; i < 16; i++) {
    int nx = x + TAPS[i][0], ny = y + TAPS[i][1];
    if (nx < 0 || ny < 0 || nx >= f->w || ny >= f->h) continue;
    float wgt = i < 8 ? 1.0f : 0.7f;
    wsum += wgt;
    float izn = f->izmax[(size_t)ny * f->w + nx];
    if (izn <= izc) continue;
    float dn = f->ortho_h > 0 ? (1.0f - izn) / 0.001f : 1.0f / izn;
    float dz = dc - dn; /* neighbour closer by dz metres */
    if (dz < 0.005f || dz > 0.35f) continue;
    /* contact occlusion saturates by ~15cm of step */
    float hgt = clampf(dz / 0.15f, 0.2f, 1.0f);
    occ += wgt * hgt * (1.0f - 0.5f * dz / 0.35f);
  }
  if (wsum <= 0) return 1.0f;
  float norm = clampf(occ / (0.34f * wsum), 0, 1);
  norm = norm * norm * (3.0f - 2.0f * norm);
  float ao = 1.0f - f->ao_strength * norm;
  return clampf(ao, 0.55f, 1.0f);
}

/* ---- procedural materials (all procedural, no images) ----
 * Kinds match Render.sh_*: 1 checker 2 noise 3 marble 4 wood
 * 6 brick 7 voronoi 13 fabric 14 brushed 15 tile 16 leather
 * 17 carpet 18 paint.  proc_s returns the color2 mix s and a
 * height h; shade_point derives base colour, roughness
 * variation and bump-normal perturbation from the same field,
 * mirroring Render.eval_pattern. */
static float phash(int x, int y, int z) {
  uint32_t h = (uint32_t)x * 73856093u ^ (uint32_t)y * 19349663u
             ^ (uint32_t)z * 83492791u;
  h ^= h >> 13; h *= 0x5bd1e995u; h ^= h >> 15;
  return (h & 0xFFFFFFu) / 16777216.0f;
}
static float pnoise(V3 q) {
  int xi = (int)floorf(q.x), yi = (int)floorf(q.y),
      zi = (int)floorf(q.z);
  float tx = q.x-xi, ty = q.y-yi, tz = q.z-zi;
  float fx = tx*tx*(3-2*tx), fy = ty*ty*(3-2*ty),
        fz = tz*tz*(3-2*tz);
  float c00 = phash(xi,yi,zi)   + fx*(phash(xi+1,yi,zi)-phash(xi,yi,zi));
  float c10 = phash(xi,yi+1,zi) + fx*(phash(xi+1,yi+1,zi)-phash(xi,yi+1,zi));
  float c01 = phash(xi,yi,zi+1) + fx*(phash(xi+1,yi,zi+1)-phash(xi,yi,zi+1));
  float c11 = phash(xi,yi+1,zi+1)+fx*(phash(xi+1,yi+1,zi+1)-phash(xi,yi+1,zi+1));
  float c0 = c00 + fy*(c10-c00), c1 = c01 + fy*(c11-c01);
  return c0 + fz*(c1-c0);
}
static float pfbm(V3 q, int oct) {
  float s = 0, a = 0.5f;
  for (int i = 0; i < oct; i++) {
    s += a * pnoise(q);
    q = vadd(vmul(q, 2.03f), v3(1.7f, 9.2f, 3.1f));
    a *= 0.5f;
  }
  return s * 2.0f; /* ~[0,1] */
}
static float pvoronoi(V3 q) {
  int xi = (int)floorf(q.x), yi = (int)floorf(q.y),
      zi = (int)floorf(q.z);
  float best = 1e9f;
  for (int i = -1; i <= 1; i++) for (int j = -1; j <= 1; j++)
    for (int k = -1; k <= 1; k++) {
      int cx = xi+i, cy = yi+j, cz = zi+k;
      V3 fp = v3(cx + phash(cx,cy,cz), cy + phash(cy,cz,cx+7),
                 cz + phash(cz,cx,cy+13));
      float d = vdot(vsub(fp,q), vsub(fp,q));
      if (d < best) best = d;
    }
  float r = sqrtf(best);
  return r > 1 ? 1 : r;
}
static float sstep(float a, float b, float x) {
  float t = clampf((x-a)/(b-a), 0, 1);
  return t*t*(3-2*t);
}
static float proc_s(int kind, V3 p, float scale) {
  V3 q = vmul(p, scale);
  switch (kind) {
  case 1: { /* checker */
    int s = (int)(floorf(q.x)+floorf(q.y)+floorf(q.z));
    return ((s & 1) + 2) % 2 ? 1.0f : 0.0f; }
  case 2: return pfbm(q, 4); /* noise */
  case 3: { /* marble veins */
    float tt = q.x*0.6f + q.z*0.4f + 6.0f*pfbm(vmul(q,0.8f),4);
    float v = 1.0f - fabsf(sinf(tt));
    return powf(v,6.0f)*0.85f + 0.15f*pfbm(vmul(q,3.0f),2); }
  case 4: { /* wood rings + fibre + pores */
    float r = sqrtf((q.y+3.7f)*(q.y+3.7f)
                  + (q.z*1.6f+2.3f)*(q.z*1.6f+2.3f))
            + 0.8f*pfbm(v3(q.x*0.35f,q.y*0.7f,q.z*0.7f),3);
    float fr = r*8.0f, ring = fr - floorf(fr);
    float late = ring*ring*ring * sstep(1.0f,0.9f,ring)
               * (0.4f + 0.6f*phash((int)floorf(fr),5,9));
    float fibre = 0.6f*pnoise(v3(q.x*0.8f,q.y*24.0f,q.z*24.0f))
                + 0.4f*pnoise(v3(q.x*2.0f,q.y*80.0f,q.z*80.0f));
    float pore = sstep(0.7f,0.85f,
                   pnoise(v3(q.x*7.0f,q.y*130.0f,q.z*130.0f)));
    return clampf(0.75f*late + 0.55f*(fibre-0.25f) + 0.3f*pore,0,1); }
  case 6: { /* brick + mortar */
    float row = floorf(q.z);
    float off = ((int)row & 1) ? 0.5f : 0.0f;
    float bx = q.x*0.5f+off, by = q.y*0.5f+off;
    if (bx-floorf(bx) < 0.06f || q.z-row < 0.12f
        || (by-floorf(by) < 0.06f && fabsf(q.y) > 1e-9f)) return 1.0f;
    return 0.15f*pfbm(vmul(q,3.0f),2); }
  case 7: return pvoronoi(q);
  case 13: { /* fabric plain weave */
    float w = 0;
    float a = 0.5f+0.5f*sinf(6.2831853f*q.x)*sinf(6.2831853f*q.y);
    float b = 0.5f+0.5f*sinf(6.2831853f*q.x)*sinf(6.2831853f*q.z);
    float c = 0.5f+0.5f*sinf(6.2831853f*q.y)*sinf(6.2831853f*q.z);
    w = a > b ? a : b; if (c > w) w = c;
    return clampf(0.25f + 0.75f*w
                  + 0.25f*(pfbm(vmul(q,0.35f),2)-0.5f), 0, 1); }
  case 14: /* brushed metal streaks */
    return clampf(pfbm(v3(q.x*0.04f,q.y*6.0f,q.z*6.0f),3)*0.85f
                  + 0.3f*pfbm(vmul(q,0.5f),2), 0, 1);
  case 15: { /* tile + grout */
    float gx = fminf(q.x-floorf(q.x), 1.0f-(q.x-floorf(q.x)));
    float gy = fminf(q.y-floorf(q.y), 1.0f-(q.y-floorf(q.y)));
    float gz = fminf(q.z-floorf(q.z), 1.0f-(q.z-floorf(q.z)));
    float g = fminf(gx, fminf(gy,gz));
    if (g < 0.035f) return 1.0f;
    float tone = phash((int)floorf(q.x),(int)floorf(q.y),
                       (int)floorf(q.z));
    return clampf(0.08f + 0.22f*tone
                  + 0.18f*pfbm(vmul(q,4.0f),2), 0, 1); }
  case 16: { /* leather pebbled cells */
    float v = pvoronoi(q);
    return clampf(sstep(0.02f,0.30f,v)*0.8f
                  + 0.35f*pfbm(vmul(q,2.5f),2), 0, 1); }
  case 17: { /* carpet pile speckle */
    float sp = phash((int)floorf(q.x*3.0f),(int)floorf(q.y*3.0f),
                     (int)floorf(q.z*3.0f));
    return clampf(0.55f*pfbm(q,3) + 0.45f*sp, 0, 1); }
  case 18: /* wall paint orange-peel */
    return clampf(0.35f + 0.65f*pfbm(q,3), 0, 1);
  case 19: case 20: { /* herringbone / straight plank floor */
    float u, v, tone, joint;
    if (kind == 20) {
      float row = floorf(q.y);
      float off = phash((int)row,7,3)*3.0f;
      float col = floorf(q.x*0.33f+off);
      float fy = q.y-row, fx = (q.x*0.33f+off)-col;
      u=q.x; v=q.y; tone=phash((int)col,(int)row,1);
      joint=fminf(fminf(fy,1-fy), fminf(fx,1-fx)*3.0f);
    } else {
      float cx=floorf(q.x), cy=floorf(q.y);
      int diag = (((int)(cx+cy))%2+2)%2==0;
      float a = diag ? q.x+q.y : q.x-q.y;
      float b = diag ? q.x-q.y : q.x+q.y;
      float strip=floorf(b*2.0f), fb=b*2.0f-strip;
      float fa=a*0.5f-floorf(a*0.5f);
      u=a; v=b; tone=phash((int)strip,(int)cx,(int)cy);
      joint=fminf(fminf(fb,1-fb), fminf(fa,1-fa)*2.0f);
    }
    if (joint < 0.025f) return 0.92f;
    float grain = 0.5f+0.5f*sinf(v*55.0f
                    + 7.0f*pfbm(v3(u*0.7f,v*3.0f,q.z),2));
    return clampf(0.12f+0.38f*tone+0.42f*grain*grain
                  +0.18f*pfbm(vmul(q,6.0f),2),0,1); }
  case 21: { /* rattan cane weave + holes */
    float a=0.5f+0.5f*sinf(6.2831853f*q.x)*sinf(6.2831853f*q.y);
    float b=0.5f+0.5f*sinf(6.2831853f*q.x)*sinf(6.2831853f*q.z);
    float c=0.5f+0.5f*sinf(6.2831853f*q.y)*sinf(6.2831853f*q.z);
    float w=fmaxf(a,fmaxf(b,c));
    return clampf(0.95f-0.75f*sstep(0.18f,0.42f,w)
                  +0.2f*pfbm(vmul(q,3.0f),2),0,1); }
  case 22: { /* travertine bands + pits */
    float band=0.5f+0.5f*sinf(q.z*9.0f+3.0f*pfbm(vmul(q,0.6f),2));
    float pit=sstep(0.72f,0.9f,pnoise(v3(q.x*6,q.y*6,q.z*22)));
    return clampf(0.18f+0.45f*band+0.45f*pit
                  +0.2f*pfbm(vmul(q,2.0f),2),0,1); }
  case 23: { /* microcement trowel mottling */
    float arc=0.5f+0.5f*sinf(sqrtf(q.x*q.x+q.y*q.y)*4.0f
                              +4.0f*pfbm(q,2));
    return clampf(0.22f+0.5f*pfbm(vmul(q,0.55f),3)+0.16f*arc
                  +0.12f*pfbm(vmul(q,5.0f),2),0,1); }
  case 24: { /* art paint stucco speckle */
    float sp=phash((int)floorf(q.x*4),(int)floorf(q.y*4),
                   (int)floorf(q.z*4));
    return clampf(0.15f+0.6f*pfbm(vmul(q,0.8f),3)
                  +0.3f*sstep(0.75f,0.95f,sp),0,1); }
  case 25: { /* polished slab, thin joints + veins */
    float gx=fminf(q.x-floorf(q.x),1-(q.x-floorf(q.x)));
    float gy=fminf(q.y-floorf(q.y),1-(q.y-floorf(q.y)));
    float gz=fminf(q.z-floorf(q.z),1-(q.z-floorf(q.z)));
    if (fminf(gx,fminf(gy,gz)) < 0.012f) return 0.9f;
    float vv=1.0f-fabsf(sinf(q.x*0.8f+q.z*0.5f
                             +5.0f*pfbm(vmul(q,0.7f),3)));
    return clampf(0.1f+0.55f*powf(vv,8.0f)
                  +0.25f*pfbm(vmul(q,1.5f),2),0,1); }
  case 26: { /* linen slub weave */
    float ph=2.5f*pfbm(vmul(q,0.4f),2);
    float sx=0.5f+0.5f*sinf(6.2831853f*q.x+ph);
    float sy=0.5f+0.5f*sinf(6.2831853f*q.y+ph);
    float sz=0.5f+0.5f*sinf(6.2831853f*q.z+ph);
    float w=fmaxf(sx*sy,fmaxf(sx*sz,sy*sz));
    return clampf(0.2f+0.65f*w
                  +0.3f*(pfbm(vmul(q,0.8f),2)-0.5f),0,1); }
  case 27: /* sheer curtain stripes */
    return clampf(0.25f+0.45f*(0.5f+0.5f*sinf(12.5663706f*q.x))
                  +0.3f*pfbm(vmul(q,2.0f),2),0,1);
  case 28: { /* blinds slats */
    float f=q.z-floorf(q.z);
    return clampf(0.15f+0.75f*sstep(0.0f,0.75f,f)
                  +0.1f*pfbm(vmul(q,4.0f),2),0,1); }
  case 29: { /* carpet diamond pattern + pile */
    float d=fabsf(sinf(3.14159265f*(q.x+q.y)))
           *fabsf(sinf(3.14159265f*(q.x-q.y)));
    float sp=phash((int)floorf(q.x*9),(int)floorf(q.y*9),
                   (int)floorf(q.z*9));
    return clampf(0.12f+0.68f*sstep(0.55f,0.8f,d)+0.25f*sp,0,1); }
  case 30: { /* fluted glass ribs */
    float rib=0.5f+0.5f*sinf(6.2831853f*q.x);
    return clampf(0.15f+0.75f*rib*rib,0,1); }
  case 31: /* mirror faint mottling */
    return clampf(0.42f+0.16f*pfbm(vmul(q,0.5f),2),0,1);
  case 32: { /* glaze crackle */
    float v=pvoronoi(vmul(q,1.6f));
    float crack=1.0f-sstep(0.0f,0.06f,v);
    return clampf(0.12f+0.7f*crack
                  +0.35f*pfbm(vmul(q,1.2f),2),0,1); }
  case 33: { /* leaf veins */
    float vv=1.0f-fabsf(sinf(q.x*14.0f
                             +4.0f*pfbm(vmul(q,1.5f),2)));
    return clampf(0.2f+0.45f*pfbm(vmul(q,1.8f),3)
                  +0.4f*powf(vv,4.0f),0,1); }
  case 34: { /* paper fibre speckle */
    float sp=phash((int)floorf(q.x*5),(int)floorf(q.y*5),
                   (int)floorf(q.z*5));
    return clampf(0.3f+0.4f*pfbm(vmul(q,2.0f),2)
                  +0.3f*sstep(0.7f,0.95f,sp),0,1); }
  case 35: /* acrylic swirl */
    return clampf(0.2f+0.55f*(0.5f+0.5f*sinf(q.x*2.0f+q.y*1.4f
                  +5.0f*pfbm(vmul(q,0.6f),2))),0,1);
  case 36: { /* screen pixel grid */
    float gx=fminf(q.x-floorf(q.x),1-(q.x-floorf(q.x)));
    float gy=fminf(q.y-floorf(q.y),1-(q.y-floorf(q.y)));
    float gz=fminf(q.z-floorf(q.z),1-(q.z-floorf(q.z)));
    if (fminf(gx,fminf(gy,gz)) < 0.08f) return 0.95f;
    return clampf(0.15f+0.3f*pfbm(vmul(q,0.4f),2),0,1); }
  case 37: /* lacquer orange peel */
    return clampf(0.3f+0.4f*pfbm(v3(q.x*0.3f,q.y*3,q.z*3),2)
                  +0.2f*pfbm(vmul(q,6.0f),2),0,1);
  case 38: { /* wall panel grooves */
    float f=q.x-floorf(q.x);
    float groove=sstep(0.0f,0.18f,fminf(f,1.0f-f));
    return clampf(0.9f-0.65f*groove
                  +0.15f*pfbm(v3(q.x*4,q.y*0.4f,q.z*4),2),0,1); }
  case 39: { /* boucle loops */
    float v=pvoronoi(q);
    return clampf(0.25f+0.6f*sstep(0.05f,0.45f,v)
                  +0.3f*pfbm(vmul(q,3.0f),2),0,1); }
  case 40: { /* tv picture blobs */
    float horizon=sstep(0.35f,0.55f,q.z-floorf(q.z));
    float blobs=pfbm(v3(q.x*1.4f,q.y*1.4f,q.z*2.2f),3);
    float figure=sstep(0.55f,0.75f,
                       pfbm(v3(q.x*0.8f+3,q.y,q.z*1.2f),2));
    return clampf(0.15f+0.45f*blobs+0.35f*figure
                  +0.2f*horizon,0,1); }
  case 41: { /* fruit blush + speckle */
    float sp=phash((int)floorf(q.x*6),(int)floorf(q.y*6),
                   (int)floorf(q.z*6));
    return clampf(0.2f+0.55f*pfbm(vmul(q,1.6f),3)
                  +0.3f*sstep(0.78f,0.96f,sp),0,1); }
  case 42: { /* petal veins */
    float vv=1.0f-fabsf(sinf(q.x*22.0f
                             +3.0f*pfbm(vmul(q,2.0f),2)));
    return clampf(0.25f+0.4f*pfbm(vmul(q,1.2f),2)
                  +0.35f*powf(vv,3.0f),0,1); }
  case 43: /* enamel fine peel */
    return clampf(0.42f+0.18f*pfbm(vmul(q,3.0f),2),0,1);
  default: return 0.0f;
  }
}

/* ---- soft-material triplanar UV (fabric/linen/boucle/leather/
 * carpet/sheer/rattan): 2D pattern per projection plane, blended
 * by |n|^4 in the part frame (axes+origin in the material), so
 * weave/grain follows the part, keeps a true mm scale on every
 * face and does not stretch or flip on rounded cushions. ---- */
static int soft_kind(int k){
  return k==13||k==16||k==17||k==21||k==26||k==27||k==39;
}
static float hash2(int x,int y){ return phash(x,y,17); }
static float noise2(float x,float y){
  int xi=(int)floorf(x), yi=(int)floorf(y);
  float tx=x-xi, ty=y-yi;
  float fx=tx*tx*(3-2*tx), fy=ty*ty*(3-2*ty);
  float a=hash2(xi,yi), b=hash2(xi+1,yi), c=hash2(xi,yi+1), d=hash2(xi+1,yi+1);
  return a+fx*(b-a)+fy*(c-a)+fx*fy*(a-b-c+d);
}
static float fbm2(float x,float y,int oct){
  float s=0,a=0.5f;
  for(int i=0;i<oct;i++){ s+=a*noise2(x,y); x=x*2.03f+1.7f; y=y*2.03f+9.2f; a*=0.5f; }
  return s*2.0f;
}
/* voronoi F1, edge=F2-F1, cell id hash */
static void vor2(float x,float y,float *f1,float *edge,float *cell){
  int xi=(int)floorf(x), yi=(int)floorf(y);
  float b1=1e9f,b2=1e9f,bc=0;
  for(int i=-1;i<=1;i++)for(int j=-1;j<=1;j++){
    int cx=xi+i, cy=yi+j;
    float px=cx+hash2(cx,cy), py=cy+hash2(cy,cx+7);
    float dx=px-x, dy=py-y, d=dx*dx+dy*dy;
    if(d<b1){ b2=b1; b1=d; bc=hash2(cx+31,cy+7); }
    else if(d<b2) b2=d;
  }
  *f1=sqrtf(b1); *edge=sqrtf(b2)-sqrtf(b1); *cell=bc;
}
static float weave_s(float u,float v,float slub){
  /* plain weave: warp/weft over-under, thread crown shading */
  float wob = slub*(fbm2(u*0.35f,v*0.10f,2)-0.5f);
  float uu=u+wob, vv=v+slub*(fbm2(u*0.10f,v*0.35f,2)-0.5f);
  int iu=(int)floorf(uu), iv=(int)floorf(vv);
  float fu=uu-iu, fv=vv-iv;
  float warp=sinf(3.14159265f*fu), weft=sinf(3.14159265f*fv);
  float crown=((iu+iv)&1)? warp*warp : weft*weft;
  float groove=fminf(warp,weft);
  return clampf(0.30f+0.38f*crown+0.14f*groove
                +0.16f*(fbm2(u*0.22f,v*0.22f,2)-0.5f),0,1);
}
static float proc_s2(int kind,float u,float v){
  switch(kind){
  case 13: return weave_s(u,v,0.12f);              /* fabric */
  case 26: {                                       /* linen slub */
    float s=weave_s(u,v,0.55f);
    float band=0.5f+0.5f*sinf(6.2831853f*(v*0.13f)
                              +4.0f*fbm2(u*0.2f,v*0.2f,2));
    return clampf(s+0.10f*(band-0.5f),0,1); }
  case 39: {                                       /* boucle loops */
    float f1,edge,cell; vor2(u,v,&f1,&edge,&cell);
    float loop=sstep(0.04f,0.34f,edge);
    return clampf(0.28f+0.42f*loop+0.20f*(cell-0.5f)
                  +0.14f*(fbm2(u*2.2f,v*2.2f,2)-0.5f),0,1); }
  case 16: {                                       /* leather grain */
    float f1,edge,cell; vor2(u,v,&f1,&edge,&cell);
    float crease=1.0f-sstep(0.0f,0.14f,edge);
    float pore=sstep(0.78f,0.95f,noise2(u*3.1f,v*3.1f));
    return clampf(0.52f-0.34f*crease+0.16f*(cell-0.5f)
                  +0.10f*(fbm2(u*0.8f,v*0.8f,2)-0.5f)
                  +0.10f*pore,0,1); }
  case 17: {                                       /* carpet pile */
    float sp=hash2((int)floorf(u*2.0f),(int)floorf(v*2.0f));
    return clampf(0.34f+0.34f*fbm2(u*0.7f,v*0.7f,3)
                  +0.26f*(sp-0.5f),0,1); }
  case 27: {                                       /* sheer stripes */
    float stripe=0.5f+0.5f*sinf(6.2831853f*u);
    return clampf(0.30f+0.34f*stripe*stripe
                  +0.16f*(weave_s(u*2.0f,v*2.0f,0.1f)-0.5f),0,1); }
  case 21: {                                       /* rattan weave */
    float w=weave_s(u,v,0.05f);
    float hole=sstep(0.30f,0.48f,w);
    return clampf(0.88f-0.62f*hole
                  +0.12f*(fbm2(u*1.5f,v*1.5f,2)-0.5f),0,1); }
  default: return 0.5f;
  }
}
static float proc_tri(int kind,V3 lp,V3 ln,float scale){
  float qx=lp.x*scale, qy=lp.y*scale, qz=lp.z*scale;
  float wx=powf(fabsf(ln.x),4.0f), wy=powf(fabsf(ln.y),4.0f),
        wz=powf(fabsf(ln.z),4.0f);
  float ws=wx+wy+wz; if(ws<1e-9f){ wx=wy=wz=1.0f/3; ws=1; }
  return (wx*proc_s2(kind,qy,qz)+wy*proc_s2(kind,qx,qz)
          +wz*proc_s2(kind,qx,qy))/ws;
}


/* blue-and-white porcelain: cylindrical wrap pattern.
 * u in turns [0,1), v 0..1 over part height, flowers = repeats
 * around (negative = lid mode: floral dome + rim lines).
 * Returns blue mask 0..1. Bands: foot petal / lotus scroll /
 * ruyi shoulder / meander neck, as on the reference teapot. */
static float bw_line(float d, float w) {
  return clampf(1.0f - fabsf(d) / w, 0.0f, 1.0f);
}
static float bw_fill(float d, float r) {
  return clampf((r - d) / 0.012f + 0.5f, 0.0f, 1.0f);
}
/* one pointed petal, composited over s: white halo separates
 * layers, wash fill, dark outline, white side veins, dark
 * centre vein. ang in degrees from vertical. */
static float bw_petal(float s,float x,float y,float bx,float by,
                      float ang,float L,float W,float wash){
  float a=ang*0.0174533f, sa=sinf(a), ca=cosf(a);
  float dx=x-bx, dy=y-by;
  float along=dx*sa+dy*ca, across=dx*ca-dy*sa;
  float t=along/L;
  if(t<-0.04f||t>1.04f) return s;
  float tc=clampf(t,0.0f,1.0f);
  float hw=W*powf(sinf(3.14159f*powf(tc,0.78f)),0.72f);
  float margin=hw-fabsf(across);
  if(margin<-0.017f) return s;
  if(margin<0.0f) return 0.03f;
  float rel=hw>1e-6f?fabsf(across)/hw:0.0f;
  float val=wash+0.30f*tc-0.16f*rel;
  if(fabsf(fabsf(across)-hw*0.48f)<0.0045f) val=0.16f;
  if(fabsf(across)<0.0045f) val=0.96f;
  if(margin<0.011f) val=0.97f;
  return clampf(val,0.0f,1.0f);
}
/* layered lotus: back/mid/front petal fans + central bud,
 * base at (0,-0.20) in unit space, sc scales the flower */
static float bw_lotus(float s,float x,float y,float sc){
  x/=sc; y=(y+0.20f)/sc-0.20f;
  static const float BA[7]={-78,-52,-27,0,27,52,78};
  static const float BL[7]={0.34f,0.40f,0.45f,0.47f,0.45f,0.40f,0.34f};
  for(int i=0;i<7;i++)
    s=bw_petal(s,x,y,0,-0.20f,BA[i],BL[i],0.088f,0.80f);
  static const float MA[6]={-62,-38,-14,14,38,62};
  for(int i=0;i<6;i++)
    s=bw_petal(s,x,y,0,-0.18f,MA[i],0.36f,0.082f,0.85f);
  static const float FA[5]={-42,-20,0,20,42};
  for(int i=0;i<5;i++)
    s=bw_petal(s,x,y,0,-0.16f,FA[i],0.28f,0.076f,0.88f);
  /* lower curling sepals */
  s=bw_petal(s,x,y,0,-0.18f,-108,0.24f,0.062f,0.85f);
  s=bw_petal(s,x,y,0,-0.18f,108,0.24f,0.062f,0.85f);
  s=bw_petal(s,x,y,0,-0.20f,-135,0.19f,0.052f,0.82f);
  s=bw_petal(s,x,y,0,-0.20f,135,0.19f,0.052f,0.82f);
  /* central bud */
  s=bw_petal(s,x,y,0,-0.15f,0,0.24f,0.062f,0.78f);
  s=bw_petal(s,x,y,0,-0.13f,0,0.16f,0.040f,0.45f);
  float bd=sqrtf(x*x+(y+0.02f)*(y+0.02f));
  if(bd<0.020f) s=0.95f;
  return s;
}
static float bw_curl(float s,float x,float y,float cx,float cy,
                     float flip){
  float dx=x-cx, dy=y-cy;
  float r=sqrtf(dx*dx+dy*dy);
  float th=atan2f(dy,dx*flip);
  if(th<0) th+=6.28318f;
  if(th<4.9f){
    float target=0.018f+0.0135f*th;
    float m=clampf((0.010f-fabsf(r-target))/0.005f,0.0f,1.0f);
    s=fmaxf(s,m*0.93f);
  }
  if(r<0.014f) s=fmaxf(s,0.93f);
  return s;
}
static float bw_leaf(float s,float x,float y,float bx,float by,
                     float ang,float L){
  return bw_petal(s,x,y,bx,by,ang,L,L*0.30f,0.90f);
}
static float bw_pattern(float u, float v, float flowers) {
  int lid = flowers < 0;
  int cup = flowers > 50;
  float nf = fabsf(flowers); if(cup) nf-=100.0f;
  if (nf < 1) nf = 6;
  float fu = u * nf;
  float cell = fu - floorf(fu);
  float s = 0;
  if (lid) {
    s = fmaxf(s, bw_line(v - 0.07f, 0.010f));
    s = fmaxf(s, bw_line(v - 0.13f, 0.007f));
    float X=(cell-0.5f)*1.35f, Y=(v-0.54f)*1.55f;
    float stem=0.16f*sinf(fu*6.28318f+0.8f)-0.18f;
    s=fmaxf(s,clampf((0.014f-fabsf(Y-stem))/0.006f,0,1)*0.92f);
    s=bw_leaf(s,X,Y,-0.42f,0.02f,-65,0.20f);
    s=bw_leaf(s,X,Y,0.42f,0.02f,65,0.20f);
    s=bw_curl(s,X,Y,-0.50f,-0.22f,1.0f);
    s=bw_curl(s,X,Y,0.50f,-0.22f,-1.0f);
    if(v>0.16f) s=bw_lotus(s,X,Y-0.20f,0.90f);
    return clampf(s, 0, 1);
  }
  if (cup) {
    s=fmaxf(s,bw_line(v-0.10f,0.008f));
    s=fmaxf(s,bw_line(v-0.90f,0.008f));
    s=fmaxf(s,bw_line(v-0.95f,0.006f));
    float X=(cell-0.5f)*1.30f, Y=(v-0.50f)*1.65f;
    float stem=0.24f*sinf(fu*6.28318f+1.0f);
    s=fmaxf(s,clampf((0.015f-fabsf(Y-stem))/0.006f,0,1)*0.92f);
    s=fmaxf(s,clampf((0.015f-fabsf(Y+stem))/0.006f,0,1)*0.92f);
    s=bw_leaf(s,X,Y,-0.40f,0.24f,-70,0.22f);
    s=bw_leaf(s,X,Y,0.40f,-0.24f,110,0.22f);
    s=bw_curl(s,X,Y,-0.48f,-0.30f,1.0f);
    s=bw_curl(s,X,Y,0.48f,0.30f,-1.0f);
    s=bw_lotus(s,X,Y-0.20f,0.90f);
    return clampf(s,0,1);
  }
  /* foot petal band: blue panels, white arch + inner motif */
  if (v > 0.055f && v < 0.185f) {
    float pu = u * nf * 3.0f; float pc = pu - floorf(pu);
    float arch = sinf(pc * 3.14159f);
    float top = 0.100f + 0.070f * arch;
    if (v < top && pc > 0.06f && pc < 0.94f) s = 0.93f;
    s = fmaxf(s, bw_line(v - top, 0.005f));
    if (v > 0.070f && v < top - 0.016f && pc > 0.14f && pc < 0.86f) {
      float itop = 0.090f + 0.052f * arch;
      if (v > itop) s = fminf(s, bw_line(v - itop, 0.004f));
      s = fminf(s, 0.93f - 0.85f * bw_line(pc - 0.5f, 0.07f));
      float my=(v-0.100f)*8.0f, mx=(pc-0.5f)*1.2f;
      float mr=sqrtf(mx*mx+my*my);
      s = fminf(s, 0.93f - 0.80f * bw_line(mr - 0.16f, 0.05f));
    }
  }
  s = fmaxf(s, bw_line(v - 0.190f, 0.0045f));
  s = fmaxf(s, bw_line(v - 0.205f, 0.0035f));
  /* main lotus scroll */
  if (v > 0.205f && v < 0.740f) {
    float X=(cell-0.5f)*1.45f, Y=(v-0.465f)*1.75f;
    /* thick scrolling stems, continuous across cells */
    float c1=0.24f*sinf(fu*6.28318f+1.1f);
    float c2=-0.24f*sinf(fu*6.28318f+1.1f);
    s=fmaxf(s,clampf((0.021f-fabsf(Y-c1))/0.006f,0,1)*0.94f);
    s=fmaxf(s,clampf((0.021f-fabsf(Y-c2))/0.006f,0,1)*0.94f);
    float c3=0.34f*sinf(fu*6.28318f+2.6f);
    s=fmaxf(s,clampf((0.013f-fabsf(Y-c3))/0.005f,0,1)*0.90f);
    s=fmaxf(s,clampf((0.013f-fabsf(Y+c3))/0.005f,0,1)*0.90f);
    /* leaves + tendril curls on the stems */
    s=bw_leaf(s,X,Y,-0.46f,0.26f,-72,0.20f);
    s=bw_leaf(s,X,Y,0.46f,-0.26f,108,0.20f);
    s=bw_leaf(s,X,Y,-0.52f,-0.34f,-115,0.16f);
    s=bw_leaf(s,X,Y,0.52f,0.34f,65,0.16f);
    s=bw_curl(s,X,Y,-0.58f,0.38f,1.0f);
    s=bw_curl(s,X,Y,0.58f,-0.38f,-1.0f);
    s=bw_curl(s,X,Y,0.60f,0.16f,-1.0f);
    s=bw_curl(s,X,Y,-0.60f,-0.16f,1.0f);
    /* small bud at cell boundary, alternating height */
    float bx = (cell<0.5f)? -0.725f : 0.725f;
    s=bw_lotus(s,X-bx,Y+0.36f,0.36f);
    /* main layered lotus */
    s=bw_lotus(s,X,Y-0.06f,1.18f);
  }
  /* ruyi cloud shoulder: blue band, white clouds cut in,
   * scalloped hanging lower edge */
  if (v > 0.730f && v < 0.870f) {
    float pu = u * nf * 3.0f; float pc = pu - floorf(pu);
    float X=(pc-0.5f)*1.5f, Y=(v-0.802f)*7.2f;
    float yb=-0.24f-0.22f*sinf(pc*3.14159f);
    if (Y > yb) s = fmaxf(s, 0.94f);
    s = fmaxf(s, bw_line(Y-yb, 0.035f));
    if (Y > yb) {
      float r=sqrtf((X/1.55f)*(X/1.55f)+(Y-0.14f)*(Y-0.14f));
      if (r < 0.27f) s = fminf(s, 0.06f + 0.90f*bw_line(r-0.17f,0.040f));
      float r2=sqrtf((X-0.44f)*(X-0.44f)+Y*Y);
      if (r2 < 0.17f) s = fminf(s, 0.06f + 0.90f*bw_line(r2-0.10f,0.04f));
      float r3=sqrtf((X+0.44f)*(X+0.44f)+Y*Y);
      if (r3 < 0.17f) s = fminf(s, 0.06f + 0.90f*bw_line(r3-0.10f,0.04f));
    }
  }
  s = fmaxf(s, bw_line(v - 0.872f, 0.004f));
  /* meander neck band, aligned to the vertical neck */
  if (v > 0.880f && v < 0.968f) {
    float pu = u * 30.0f; float pc = pu - floorf(pu);
    float pv = (v - 0.880f) / 0.088f;
    float d = 1e9f;
    d = fminf(d, fabsf(pv - 0.85f) + (pc < 0.15f || pc > 0.9f ? 1.0f : 0.0f));
    d = fminf(d, fabsf(pc - 0.9f) + (pv < 0.3f || pv > 0.85f ? 1.0f : 0.0f));
    d = fminf(d, fabsf(pv - 0.3f) + (pc < 0.35f || pc > 0.9f ? 1.0f : 0.0f));
    d = fminf(d, fabsf(pc - 0.35f) + (pv < 0.3f || pv > 0.62f ? 1.0f : 0.0f));
    d = fminf(d, fabsf(pv - 0.62f) + (pc < 0.35f || pc > 0.68f ? 1.0f : 0.0f));
    d = fminf(d, fabsf(pc - 0.15f) + (pv > 0.85f ? 1.0f : 0.0f));
    s = fmaxf(s, bw_line(d, 0.085f) * 0.96f);
  }
  s = fmaxf(s, bw_line(v - 0.972f, 0.004f));
  s = fmaxf(s, bw_line(v - 0.986f, 0.005f));
  return clampf(s, 0, 1);
}

/* dragon vase pattern: u turns, v 0..1. Two units around;
   each unit: two dragons facing a flaming pearl. */
static float bw_seg(float px,float py,float ax,float ay,float bx,float by){
  float ex=bx-ax, ey=by-ay;
  float tt=clampf(((px-ax)*ex+(py-ay)*ey)/fmaxf(ex*ex+ey*ey,1e-9f),0,1);
  float dx=px-ax-ex*tt, dy=py-ay-ey*tt;
  return sqrtf(dx*dx+dy*dy);
}
static float bw_dragon_one(float x,float y,float flip){
  /* x,y in unit space, dragon facing +x (flip=-1 mirrors);
   * scale into spine space, y up */
  x*=flip*1.55f; y=y*0.98f-0.07f;
  float s=0;
  /* body S-curve: thick stroke along sampled spine */
  static const float SP[8][2]={{-0.40,-0.26},{-0.42,-0.05},{-0.32,0.10},
    {-0.14,0.14},{0.02,0.06},{0.12,-0.06},{0.20,-0.02},{0.26,0.04}};
  float d=1e9f;
  for(int i=0;i<7;i++) d=fminf(d,bw_seg(x,y,SP[i][0],SP[i][1],SP[i+1][0],SP[i+1][1]));
  float body=bw_fill(d,0.058f);
  /* scales: hatch arcs inside body */
  float sc=0.5f+0.5f*sinf((x*22.0f+y*30.0f));
  float sc2=0.5f+0.5f*sinf((x*30.0f-y*18.0f)+2.0f);
  s=fmaxf(s,body*(0.90f+0.10f*sc*sc2));
  /* dorsal spines */
  float spine=bw_line(d-0.085f,0.02f)*clampf(0.5f+0.5f*sinf(x*55.0f+y*20.0f),0,1);
  s=fmaxf(s,spine*0.8f);
  /* head at spine end (0.30,-0.16) facing pearl: skull+snout+jaw */
  float hx=x-0.32f, hy=y-0.08f;
  float head=sqrtf(hx*hx*1.4f+hy*hy);
  if(head<0.085f) s=fmaxf(s,0.92f-0.4f*bw_line(head-0.05f,0.015f));
  float snout=bw_seg(x,y,0.36f,0.09f,0.47f,0.11f);
  s=fmaxf(s,bw_fill(snout,0.030f)*0.95f);
  float jaw=bw_seg(x,y,0.34f,0.01f,0.45f,0.03f);
  s=fmaxf(s,bw_fill(jaw,0.018f)*0.95f);
  /* horn + whisker curves */
  s=fmaxf(s,bw_line(bw_seg(x,y,0.28f,0.14f,0.20f,0.22f),0.008f)*0.9f);
  s=fmaxf(s,bw_line(bw_seg(x,y,0.20f,0.22f,0.12f,0.24f),0.007f)*0.9f);
  s=fmaxf(s,bw_line(bw_seg(x,y,0.46f,0.12f,0.53f,0.18f),0.006f)*0.9f);
  /* eye white dot */
  float eye=sqrtf((x-0.34f)*(x-0.34f)+(y-0.11f)*(y-0.11f));
  if(eye<0.014f) s=fminf(s,0.05f);
  /* legs: bent strokes + claws */
  s=fmaxf(s,bw_line(bw_seg(x,y,-0.36f,-0.12f,-0.28f,-0.26f)-0.030f,0.01f)*0.9f);
  s=fmaxf(s,bw_line(bw_seg(x,y,-0.28f,-0.26f,-0.19f,-0.30f)-0.024f,0.01f)*0.9f);
  s=fmaxf(s,bw_line(bw_seg(x,y,0.06f,-0.04f,0.12f,-0.18f)-0.030f,0.01f)*0.9f);
  s=fmaxf(s,bw_line(bw_seg(x,y,0.12f,-0.18f,0.21f,-0.21f)-0.024f,0.01f)*0.9f);
  for(int k=0;k<3;k++){
    float a=-0.5f+0.5f*k;
    s=fmaxf(s,bw_line(bw_seg(x,y,-0.19f,-0.30f,-0.19f+0.05f*cosf(a),-0.30f+0.05f*sinf(a)-0.02f),0.007f)*0.9f);
    s=fmaxf(s,bw_line(bw_seg(x,y,0.21f,-0.21f,0.21f+0.05f*cosf(a),-0.21f+0.05f*sinf(a)-0.02f),0.007f)*0.9f);
  }
  /* tail flame */
  float tx=x+0.44f, ty=y+0.28f;
  float tr=sqrtf(tx*tx+ty*ty);
  s=fmaxf(s,bw_line(tr-0.05f,0.014f)*0.85f);
  return clampf(s,0,1);
}
static float bw_dragon(float u,float v){
  float s=0;
  /* foot petal band */
  if(v>0.02f&&v<0.10f){
    float pu=u*24.0f, pc=pu-floorf(pu);
    float top=0.035f+0.055f*sinf(pc*3.14159f);
    s=(v<top)?0.92f:0.0f;
    s=fmaxf(s,bw_line(v-top,0.005f));
    if(v>0.045f&&v<top-0.014f) s=fminf(s,0.92f-0.7f*bw_line(pc-0.5f,0.09f));
  }
  /* wave band */
  if(v>=0.10f&&v<0.17f){
    float pu=u*16.0f, pc=pu-floorf(pu);
    float wv=0.115f+0.035f*sinf(pc*3.14159f);
    float wv2=0.135f+0.030f*sinf((pc+0.5f)*3.14159f);
    s=fmaxf(s,bw_line(v-wv,0.007f)*0.95f);
    s=fmaxf(s,bw_line(v-wv2,0.006f)*0.9f);
    if(v<wv-0.01f) s=fmaxf(s,0.55f+0.3f*sinf(u*220.0f+v*160.0f));
  }
  s=fmaxf(s,bw_line(v-0.175f,0.004f));
  /* main: two dragons + pearl, 2 units around */
  if(v>=0.18f&&v<0.56f){
    float uu=u*2.0f; float cell=uu-floorf(uu); /* 0..1 unit */
    float x=(cell-0.5f)*1.15f;        /* -0.575..0.575 */
    float y=(v-0.37f)*1.55f;          /* -0.29..0.29 */
    /* pearl centre top */
    float pr=sqrtf(x*x+(y-0.13f)*(y-0.13f));
    if(pr<0.055f) s=fmaxf(s,0.95f-0.5f*bw_line(pr-0.032f,0.012f));
    for(int k=0;k<6;k++){
      float a=k*1.047f+0.5f;
      float fx=0.070f*cosf(a), fy=0.13f+0.070f*sinf(a);
      float fr=sqrtf((x-fx)*(x-fx)+(y-fy)*(y-fy));
      s=fmaxf(s,bw_line(fr-0.018f,0.008f)*0.9f);
    }
    /* dragons left/right facing pearl: offset centres */
    s=fmaxf(s,bw_dragon_one(x+0.34f,y-0.02f,1.0f));
    s=fmaxf(s,bw_dragon_one(x-0.34f,y-0.02f,-1.0f));
    /* clouds */
    float cx1=x+0.42f, cy1=y-0.20f;
    s=fmaxf(s,bw_line(sqrtf(cx1*cx1+cy1*cy1)-0.045f,0.011f)*0.85f);
    float cx2=x-0.42f, cy2=y-0.20f;
    s=fmaxf(s,bw_line(sqrtf(cx2*cx2+cy2*cy2)-0.045f,0.011f)*0.85f);
    /* lotus below pearl */
    float lx=x*1.6f, ly=(y+0.20f)*1.6f;
    float lr=sqrtf(lx*lx+ly*ly), lth=atan2f(ly,lx);
    float lp=0.13f*(0.84f+0.16f*cosf(lth*9.0f));
    if(lr<lp) s=fmaxf(s,0.92f-0.45f*bw_line(lr-lp*0.6f,0.02f));
  }
  /* ruyi shoulder */
  if(v>=0.56f&&v<0.62f){
    float pu=u*20.0f, pc=pu-floorf(pu);
    float cx=(pc-0.5f)*1.1f, cy=(v-0.595f)*4.5f;
    float r=sqrtf(cx*cx+cy*cy);
    float head=0.30f*(0.78f+0.22f*cosf(atan2f(cy,cx)*5.0f));
    s=fmaxf(s,0.97f);
    if(r<head) s=fminf(s,0.97f-0.85f*bw_line(r-head*0.62f,0.06f));
    float sc2=0.565f+0.02f*sinf(pc*3.14159f);
    if(v<sc2) s=fminf(s,bw_line(v-sc2,0.005f));
  }
  /* floral band */
  if(v>=0.62f&&v<0.68f){
    float fu=u*8.0f, cell=fu-floorf(fu);
    float cx=(cell-0.5f)*1.5f, cy=(v-0.65f)*3.4f;
    float r=sqrtf(cx*cx+cy*cy), th=atan2f(cy,cx);
    float petal=0.20f*(0.84f+0.16f*cosf(th*9.0f));
    if(r<petal) s=fmaxf(s,0.92f-0.45f*bw_line(r-petal*0.6f,0.025f));
    s=fmaxf(s,bw_line(v-0.65f-0.012f*sinf(fu*6.28318f),0.005f)*0.85f);
  }
  s=fmaxf(s,bw_line(v-0.685f,0.004f));
  /* meander thin */
  if(v>=0.69f&&v<0.715f){
    float pu=u*40.0f, pc=pu-floorf(pu);
    float pv=(v-0.69f)/0.025f;
    float d=fminf(fabsf(pv-0.8f)+(pc<0.2f||pc>0.85f?1.0f:0.0f),
            fminf(fabsf(pc-0.85f)+(pv<0.35f||pv>0.8f?1.0f:0.0f),
                  fabsf(pv-0.35f)+(pc<0.4f||pc>0.85f?1.0f:0.0f)));
    s=fmaxf(s,bw_line(d,0.09f)*0.95f);
  }
  /* banana leaves at neck base */
  if(v>=0.72f&&v<0.82f){
    float pu=u*14.0f, pc=pu-floorf(pu);
    float wdt=0.30f*sinf(3.14159f*clampf((v-0.72f)/0.10f,0,1));
    if(fabsf(pc-0.5f)<wdt) s=fmaxf(s,0.88f-0.5f*bw_line(pc-0.5f,0.05f)
                                        -0.12f*(0.5f+0.5f*sinf(v*260.0f)));
  }
  /* neck lotus scroll */
  if(v>=0.82f&&v<0.93f){
    float fu=u*6.0f, cell=fu-floorf(fu);
    float cx=(cell-0.5f)*1.5f, cy=(v-0.875f)*2.6f;
    float r=sqrtf(cx*cx+cy*cy), th=atan2f(cy,cx);
    float petal=0.24f*(0.84f+0.16f*cosf(th*9.0f));
    if(r<petal) s=fmaxf(s,0.94f-0.45f*bw_line(r-petal*0.6f,0.025f));
    s=fmaxf(s,bw_line(v-0.875f-0.028f*sinf(fu*6.28318f+1.0f),0.006f)*0.9f);
    s=fmaxf(s,bw_line(v-0.875f+0.028f*sinf(fu*6.28318f+1.0f),0.006f)*0.9f);
  }
  /* rim ruyi + meander */
  if(v>=0.93f&&v<0.965f){
    float pu=u*20.0f, pc=pu-floorf(pu);
    float cx=(pc-0.5f)*1.1f, cy=(v-0.955f)*6.0f;
    float r=sqrtf(cx*cx+cy*cy);
    s=fmaxf(s,0.97f);
    if(r<0.26f) s=fminf(s,0.97f-0.85f*bw_line(r-0.16f,0.05f));
  }
  if(v>=0.965f){
    float pu=u*36.0f, pc=pu-floorf(pu);
    float pv=(v-0.965f)/0.035f;
    float d=fminf(fabsf(pv-0.8f)+(pc<0.2f||pc>0.85f?1.0f:0.0f),
            fminf(fabsf(pc-0.85f)+(pv<0.35f||pv>0.8f?1.0f:0.0f),
                  fabsf(pv-0.35f)+(pc<0.4f||pc>0.85f?1.0f:0.0f)));
    s=fmaxf(s,bw_line(d,0.09f)*0.95f);
  }
  return clampf(s,0,1);
}


/* ---- upstream draw.rt near/around/mirror/glow/direct/shade ---- */
#define FPI 3.14159265f
static float partf(float x){ return clampf(x,0,1); }
static float smooth_step(float a,float b,float x){
  float t=clampf((x-a)/(b-a),0,1); return t*t*(3-2*t);
}
static V3 mixv(V3 a,V3 b,float t){ return vadd(a,vmul(vsub(b,a),t)); }
static float lumv(V3 c){ return 0.2126f*c.x+0.7152f*c.y+0.0722f*c.z; }
static float maxcomp(V3 c){ return fmaxf(c.x,fmaxf(c.y,c.z)); }
static void onb_dir(V3 d,V3 *t,V3 *b){
  float sign=d.z>=0?1.0f:-1.0f;
  float a=-1.0f/(sign+d.z);
  *t=v3(1.0f+sign*d.x*d.x*a,sign*d.x*d.y*a,-sign*d.x);
  *b=v3(d.x*d.y*a,sign+d.y*d.y*a,-d.y);
}
/* far table[4] room about the camera, approximated by the sky
   above and the lit ground below (spot()/light() in draw.rt) */
static V3 table_far(V3 *tab,V3 r);
static V3 room_radiance(Fast *f,V3 r){
  if(f->far_ready==2) return v3(0,0,0);
  if(f->far_ready==1) return table_far(f->far_table,r);
  V3 sky=sky_color_k(f,r,1.0f);
  return mixv(f->room_down,sky,smooth_step(-0.02f,0.12f,r.z));
}
static V3 cell_dir(int i,float x,float y,float *solid){
  int row=i/32,col=i%32;
  float pol=FPI*(y+row)/16.0f;
  float az=FPI*(x+col-16.0f)/16.0f;
  if(solid) *solid=sinf(pol)*FPI*FPI/256.0f;
  return v3(sinf(pol)*cosf(az),sinf(pol)*sinf(az),cosf(pol));
}
static V3 table_far(V3 *tab,V3 r){
  float x=atan2f(r.y,r.x)/FPI*16.0f+47.5f;
  float y=clampf(acosf(clampf(r.z,-1,1))/FPI*16.0f-0.5f,0,14.999f);
  V3 sum=v3(0,0,0);
  for(int i=0;i<4;i++){
    int a=(int)y+i/2,b=(int)x+i%2;
    float w=(1.0f-fabsf(y-a))*(1.0f-fabsf(x-b));
    sum=vadd(sum,vmul(tab[a*32+((b%32)+32)%32],w));
  }
  return sum;
}
/* upstream skies(): 512-cell sky table, 64 samples a cell,
   three blurred levels; gather to the 32 ways by nearest. */
static void build_sky(Fast *f){
  for(int i=0;i<512;i++){
    V3 sum=v3(0,0,0);
    for(int k=0;k<64;k++){
      V3 d=cell_dir(i,(k%8*2+1)/16.0f,(k/8*2+1)/16.0f,NULL);
      sum=vadd(sum,sky_color_k(f,d,1.0f));
    }
    f->sky_table[0][i]=vmul(sum,1.0f/64.0f);
  }
  for(int lvl=1;lvl<=3;lvl++){
    float k=lvl/4.0f;
    float k4=k*k*k*k;
    for(int i=0;i<512;i++){
      V3 w=cell_dir(i,0.5f,0.5f,NULL);
      V3 sum=v3(0,0,0); float all=1e-9f;
      for(int j=0;j<512;j++){
        float solid; V3 q=cell_dir(j,0.5f,0.5f,&solid);
        float h=(1.0f+vdot(w,q))*0.5f*(k4-1.0f)+1.0f;
        float e=solid/(h*h*h*h);
        sum=vadd(sum,vmul(f->sky_table[0][j],e));
        all+=e;
      }
      f->sky_table[lvl][i]=vmul(sum,1.0f/all);
    }
  }
  f->sky_ready=1;
}
static void gather_ways(Fast *f,V3 *tab,V3 *out){
  for(int k=0;k<WAYS;k++) out[k]=v3(0,0,0);
  for(int i=0;i<512;i++){
    float solid; V3 w=cell_dir(i,0.5f,0.5f,&solid);
    int best=0; float bd=-2;
    for(int k=0;k<WAYS;k++){
      float d=vdot(w,f->way_dir[k]);
      if(d>bd){bd=d;best=k;}
    }
    out[best]=vadd(out[best],vmul(tab[i],solid));
  }
}
static V3 sky_rough(Fast *f,V3 r,float rough){
  if(!f->sky_ready){
    V3 sharp=sky_color_k(f,r,1.0f);
    if(rough<0.05f) return sharp;
    float l=fminf(rough*4.0f,2.999f);
    return mixv(sharp,sky_hemi(f,r),l/3.0f);
  }
  float l=rough<0.05f?0.0f:fminf(rough*4.0f,2.999f);
  V3 sum=v3(0,0,0);
  for(int i=0;i<2;i++){
    int k=(int)l+i;
    float w=1.0f-fabsf(l-k);
    if(w>0) sum=vadd(sum,vmul(k>0?table_far(f->sky_table[k],r)
                                  :sky_color_k(f,r,1.0f),w));
  }
  return sum;
}
typedef struct { V3 e; float shut; float free_[WAYS];
                 float lit[MAX_LIGHTS]; } Near;
static float lamp_free(Fast *f,int li,V3 p,V3 ng){
  if(li>=MAX_LIGHTS||!f->sh_ok[li]) return 1.0f;
  int kind=f->lkind[li];
  V3 wi; float t;
  if(kind==0){ wi=vmul(f->ldir[li],-1.0f); t=1.0f; }
  else { V3 d=vsub(f->lpos[li],p); t=fmaxf(vlen(d),1e-4f);
         wi=vmul(d,1.0f/t); }
  float size;
  if(kind==0){
    float cm=cosf(clampf(f->lradius[li],0,180)*0.5f*FPI/180.0f);
    size=sqrtf(fmaxf(2.0f*(1.0f-cm),0.0f))*2.0f;
  } else if(kind==1) size=sqrtf(f->lsize[li]*f->lsize2[li]);
  else size=fmaxf(f->lradius[li]*2.0f,0.02f);
  float soft=size/t;
  float s=shadow_factor(f,li,p,soft,clampf(vdot(ng,wi),0,1),ng);
  if(s<0) return 1.0f;
  return kind==1?s:fmaxf(s*1.2f-0.2f,0.0f);
}
/* upstream lamp(): net -1 markers are looked at again */
static float lamp_factor(Fast *f,int li,V3 p,V3 ng,Near *a){
  float near_=a->lit[li];
  if(near_>0.9999f||(near_>=0&&(near_<1e-5f||f->lkind[li]==1)))
    return near_;
  return lamp_free(f,li,p,ng);
}
static void compute_near(Fast *f,V3 p,V3 n,V3 ng,Near *a){
  V3 e=v3(0,0,0),hid=v3(0,0,0); float shut=0;
  for(int k=0;k<WAYS;k++){
    V3 w=f->way_dir[k];
    float c=vdot(w,n);
    float free_=f->way_shadow[k]?1.0f:0.0f;
    if(f->way_shadow[k]&&(c>0||vdot(w,ng)>0)){
      free_=map_factor(f->way_shadow[k],f->way_mip[k][0],
        f->way_mip[k][1],WAY_N,f->way_eye[k],
        f->way_right[k],f->way_up[k],w,f->ball*1.08f,0,
        p,0.5f,clampf(vdot(ng,w),0,1),ng);
      if(free_<0) free_=1.0f;
    }
    free_=free_*free_*(3.0f-2.0f*free_); /* smooth_t */
    a->free_[k]=free_;
    if(c>0){
      e=vadd(e,vmul(f->way_sky[k],c*free_));
      hid=vadd(hid,vmul(f->way_room[k],c*(1.0f-free_)));
      shut+=(1.0f-free_)*c/8.0f;
    }
  }
  float s=f->far_ready==2?1.0f:partf((0.95f-shut)*6.0f);
  if(f->far_ready==2) hid=v3(0,0,0);
  V3 sky=vadd(vadd(vmul(e,s),vmul(hid,1.0f-0.5f*shut*shut)),
              vmul(v3(1,1,1),lumv(hid)*0.12f*(1.0f-s)));
  a->e=vmul(sky,1.0f/FPI);
  a->shut=shut;
  for(int li=0;li<MAX_LIGHTS;li++)
    a->lit[li]=li<f->nlights?lamp_free(f,li,p,ng):1.0f;
}
static float head_on(float ior){
  float i=fmaxf(ior,1.0f); float r=(i-1.0f)/(i+1.0f);
  return fmaxf(fminf(1.186f*r*r,0.04f),r*r);
}
static float fresnel_dielectric(float cos_i,float eta){
  float c=clampf(cos_i,0,1); float s2=1-c*c;
  float st2=s2/(eta*eta);
  if(st2>=1.0f) return 1.0f;
  float ct=sqrtf(1-st2);
  float rs=(c-eta*ct)/(c+eta*ct);
  float rp=(eta*c-ct)/(eta*c+ct);
  return 0.5f*(rs*rs+rp*rp);
}
static float fresnel_metal(float c,float r,float g){
  r=clampf(r,0,0.99f); float sr=sqrtf(r);
  float n=g*(1-r)/(1+r)+(1-g)*(1+sr)/(1-sr);
  float k2=fmaxf(((n+1)*(n+1)*r-(n-1)*(n-1))/(1-r),0);
  float c2=c*c,s2=1-c2;
  float t0=n*n-k2-s2;
  float ab=sqrtf(t0*t0+4*n*n*k2);
  float a=sqrtf(fmaxf(0.5f*(ab+t0),0));
  float t1=ab+c2,t2=2*a*c;
  float rs=(t1-t2)/(t1+t2);
  float t3=c2*ab+s2*s2,t4=t2*s2;
  return 0.5f*rs*(1+(t3-t4)/(t3+t4));
}
static float smith_den(float nv,float a2){
  return nv+sqrtf(a2+(1-a2)*nv*nv);
}
/* upstream eval_opaque: BSDF * cos(wi) */
static V3 eval_opaque(V3 base,float metal,float rough,float ior,
                      V3 edge,float sheen,float clearcoat,
                      V3 n,V3 wo,V3 wi){
  float nl=vdot(n,wi),nv=vdot(n,wo);
  if(nl<=0||nv<=0) return v3(0,0,0);
  float hd=head_on(ior);
  V3 f0=mixv(v3(hd,hd,hd),base,metal);
  V3 gain=v3(1,1,1);
  if(metal>0){
    float r=rough;
    /* Turquin fit, q(c0,c1,c2)=c0+nv(c1+nv c2) */
    float q1=2.297f+nv*(-5.805f+nv*2.597f);
    float q2=-4.639f+nv*(16.53f-nv*8.45f);
    float q3=2.77f+nv*(-10.374f+nv*5.775f);
    float e=clampf(1-r*r*(q1+r*(q2+r*q3)),0.25f,1.0f);
    gain=vadd(gain,vmul(f0,1.0f/e-1.0f));
  }
  V3 h=vnorm(vadd(wo,wi));
  float nh=fmaxf(vdot(n,h),0),vh=fmaxf(vdot(wo,h),0);
  float ft=1-vh; float k=ft*ft*ft*ft*ft;
  float cap=fminf(50.0f*maxcomp(f0)+metal,1.0f);
  V3 fr=vadd(f0,vmul(vsub(v3(cap,cap,cap),f0),k));
  if(metal>0&&maxcomp(edge)>0){
    V3 f0s=v3(hd,hd,hd);
    float cap0=fminf(50.0f*hd+metal,1.0f);
    V3 sch=vadd(f0s,vmul(vsub(v3(cap0,cap0,cap0),f0s),k));
    V3 met=v3(fresnel_metal(vh,base.x,edge.x),
              fresnel_metal(vh,base.y,edge.y),
              fresnel_metal(vh,base.z,edge.z));
    fr=mixv(sch,met,metal);
  }
  float a=rough*rough,a2=a*a;
  float d=nh*nh*(a2-1)+1;
  float x=a2/(FPI*d*d*smith_den(nv,a2));
  float cos4=4*nv*nl;
  float much=x*cos4/(smith_den(nl,a2)*(cos4+1e-12f));
  V3 dull=vmul(base,(1-metal)/FPI);
  V3 out=vadd(vmulv(dull,vsub(v3(1,1,1),fr)),
              vmul(vmulv(fr,gain),much));
  if(sheen>0){
    float ss=(1-nh*nh)/(FPI*(nl+nv-nl*nv));
    out=vadd(out,vmul(mixv(base,v3(1,1,1),0.1f),ss*sheen*0.45f));
  }
  if(clearcoat>0){
    float ca=0.0025f,ca2=ca*ca;
    float cd=nh*nh*(ca2-1)+1;
    float cx=ca2/(FPI*cd*cd*smith_den(nv,ca2));
    float cmuch=cx*cos4/(smith_den(nl,ca2)*(cos4+1e-12f));
    float c=clearcoat*(0.04f+0.96f*k);
    out=vadd(vmul(out,1-c),vmul(v3(1,1,1),c*cmuch));
  }
  return vmul(out,nl);
}
static V3 direct_light(Fast *f,V3 p,V3 n,V3 ng,V3 base,float metal,
                       float rough,float ior,V3 edge,float sheen,
                       float clearcoat,V3 wo,V3 dull,Near *a){
  V3 l=v3(0,0,0);
  for(int li=0;li<f->nlights&&li<MAX_LIGHTS;li++){
    int kind=f->lkind[li];
    V3 wi; float t;
    if(kind==0){ wi=vmul(f->ldir[li],-1.0f); t=1.0f; }
    else { V3 d=vsub(f->lpos[li],p); t=fmaxf(vlen(d),1e-4f);
           wi=vmul(d,1.0f/t); }
    V3 color=f->lcol[li]; float much=f->lpower[li];
    float wrap=0,sharp=1.0f;
    if(kind==1){
      float area=f->lsize[li]*f->lsize2[li];
      color=vmul(f->lcol[li],
                 fmaxf(f->lpower[li],0)/(FPI*area));
      much=fmaxf(-vdot(wi,f->ldir[li]),0)*area/(t*t+area/FPI);
      wrap=fminf(sqrtf(area/(t*t*FPI)),0.5f);
      sharp=smooth_step(0.25f,0.45f,rough);
    } else if(kind!=0){
      much=much/(4.0f*FPI*t*t);
      if(kind==3)
        much*=smooth_step(f->louter[li],f->linner[li],
                          -vdot(wi,f->ldir[li]));
    }
    float c=vdot(n,wi);
    float hid=partf((c+wrap)/(2.0f*wrap+0.02f));
    float cw=c<wrap?fmaxf(c+wrap,0)*(c+wrap)/(4.0f*wrap):c;
    if(much*maxcomp(color)>=f->dim&&cw>0){
      V3 ev=eval_opaque(base,metal,rough,ior,edge,sheen,clearcoat,
                        n,wo,wi);
      V3 fr=mixv(vmul(dull,cw/FPI),ev,sharp);
      float free_=lamp_factor(f,li,p,ng,a);
      l=vadd(l,vmul(vmulv(fr,color),
                    much*(1.0f-(1.0f-free_)*hid)));
    }
  }
  return l;
}
static V3 glow_light(Fast *f,Near *a,V3 p,V3 ng,V3 r,float rough){
  V3 l=v3(0,0,0);
  float much=smooth_step(0.45f,0.25f,rough);
  if(much<=0) return l;
  for(int li=0;li<f->nlights&&li<MAX_LIGHTS;li++){
    int kind=f->lkind[li];
    float dn=vdot(r,f->ldir[li]);
    float k2=0; V3 le=v3(0,0,0);
    if(kind==0){
      float cm=cosf(clampf(f->lradius[li],0,180)*0.5f*FPI/180.0f);
      if(!a&&-dn>cm){
        k2=1.0f;
        float om=2*FPI*(1-cm);
        if(om>1e-9f) le=vmul(f->lcol[li],fmaxf(f->lpower[li],0)/om);
      }
    } else if(kind==1&&dn<-1e-3f){
      float t=vdot(vsub(f->lpos[li],p),f->ldir[li])/dn;
      if(t>0){
        V3 q=vsub(vadd(p,vmul(r,t)),f->lpos[li]);
        V3 lt,lb;
        if(f->lrect[li]){
          V3 hh=vcross(v3(0,0,1),f->ldir[li]);
          lt=vlen(hh)>1e-6f?vnorm(hh):v3(1,0,0);
          lb=vcross(f->ldir[li],lt);
        } else onb_dir(f->ldir[li],&lt,&lb);
        float w=t*fmaxf(rough*rough*2.0f,0.003f);
        float su=f->lsize[li]*0.5f,sv=f->lsize2[li]*0.5f;
        float u=vdot(q,lt)/su,v=vdot(q,lb)/sv;
        float ou=fmaxf(fminf(u+w/su,1.0f)-fmaxf(u-w/su,-1.0f),0)
                 /(2.0f*w/su);
        float ov=fmaxf(fminf(v+w/sv,1.0f)-fmaxf(v-w/sv,-1.0f),0)
                 /(2.0f*w/sv);
        k2=ou*ov*much;
        if(f->lsoft[li]==1){
          float fu=1-powf(fminf(fabsf(u),1.0f),4);
          float fv=1-powf(fminf(fabsf(v),1.0f),4);
          k2*=fu*fv*1.5625f;
        } else if(f->lsoft[li]==2){
          float fu=1-powf(fminf(fabsf(u),1.0f),4);
          float fv=1-powf(fminf(fabsf(v),1.0f),4);
          float kk=fu*fv*1.5625f;
          k2*=(fminf(fabsf(u),fabsf(v))<0.05f)?0.05f*kk:1.13f*kk;
        }
        le=vmul(f->lcol[li],fmaxf(f->lpower[li],0)/
                (FPI*f->lsize[li]*f->lsize2[li]));
      }
    }
    if(k2>0&&(a||kind==0)&&!( !a&&kind==1))
      l=vadd(l,vmul(le,k2*(a?lamp_factor(f,li,p,ng,a):1.0f)));
  }
  return l;
}
static V3 mirror_light(Fast *f,Near *a,V3 p,V3 ng,V3 r,float rough,V3 e){
  float dull=smooth_step(0.3f,0.6f,rough);
  V3 l=e;
  if(dull<1.0f){
    float sum=0,nn=1e-9f;
    for(int k=0;k<WAYS;k++){
      float c=vdot(r,f->way_dir[k])-0.8f;
      if(c>0){ sum+=c*c*a->free_[k]; nn+=c*c; }
    }
    float open=smooth_step(0.4f,0.9f,sum/nn)
              *smooth_step(0.95f,0.75f,a->shut);
    if(f->ground_on)
      open*=smooth_step(-0.3f*rough-0.01f,0.3f*rough+0.01f,r.z);
    l=mixv(mixv(room_radiance(f,r),sky_rough(f,r,rough),open),e,dull);
  }
  return vadd(l,glow_light(f,a,p,ng,r,rough));
}
static V3 shade_point(Fast *f, V3 p, V3 n, const float *m, V3 view,
                      V3 ng, Near *near_) {
  V3 base = v3(m[0], m[1], m[2]);
  float metal = m[3], rough = clampf(m[4], 0.03f, 1.0f);
  int mat_kind = (int)(m[14] + 0.5f);
  /* procedural material: colour mix + roughness variation +
   * bump-normal perturbation from one field; detail fades
   * with distance to avoid moire (footprint ~ dist*scale) */
  {
    int kind = (int)(m[14] + 0.5f);
    if (kind > 0) {
      float scale = m[15] > 0.01f ? m[15] : 4.0f;
      float dist = vlen(vsub(p, f->eye));
      int soft = soft_kind(kind);
      /* soft: true mm scale, fade only when sub-pixel */
      float fade = soft ? clampf(1.35f - dist*scale*0.00045f,0.30f,1.0f)
                        : clampf(1.6f - dist * scale * 0.012f, 0.15f, 1.0f);
      V3 ax0=v3(m[18],m[19],m[20]), ax1=v3(m[21],m[22],m[23]),
         ax2=v3(m[24],m[25],m[26]), org=v3(m[27],m[28],m[29]);
      if (vlen(ax0)<0.5f){ ax0=v3(1,0,0); ax1=v3(0,1,0); ax2=v3(0,0,1); }
      V3 rel=vsub(p,org);
      V3 lp=v3(vdot(rel,ax0),vdot(rel,ax1),vdot(rel,ax2));
      V3 ln=v3(vdot(n,ax0),vdot(n,ax1),vdot(n,ax2));
      float s;
      if (kind == 44 || kind == 45) {
        float hh = m[17] > 0.01f ? m[17] : 0.2f;
        float u = atan2f(lp.y, lp.x) / 6.2831853f + 0.5f;
        float v = clampf(lp.z / hh + 0.5f, 0.0f, 1.0f);
        s = kind == 45 ? bw_dragon(u, v) : bw_pattern(u, v, m[15]);
      } else s = soft ? proc_tri(kind,lp,ln,scale)
                     : proc_s(kind, p, scale);
      if (kind != 44 && kind != 45) s = 0.5f + (s - 0.5f) * fade;
      V3 c2 = v3(m[11], m[12], m[13]);
      base = vadd(vmul(base, 1.0f-s), vmul(c2, s));
      float amp = (kind==44||kind==45) ? 0.0f : (kind==15||kind==25) ? 0.55f : kind==14 ? 0.30f
                : (kind==13||kind==17||kind==26||kind==39) ? 0.18f
                : (kind==16||kind==32||kind==21||kind==28) ? 0.28f
                : (kind==31||kind==36) ? 0.04f
                : kind==30 ? 0.35f
                : kind>=19 ? 0.22f
                : kind==18 ? 0.12f : 0.10f;
      rough = clampf(rough + (s-0.5f)*amp + m[17]*0.15f*(s-0.5f),
                       0.03f, 1.0f);
      float bump = m[16];
      if (bump > 0.001f && fade > 0.2f && kind != 44 && kind != 45) {
        V3 t1 = vnorm(vcross(n, fabsf(n.z) < 0.9f
                             ? v3(0,0,1) : v3(1,0,0)));
        V3 t2 = vcross(n, t1);
        float e = 0.35f / scale;
        float h0 = s;
        float h1, h2;
        if (soft) {
          V3 d1=v3(vdot(t1,ax0),vdot(t1,ax1),vdot(t1,ax2));
          V3 d2=v3(vdot(t2,ax0),vdot(t2,ax1),vdot(t2,ax2));
          h1 = proc_tri(kind, vadd(lp,vmul(d1,e)), ln, scale);
          h2 = proc_tri(kind, vadd(lp,vmul(d2,e)), ln, scale);
        } else {
          h1 = proc_s(kind, vadd(p, vmul(t1,e)), scale);
          h2 = proc_s(kind, vadd(p, vmul(t2,e)), scale);
        }
        float k = bump * (soft?0.95f:0.55f) * fade;
        n = vnorm(vsub(n, vadd(vmul(t1,(h1-h0)*k),
                               vmul(t2,(h2-h0)*k))));
      }
    }
  }
  V3 emit = vmul(v3(m[5], m[6], m[7]), m[8]);
  float clearcoat=m[30], sheen=m[31];
  float ior=m[32]>0?m[32]:1.45f;
  if(f->far_ready==2){ clearcoat=0; emit=v3(0,0,0); ior=1.0f; }
  V3 edge=v3(m[34],m[35],m[36]);
  /* upstream look(): dirt where little sky gets */
  {
    float k=partf(m[37]*near_->shut);
    base=vmulv(base,v3(1-0.7f*k,1-0.74f*k,1-0.8f*k));
    rough+=(1.0f-rough)*k;
  }
  /* upstream shade() */
  float nv=fmaxf(vdot(n,view),near_->shut*near_->shut*0.4f+0.2f);
  float ft=1.0f-nv; float fw=ft*ft*ft*ft*ft;
  float rr=1.0f-rough;
  float q=fminf(rr*rr,expf(-6.4324058f*nv))*rr+0.0425f-0.0275f*rough;
  float hd=head_on(ior);
  float most=hd+(maxcomp(base)-hd)*metal;
  V3 shine=vadd(vmul(mixv(v3(hd,hd,hd),base,metal),
                     -1.04f*q+1.04f-0.572f*rough),
                vmul(v3(1,1,1),
                     fmaxf(1.04f*q+0.022f*rough-0.04f,0)
                     *fminf(most*50.0f,1.0f)));
  float coat=clearcoat*(0.04f+0.96f*fw);
  V3 dull=vmulv(base,vmul(vsub(v3(1,1,1),shine),
                          (1.0f-metal)*(1.0f-coat)));
  V3 e=near_->e;
  V3 refl=vnorm(vsub(vmul(n,2.0f*nv),view));
  /* wo for direct/eval is the true view; refl uses nv as upstream */
  V3 col=vadd(vmulv(dull,e),
              vmul(vadd(vmul(e,sheen*0.25f*fw),
                        vmulv(shine,mirror_light(f,near_,p,ng,refl,rough,e))),
                   1.0f-coat));
  if(clearcoat>0)
    col=vadd(col,vmul(mirror_light(f,near_,p,ng,refl,0.05f,e),coat));
  col=vadd(col,vmul(emit,1.0f-coat));
  col=vadd(col,direct_light(f,p,n,ng,base,metal,rough,ior,edge,
                            sheen,clearcoat,view,dull,near_));
  return col;
}


/* upstream light()/spot(): room table[4] about the camera.
   Each of 512 ways is looked at from a box about a point before
   the camera; here a ray cast stands in for the side sheets.
   Mean solve: c = l + base*shut*(1-metal)*mean. */
static void build_far(Fast *f){
  f->far_ready=2;
  float near_=fmaxf(vdot(vsub(f->mid,f->eye),f->fwd)-f->ball,0.1f);
  V3 from=vadd(f->eye,vmul(f->fwd,near_*0.8f));
  int step=f->ntris>20000?(f->ntris+19999)/20000:1;
  V3 rows_l[512], rows_b[512]; float rows_ok[512];
  for(int i=0;i<512;i++){
    int row=i/32, col=i%32;
    float pol=FPI*(0.5f+row)/16.0f;
    float az=FPI*(0.5f+col-16.0f)/16.0f;
    V3 d=v3(sinf(pol)*cosf(az),sinf(pol)*sinf(az),cosf(pol));
    float best=1e30f; int bti=-1,bii=-1; float bu=0,bv=0;
    for(int ii=0;ii<f->ninsts;ii++){
      const float *inst=f->insts+(size_t)ii*INST_STRIDE;
      const float *m0=f->mats+(size_t)(int)inst[2]*MAT_STRIDE;
      if(m0[9]>0.01f||m0[10]<0.99f) continue;
      if((m0[5]+m0[6]+m0[7])*m0[8]>0.01f) continue;
      const float *xa=inst+3;
      int identity=xa[0]==1&&xa[5]==1&&xa[10]==1&&xa[1]==0&&xa[2]==0
        &&xa[3]==0&&xa[4]==0&&xa[6]==0&&xa[7]==0&&xa[8]==0&&xa[9]==0
        &&xa[11]==0;
      if(identity) xa=NULL;
      int tstart=(int)inst[0],tcount=(int)inst[1];
      for(int ti=tstart;ti<tstart+tcount;ti+=step){
        const float *t=f->tris+(size_t)ti*TRI_STRIDE;
        V3 p0=xform_p(xa,v3(t[0],t[1],t[2]));
        V3 e1=vsub(xform_p(xa,v3(t[3],t[4],t[5])),p0);
        V3 e2=vsub(xform_p(xa,v3(t[6],t[7],t[8])),p0);
        V3 h=vcross(d,e2); float det=vdot(e1,h);
        if(fabsf(det)<1e-12f) continue;
        float inv=1.0f/det;
        V3 sv=vsub(from,p0);
        float u=vdot(sv,h)*inv;
        if(u<0||u>1) continue;
        V3 q=vcross(sv,e1);
        float v=vdot(d,q)*inv;
        if(v<0||u+v>1) continue;
        float tt=vdot(e2,q)*inv;
        if(tt>1e-4f&&tt<best){best=tt;bti=ti;bii=ii;bu=u;bv=v;}
      }
    }
    float gt=-1;
    if(f->ground_on&&!f->transparent&&fabsf(d.z)>1e-9f)
      gt=(f->ground_z-from.z)/d.z;
    V3 l,base_shut=v3(0,0,0); float ok=1;
    if(gt>0&&gt<best){
      V3 p=vadd(from,vmul(d,gt));
      float gm[MAT_STRIDE]={f->ground_color.x,f->ground_color.y,
        f->ground_color.z,0,f->ground_rough,0,0,0,0,0,1,
        0,0,0,18,18,0.3f,0};
      Near nr; compute_near(f,p,v3(0,0,1),v3(0,0,1),&nr);
      l=shade_point(f,p,v3(0,0,1),gm,vmul(d,-1.0f),v3(0,0,1),&nr);
      if(f->sweep.z>0){
        float px=p.x-f->sweep.x,py=p.y-f->sweep.y;
        float r=sqrtf(px*px+py*py)/f->sweep.z;
        float far=smooth_step(2.5f,12.0f,r);
        V3 glow=mixv(v3(0.55f,0.55f,0.55f),f->whor,far);
        float k=smooth_step(0.5f,3.25f,r);
        l=mixv(l,vmul(glow,f->wstrength),k);
      }
      base_shut=vmul(f->ground_color,nr.shut);
    } else if(bti>=0){
      const float *t=f->tris+(size_t)bti*TRI_STRIDE;
      const float *inst=f->insts+(size_t)bii*INST_STRIDE;
      const float *m=f->mats+(size_t)(int)inst[2]*MAT_STRIDE;
      const float *xa=inst+3;
      int identity=xa[0]==1&&xa[5]==1&&xa[10]==1&&xa[1]==0&&xa[2]==0
        &&xa[3]==0&&xa[4]==0&&xa[6]==0&&xa[7]==0&&xa[8]==0&&xa[9]==0
        &&xa[11]==0;
      if(identity) xa=NULL;
      float w0=1-bu-bv;
      V3 p=vadd(from,vmul(d,best));
      V3 n=v3(0,0,0);
      float ws[3]={w0,bu,bv};
      for(int k=0;k<3;k++)
        n=vadd(n,vmul(v3(t[9+k*3],t[9+k*3+1],t[9+k*3+2]),ws[k]));
      n=xform_n(xa,vnorm(n));
      if(vdot(n,d)>0) n=vmul(n,-1.0f);
      Near nr; compute_near(f,p,n,n,&nr);
      l=shade_point(f,p,n,m,vmul(d,-1.0f),n,&nr);
      base_shut=vmul(v3(m[0],m[1],m[2]),nr.shut*(1.0f-m[3]));
    } else {
      l=vadd(sky_color_k(f,d,1.0f),glow_light(f,NULL,from,d,d,0.0f));
    }
    rows_l[i]=l; rows_b[i]=base_shut; rows_ok[i]=ok;
  }
  V3 sum=v3(0,0,0),much=v3(0,0,0); float nn=1e-9f;
  for(int i=0;i<512;i++){
    int row=i/32;
    float pol=FPI*(0.5f+row)/16.0f;
    float okw=rows_ok[i]*sinf(pol)*FPI*FPI/256.0f;
    sum=vadd(sum,vmul(rows_l[i],okw));
    much=vadd(much,vmul(rows_b[i],okw));
    nn+=okw;
  }
  V3 mean=v3(sum.x/(nn-much.x*0.8f),sum.y/(nn-much.y*0.8f),
             sum.z/(nn-much.z*0.8f));
  for(int i=0;i<512;i++)
    f->far_table[i]=rows_ok[i]>0
      ? vadd(rows_l[i],vmulv(rows_b[i],mean)) : mean;
  f->far_ready=1;
}


/* upstream net/between(): around() at every GRID=4th pixel,
   interpolated by plane/normal weights; lamp range > 0.12
   becomes the -1 marker lamp() looks at again. */
typedef struct { int valid; V3 p,n,ng; Near nr; } Knot;
static V3 pixel_dir(Fast *f,float px,float py){
  if(f->ortho_h>0) return f->fwd;
  float u=(2.0f*px/f->w-1.0f)*f->tan_half*f->aspect;
  float v=(1.0f-2.0f*py/f->h+f->shift_y)*f->tan_half;
  return vnorm(vadd(f->fwd,vadd(vmul(f->right,u),vmul(f->up,v))));
}
static int knot_surface(Fast *f,int x,int y,V3 *p,V3 *n,V3 *ng){
  size_t base=((size_t)y*f->w+x)*8;
  int ti=f->tri_id[base], ii=f->inst_id[base];
  V3 dir=pixel_dir(f,x+0.5f,y+0.5f);
  if(ti>=0){
    const float *t=f->tris+(size_t)ti*TRI_STRIDE;
    const float *inst=f->insts+(size_t)ii*INST_STRIDE;
    const float *m=f->mats+(size_t)(int)inst[2]*MAT_STRIDE;
    const float *xa=inst+3;
    int identity=xa[0]==1&&xa[5]==1&&xa[10]==1&&xa[1]==0&&xa[2]==0
      &&xa[3]==0&&xa[4]==0&&xa[6]==0&&xa[7]==0&&xa[8]==0&&xa[9]==0
      &&xa[11]==0;
    if(identity) xa=NULL;
    float w1=f->bary[base*2],w2=f->bary[base*2+1],w0=1-w1-w2;
    float ws[3]={w0,w1,w2};
    *p=v3(0,0,0); *n=v3(0,0,0);
    for(int k=0;k<3;k++){
      *p=vadd(*p,vmul(v3(t[k*3],t[k*3+1],t[k*3+2]),ws[k]));
      *n=vadd(*n,vmul(v3(t[9+k*3],t[9+k*3+1],t[9+k*3+2]),ws[k]));
    }
    *p=xform_p(xa,*p);
    *n=xform_n(xa,vnorm(*n));
    if(vdot(*n,dir)>0&&m[9]<=0.01f) *n=vmul(*n,-1.0f);
    *ng=*n;
    return 1;
  }
  if(f->ground_on&&!f->transparent&&fabsf(dir.z)>1e-9f){
    float gt=(f->ground_z-f->eye.z)/dir.z;
    if(gt>0){
      *p=vadd(f->eye,vmul(dir,gt));
      *n=*ng=v3(0,0,dir.z<0?1.0f:-1.0f);
      return 1;
    }
  }
  return 0;
}
typedef struct { Knot *knots; int gw,j0; } Net;
static void net_build(Fast *f,int y0,int y1,Net *net){
  net->gw=(f->w+3)/4+2;
  net->j0=y0/4;
  int j1=(y1-1)/4+1;
  int gh=j1-net->j0+1;
  net->knots=calloc((size_t)net->gw*gh,sizeof(Knot));
  if(!net->knots) return;
  for(int j=net->j0;j<=j1;j++)
    for(int i=0;i<net->gw;i++){
      int kx=i*4<f->w?i*4:f->w-1;
      int ky=j*4<f->h?j*4:f->h-1;
      Knot *kn=&net->knots[(size_t)(j-net->j0)*net->gw+i];
      kn->valid=knot_surface(f,kx,ky,&kn->p,&kn->n,&kn->ng);
      if(kn->valid) compute_near(f,kn->p,kn->n,kn->ng,&kn->nr);
    }
}
static void near_between(Fast *f,Net *net,float px,float py,
                         V3 p,V3 n,V3 ng,int shine,Near *a){
  if(!net->knots){ compute_near(f,p,n,ng,a); return; }
  float xq=floorf(px)*0.25f, yq=floorf(py)*0.25f;
  int i=(int)floorf(xq), j=(int)floorf(yq);
  float d=fmaxf(vlen(vsub(p,f->eye)),0.01f);
  float w[4]; const Knot *kn[4];
  float sum=1e-9f;
  for(int k=0;k<4;k++){
    int ii=i+k%2, jj=j+k/2;
    kn[k]=NULL; w[k]=0;
    if(ii<0||ii>=net->gw||jj<net->j0) continue;
    const Knot *q=&net->knots[(size_t)(jj-net->j0)*net->gw+ii];
    if(!q->valid) continue;
    float share=(1.0f-fabsf(ii-xq))*(1.0f-fabsf(jj-yq))+1e-3f;
    float near_=partf(1.0f-fabsf(vdot(vsub(q->p,p),ng))/(d*0.02f));
    float same=partf(vdot(q->n,n)*4.0f-3.0f);
    w[k]=share*near_*same;
    kn[k]=q;
    sum+=w[k];
  }
  if(sum<0.02f){ compute_near(f,p,n,ng,a); return; }
  float inv=1.0f/sum;
  a->e=v3(0,0,0); a->shut=0;
  for(int k=0;k<WAYS;k++) a->free_[k]=0;
  for(int li=0;li<MAX_LIGHTS;li++) a->lit[li]=0;
  for(int k=0;k<4;k++){
    if(!kn[k]||w[k]<=0) continue;
    float wk=w[k]*inv;
    a->e=vadd(a->e,vmul(kn[k]->nr.e,wk));
    a->shut+=kn[k]->nr.shut*wk;
    if(shine) for(int q=0;q<WAYS;q++)
      a->free_[q]+=kn[k]->nr.free_[q]*wk;
    for(int li=0;li<MAX_LIGHTS;li++)
      a->lit[li]+=kn[k]->nr.lit[li]*wk;
  }
  for(int li=0;li<MAX_LIGHTS;li++){
    float lo=1.0f,hi=0;
    for(int k=0;k<4;k++){
      if(!kn[k]||w[k]<=0){ hi=1e6f; continue; }
      float v=kn[k]->nr.lit[li];
      if(v<lo) lo=v;
      if(v>hi) hi=v;
    }
    if(hi-lo>0.12f) a->lit[li]=-1.0f;
  }
}
static void shade_band(void *arg) {
  ShadeBand *b = arg; Fast *f = b->f;
  int ch = f->transparent ? 4 : 3;
  Net net; net_build(f,b->y0,b->y1,&net);
  for (int y = b->y0; y < b->y1; y++) {
    for (int x = 0; x < f->w; x++) {
      size_t base = ((size_t)y * f->w + x) * 8;
      /* group the 8 subsamples by triangle: depth/id at 8x,
         shading once per distinct surface in the pixel,
         weighted by coverage (upstream draw.rt shape) */
      int ids[8]; int iids[8]; int cnt[8];
      float bw1[8], bw2[8], sumx[8], sumy[8]; int ng = 0;
      for (int s = 0; s < f->ss; s++) {
        int ti = f->tri_id[base+s];
        int ii = f->inst_id[base+s];
        int g = 0;
        /* upstream alike(): same material, first normals alike
           (dot > 0.96), not windows; shade once at the centroid */
        while (g < ng) {
          if (ids[g] == ti && iids[g] == ii) break;
          if (ti >= 0 && ids[g] >= 0 && iids[g] == ii) {
            const float *ta = f->tris + (size_t)ids[g]*TRI_STRIDE;
            const float *tb = f->tris + (size_t)ti*TRI_STRIDE;
            float d = ta[9]*tb[9] + ta[10]*tb[10] + ta[11]*tb[11];
            const float *inst = f->insts + (size_t)ii*INST_STRIDE;
            const float *m = f->mats
              + (size_t)(int)inst[2]*MAT_STRIDE;
            if (d > 0.96f && (int)m[17] != 11) break;
          }
          g++;
        }
        if (g == ng) { ids[ng] = ti; iids[ng] = ii; cnt[ng] = 0;
                       bw1[ng] = 0; bw2[ng] = 0;
                       sumx[ng] = 0; sumy[ng] = 0; ng++; }
        cnt[g]++;
        bw1[g] += f->bary[(base+s)*2];
        bw2[g] += f->bary[(base+s)*2+1];
        sumx[g] += SUB[s][0]; sumy[g] += SUB[s][1];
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
      for (int g = 0; g < ng; g++) {
        /* upstream paint(): look at the group's centroid */
        float px = x + sumx[g]/cnt[g], py = y + sumy[g]/cnt[g];
        V3 dir;
        if (f->ortho_h > 0) dir = f->fwd;
        else {
          float u = (2.0f*px/f->w - 1.0f) * f->tan_half * f->aspect;
          float v = (1.0f - 2.0f*py/f->h + f->shift_y) * f->tan_half;
          dir = vnorm(vadd(f->fwd,
                      vadd(vmul(f->right, u), vmul(f->up, v))));
        }
        int ti = ids[g];
        float wgt = cnt[g] / (float)f->ss;
        if (ti == -1) {
          /* The ground quad's corners sit behind the camera, so
             it often never rasterises; an empty subsample whose
             ray falls to the ground plane is ground, not sky
             (upstream draw.rt fills the plane analytically). */
          float gt = (f->ground_on && !f->transparent
                      && dir.z < -1e-9f)
            ? (f->ground_z - f->eye.z) / dir.z : -1.0f;
          if (gt > 0) {
            V3 p = vadd(f->eye, vmul(dir, gt));
            float gm[MAT_STRIDE] = {f->ground_color.x,
              f->ground_color.y, f->ground_color.z, 0,
              f->ground_rough, 0,0,0, 0, 0, 1,
              0,0,0, 18, 18, 0.3f, 0};
            Near nr; near_between(f,&net,px,py,p,v3(0,0,1),
              v3(0,0,1),f->ground_rough<0.6f,&nr);
            V3 l = shade_point(f, p, v3(0,0,1), gm,
                               vmul(dir, -1.0f), v3(0,0,1), &nr);
            if (f->sweep.z > 0) {
              float px = p.x - f->sweep.x, py = p.y - f->sweep.y;
              float r = sqrtf(px*px + py*py) / f->sweep.z;
              float far = clampf((r - 2.5f) / 9.5f, 0, 1);
              far = far*far*(3 - 2*far);
              float k = clampf((r - 0.5f) / 2.75f, 0, 1);
              k = k*k*(3 - 2*k);
              V3 glow = vadd(vmul(v3(0.55f,0.55f,0.55f), 1-far),
                             vmul(f->whor, far));
              l = vadd(vmul(l, 1-k),
                       vmul(glow, k * f->wstrength));
            }
            acc = vadd(acc, vmul(l, wgt));
            alpha_acc += wgt;
          } else if (!f->transparent)
            acc = vadd(acc, vmul(vadd(sky_color_k(f, dir, 1.0f),
              glow_light(f,NULL,f->eye,dir,dir,0.0f)), wgt));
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
            0,0,0, 18, 18, 0.3f, 0}; /* ground: paint noise */
          Near nr; near_between(f,&net,px,py,p,v3(0,0,1),
            v3(0,0,1),f->ground_rough<0.6f,&nr);
          V3 l = shade_point(f, p, v3(0,0,1), gm,
                             vmul(dir, -1.0f), v3(0,0,1), &nr);
          if (f->sweep.z > 0) {
            float px = p.x - f->sweep.x, py = p.y - f->sweep.y;
            float r = sqrtf(px*px + py*py) / f->sweep.z;
            float far = clampf((r - 2.5f) / 9.5f, 0, 1);
            far = far*far*(3 - 2*far);
            float k = clampf((r - 0.5f) / 2.75f, 0, 1);
            k = k*k*(3 - 2*k);
            V3 glow = vadd(vmul(v3(0.55f,0.55f,0.55f), 1-far),
                           vmul(f->whor, far));
            l = vadd(vmul(l, 1-k), vmul(glow, k * f->wstrength));
          }
          acc = vadd(acc, vmul(l, wgt));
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
        if (f->ortho_h <= 0) {
          V3 q0 = xform_p(xa, v3(t[0],t[1],t[2]));
          V3 q1 = xform_p(xa, v3(t[3],t[4],t[5]));
          V3 q2 = xform_p(xa, v3(t[6],t[7],t[8]));
          V3 fn = vcross(vsub(q1,q0), vsub(q2,q0));
          float den = vdot(dir, fn);
          if (fabsf(den) > 1e-12f) {
            float tt = vdot(vsub(q0,f->eye), fn) / den;
            if (tt > 0) {
              p = vadd(f->eye, vmul(dir, tt));
              V3 e1 = vsub(q1,q0), e2 = vsub(q2,q0), ep = vsub(p,q0);
              float d00 = vdot(e1,e1), d01 = vdot(e1,e2);
              float d11 = vdot(e2,e2), d20 = vdot(ep,e1);
              float d21 = vdot(ep,e2);
              float dd = d00*d11 - d01*d01;
              if (fabsf(dd) > 1e-12f) {
                ws[1] = (d11*d20 - d01*d21)/dd;
                ws[2] = (d00*d21 - d01*d20)/dd;
                ws[0] = 1.0f - ws[1] - ws[2];
              }
            }
          }
        }
        if (p.x==0 && p.y==0 && p.z==0) {
          for (int k = 0; k < 3; k++)
            p = vadd(p, vmul(v3(t[k*3],t[k*3+1],t[k*3+2]), ws[k]));
          p = xform_p(xa, p);
        }
        for (int k = 0; k < 3; k++)
          n = vadd(n, vmul(v3(t[9+k*3],t[9+k*3+1],t[9+k*3+2]), ws[k]));
        n = xform_n(xa, vnorm(n));
        V3 ng = n;
        if (vdot(n, dir) > 0 && m[9] <= 0.01f) { n = vmul(n,-1.0f); ng = n; }
        Near nr; near_between(f,&net,px,py,p,n,ng,
          m[4]<0.6f||m[30]+m[9]>0,&nr);
        V3 c = shade_point(f, p, n, m, vmul(dir, -1.0f), ng, &nr);
        if (f->glass_only && (m[9] > 0.01f || m[10] < 0.99f)) {
          /* upstream through(): refraction-offset under-layer,
             fresnel_dielectric mix with mirror, direct glint only,
             then alpha mix over the under picture */
          size_t gi = ((size_t)y * f->w + x) * 3;
          V3 behind0 = v3(f->hdr[gi], f->hdr[gi+1], f->hdr[gi+2]);
          V3 behind = behind0;
          float ior = m[32]>0?m[32]:1.45f;
          if (m[9] > 0.01f) {
            float ex=inst[18]-inst[15], ey=inst[19]-inst[16],
                  ez=inst[20]-inst[17];
            float thick = 1.0f/sqrtf((dir.x/fmaxf(ex,1e-6f))*(dir.x/fmaxf(ex,1e-6f))
              +(dir.y/fmaxf(ey,1e-6f))*(dir.y/fmaxf(ey,1e-6f))
              +(dir.z/fmaxf(ez,1e-6f))*(dir.z/fmaxf(ez,1e-6f)));
            float deep = vlen(vsub(p,f->eye)) + thick;
            float focal = f->ortho_h>0 ? f->h/(2.0f*f->ortho_h)
                                       : f->h/(2.0f*f->tan_half);
            float off = thick*(1.0f-1.0f/ior)*0.5f/fmaxf(deep,1e-6f)*focal;
            float sx = x - vdot(n,f->right)*off;
            float sy = y + vdot(n,f->up)*off;
            int x0=(int)floorf(sx), y0=(int)floorf(sy);
            float tx=sx-x0, ty=sy-y0;
            V3 g=v3(0,0,0);
            for(int kk=0;kk<4;kk++){
              int xx=x0+(kk%2), yy=y0+(kk/2);
              xx=xx<0?0:xx>=f->w?f->w-1:xx;
              yy=yy<0?0:yy>=f->h?f->h-1:yy;
              float wgt2=(1-fabsf(xx-sx))*(1-fabsf(yy-sy));
              size_t ii=((size_t)yy*f->w+xx)*3;
              g=vadd(g,vmul(v3(f->hdr[ii],f->hdr[ii+1],f->hdr[ii+2]),wgt2));
            }
            behind=g;
            V3 base=v3(m[0],m[1],m[2]);
            V3 absorb=base;
            if(m[33]>0){
              float ee=thick/m[33];
              absorb=v3(powf(fmaxf(base.x,1e-4f),ee),
                        powf(fmaxf(base.y,1e-4f),ee),
                        powf(fmaxf(base.z,1e-4f),ee));
            }
            float cdot=vdot(n,dir);
            V3 refl=vnorm(vsub(dir,vmul(n,2.0f*cdot)));
            float fres=fresnel_dielectric(fabsf(cdot),ior);
            V3 gg=mixv(vmulv(behind,absorb),
                       mirror_light(f,&nr,p,ng,refl,clampf(m[4],0.03f,1),nr.e),
                       fres);
            V3 glint=direct_light(f,p,n,ng,v3(0,0,0),m[3],
                       fmaxf(clampf(m[4],0.03f,1),0.08f),ior,
                       v3(m[34],m[35],m[36]),m[31],m[30],
                       vmul(dir,-1.0f),v3(0,0,0),&nr);
            V3 emit=vmul(v3(m[5],m[6],m[7]),m[8]);
            c=mixv(c,vadd(vadd(gg,glint),emit),
                   m[9]*(1.0f-m[3]));
          }
          c=mixv(behind0,c,partf(m[10]));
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
  free(net.knots);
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
    f.ao_strength = e ? clampf((float)atof(e), 0, 1.5f) : 0.8f; }
  { const char *e = getenv("BOB_FAST_SS");
    f.ss = e ? atoi(e) : 8;
    if (f.ss < 1) f.ss = 1; if (f.ss > 8) f.ss = 8; }
  f.sky_w = (int)prm[44]; f.sky_h = (int)prm[45];
  f.sky_rot = prm[46]; f.sky_blend = prm[47];
  f.shift_y = Wosize_val(params_v) > 48 ? (float)prm[48] : 0.0f;
  f.sweep = Wosize_val(params_v) > 51
    ? v3(prm[49], prm[50], prm[51]) : v3(0, 0, 0);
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
      f.sky_axis[i] = sky_hemi(&f, v3(AX[i][0],AX[i][1],AX[i][2])); }
  for (int li = 0; li < nlights && li < MAX_LIGHTS; li++) {
    const float *L = lights + (size_t)li * LIGHT_STRIDE;
    f.lkind[li] = (int)L[0];
    f.lpos[li] = v3(L[1], L[2], L[3]);
    f.ldir[li] = vnorm(v3(L[4], L[5], L[6]));
    f.lcol[li] = v3(L[7], L[8], L[9]);
    f.lpower[li] = L[10];
    f.lsize[li] = fmaxf(L[11], 0.01f);
    f.lsize2[li] = L[12] > 0 ? L[12] : f.lsize[li];
    f.lrect[li] = L[12] > 0;
    f.louter[li] = cosf(L[13] * 0.5f * 3.14159265f / 180.0f);
    f.lblend[li] = L[16];
    f.linner[li] = cosf(L[13] * 0.5f
      * (1.0f - clampf(L[16],0,1)) * 3.14159265f / 180.0f);
    f.lradius[li] = L[14];
    f.lsoft[li] = (int)L[15];
    if (f.lkind[li] == 0)
      f.dim += f.lpower[li]
        * fmaxf(f.lcol[li].x,fmaxf(f.lcol[li].y,f.lcol[li].z))
        * 0.003f;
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
  f.mid = vmul(vadd(lo,hi),0.5f);
  f.ball = fmaxf(vlen(vsub(hi,lo))*0.5f,0.1f) + 0.001f;
  /* room_down: lit ground radiance for the far table */
  {
    float irr = 0;
    for (int li = 0; li < nlights && li < MAX_LIGHTS; li++) {
      V3 wi; float t;
      if (f.lkind[li] == 0) { wi = vmul(f.ldir[li],-1.0f); t = 1; }
      else { V3 d = vsub(f.lpos[li],f.mid);
             t = fmaxf(vlen(d),1e-4f); wi = vmul(d,1.0f/t); }
      float c = fmaxf(wi.z,0.0f);
      if (f.lkind[li] == 1) {
        float area = f.lsize[li]*f.lsize2[li];
        float le = f.lpower[li]/(3.14159265f*area);
        float much = fmaxf(-vdot(wi,f.ldir[li]),0)*area
                     /(t*t+area/3.14159265f);
        irr += le*much*c/3.14159265f;
      } else if (f.lkind[li] == 0) {
        irr += f.lpower[li]*c/3.14159265f;
      } else {
        irr += f.lpower[li]/(4*3.14159265f*t*t)*c/3.14159265f;
      }
    }
    f.room_down = vmul(f.ground_color,
      irr + lumv(f.sky_axis[4])*0.66f);
  }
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
  build_ways(&f, nthreads);
  build_sky(&f);
  gather_ways(&f,f.sky_table[0],f.way_sky);
  for (int k = 0; k < WAYS; k++)
    f.way_room[k] = vmul(room_radiance(&f,f.way_dir[k]),
                         3.14159265f/8.0f);
  build_far(&f);
  gather_ways(&f,f.far_table,f.way_room);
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
  /* upstream meter() over the drawn rows: lev = mean of
     min(lum,4); gain = clamp((clamp(lev,low,top)/lev)^0.75,
     0.01, 2.5); re-tonemap hdr at exposure*gain and report
     the gain back in params[54] to hold across frames. */
  if (Wosize_val(params_v) > 54 && prm[53] >= 0) {
    double sum = 0, n = 1e-9;
    for (size_t i = 0; i < npix; i++) {
      double v = 0.2126 * f.hdr[i*3] + 0.7152 * f.hdr[i*3+1]
               + 0.0722 * f.hdr[i*3+2];
      if (!f.transparent || v > 0) {
        sum += v < 4 ? v : 4; n += 1;
      }
    }
    double lev = sum / n;
    double cl = lev < prm[52] ? prm[52]
              : lev > prm[53] ? prm[53] : lev;
    double gain = pow(cl / fmax(lev, 1e-9), 0.75);
    gain = gain < 0.01 ? 0.01 : gain > 2.5 ? 2.5 : gain;
    int ch = f.transparent ? 4 : 3;
    for (size_t i = 0; i < npix; i++) {
      f.out[i*ch]   = to_byte(f.hdr[i*3],   f.exposure * gain);
      f.out[i*ch+1] = to_byte(f.hdr[i*3+1], f.exposure * gain);
      f.out[i*ch+2] = to_byte(f.hdr[i*3+2], f.exposure * gain);
    }
    Store_double_field(params_v, 54, gain);
  }
  for (int li = 0; li < MAX_LIGHTS; li++) {
    free(f.shadow[li]); free(f.shadow_mip[li][0]);
    free(f.shadow_mip[li][1]);
  }
  for (int k = 0; k < WAYS; k++) {
    free(f.way_shadow[k]); free(f.way_mip[k][0]);
    free(f.way_mip[k][1]);
  }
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
