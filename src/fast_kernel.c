/* fast_kernel.c -- --fast drawing mode (upstream render/draw.rt
 * counterpart): rasterization, no rays.  8 subsamples per pixel
 * (depth + triangle id + barycentrics), shadow maps with PCF
 * soft shadows per light, hemisphere environment from the world
 * plus light-derived ambient (the room lamps of draw.rt, here
 * folded into a directional ambient table), screen-space glass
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
  /* subsample buffers: 8 per pixel */
  float *depth;      /* 1/z, 0 = empty */
  int *tri_id;       /* -1 empty, -2 ground */
  float *bary;       /* 2 per subsample */
  float *shadow[MAX_LIGHTS];
  V3 sh_eye[MAX_LIGHTS], sh_right[MAX_LIGHTS], sh_up[MAX_LIGHTS],
     sh_fwd[MAX_LIGHTS];
  float sh_half[MAX_LIGHTS], sh_near[MAX_LIGHTS], sh_far[MAX_LIGHTS];
  int sh_ok[MAX_LIGHTS];
  unsigned char *out;
  float *hdr;        /* linear rgb per pixel, for glass pass */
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
    *sy = f->h * 0.5f - vdot(q, f->up) * s;
    *iz = 1.0f - z * 0.001f;
    return 1;
  }
  if (z < 1e-4f) return 0;
  float s = (float)f->h * 0.5f / (f->tan_half * z);
  *sx = f->w * 0.5f + vdot(q, f->right) * s;
  *sy = f->h * 0.5f - vdot(q, f->up) * s;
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
  for (int ti = tstart; ti < tstart + tcount; ti++) {
    const float *t = f->tris + (size_t)ti * TRI_STRIDE;
    int mi = (int)inst[2];
    const float *m = f->mats + (size_t)mi * MAT_STRIDE;
    int glass = m[9] > 0.01f || m[10] < 0.99f;
    if ((b->pass == 0 && glass) || (b->pass == 1 && !glass)) continue;
    V3 p[3]; float sx[3], sy[3], iz[3];
    int ok = 1;
    for (int k = 0; k < 3; k++) {
      p[k] = xform_p(xa, v3(t[k*3], t[k*3+1], t[k*3+2]));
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
    for (int s = 0; s < 8; s++) {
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
        for (int s = 0; s < 8; s++) {
          float w0 = cw0 + so0[s];
          float w1 = cw1 + so1[s];
          float w2 = 1.0f - w0 - w1;
          if (w0 < -1e-6f || w1 < -1e-6f || w2 < -1e-6f) continue;
          float d = w0*iz[0] + w1*iz[1] + w2*iz[2];
          if (d > f->depth[base+s]) {
            f->depth[base+s] = d;
            f->tri_id[base+s] = ti;
            f->inst_id[base+s] = ii;
            f->bary[(base+s)*2] = w1;
            f->bary[(base+s)*2+1] = w2;
          }
        }
      }
    }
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
          for (int s = 0; s < 8; s++) {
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
static void build_shadow(Fast *f, int li, V3 lo, V3 hi) {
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
    y0 = y0 < 0 ? 0 : y0; y1 = y1 >= SHADOW_N ? SHADOW_N-1 : y1;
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
  float sum = 0; int cnt = 0;
  for (int dy = -rad; dy <= rad; dy++)
    for (int dx = -rad; dx <= rad; dx++) {
      int x = (int)u + dx, y = (int)v + dy;
      if (x < 0 || y < 0 || x >= SHADOW_N || y >= SHADOW_N) {
        sum += 1.0f; cnt++; continue;
      }
      float d = f->shadow[li][(size_t)y * SHADOW_N + x];
      sum += (d == 0 || z - bias <= d) ? 1.0f : 0.0f;
      cnt++;
    }
  return sum / cnt;
}

static V3 sky_color(Fast *f, V3 dir) {
  float t = clampf(dir.z * 0.5f + 0.5f, 0, 1);
  V3 c = t > 0.5f
    ? vadd(vmul(f->whor, 2-2*t), vmul(f->wtop, 2*t-1))
    : vadd(vmul(f->wbot, 1-2*t), vmul(f->whor, 2*t));
  return vmul(c, f->wstrength);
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

static V3 shade_point(Fast *f, V3 p, V3 n, const float *m, V3 view) {
  V3 base = v3(m[0], m[1], m[2]);
  float metal = m[3], rough = clampf(m[4], 0.03f, 1.0f);
  V3 emit = vmul(v3(m[5], m[6], m[7]), m[8]);
  /* environment ambient: hemisphere table by normal z */
  V3 amb = sky_color(f, n);
  V3 col = vmulv(base, vmul(amb, 0.55f * f->ambient_scale));
  /* light-derived room ambient (draw.rt soft lamps all round) */
  col = vadd(col, vmul(base, 0.02f * f->ambient_scale));
  for (int li = 0; li < f->nlights && li < MAX_LIGHTS; li++) {
    const float *L = f->lights + (size_t)li * LIGHT_STRIDE;
    int kind = (int)L[0];
    V3 lpos = v3(L[1], L[2], L[3]);
    V3 ldir0 = vnorm(v3(L[4], L[5], L[6]));
    V3 lcol = v3(L[7], L[8], L[9]);
    float power = L[10], size = fmaxf(L[11], 0.01f);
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
        float outer = cosf(L[13] * 3.14159265f / 180.0f);
        atten *= clampf((cosang - outer) / fmaxf(1-outer, 1e-4f), 0, 1);
      }
    }
    float ndl = vdot(n, to_l);
    if (ndl <= 0) continue;
    float sh = shadow_factor(f, li, vadd(p, vmul(n, 0.003f)),
                             size);
    sh = 0.12f + 0.88f * sh; /* bounce floor, no true GI */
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
      vmul(f->sun_color, ndl * f->sun_strength * 0.35f)));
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
      for (int s = 0; s < 8; s++) {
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
      V3 acc = v3(0,0,0); float alpha_acc = 0;
      float px = x + 0.5f, py = y + 0.5f;
      V3 dir;
      if (f->ortho_h > 0) dir = f->fwd;
      else {
        float u = (2.0f*px/f->w - 1.0f) * f->tan_half * f->aspect;
        float v = (1.0f - 2.0f*py/f->h) * f->tan_half;
        dir = vnorm(vadd(f->fwd,
                    vadd(vmul(f->right, u), vmul(f->up, v))));
      }
      for (int g = 0; g < ng; g++) {
        int ti = ids[g];
        float wgt = cnt[g] / 8.0f;
        if (ti == -1) {
          if (!f->transparent)
            acc = vadd(acc, vmul(sky_color(f, dir), wgt));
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
                                           vmul(dir, -1.0f)), wgt));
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
        V3 c = shade_point(f, p, n, m, vmul(dir, -1.0f));
        if (m[9] > 0.01f || m[10] < 0.99f) {
          float ft = 1.0f - clampf(vdot(n, vmul(dir,-1.0f)),0,1);
          float fres = 0.04f + 0.96f * ft*ft*ft*ft*ft;
          int gx = x + (int)(n.x * 24.0f);
          int gy = y - (int)(n.z * 24.0f);
          gx = gx < 0 ? 0 : gx >= f->w ? f->w-1 : gx;
          gy = gy < 0 ? 0 : gy >= f->h ? f->h-1 : gy;
          size_t gi = ((size_t)gy * f->w + gx) * 3;
          V3 behind = v3(f->hdr[gi], f->hdr[gi+1], f->hdr[gi+2]);
          float a = clampf(fres + (1.0f - m[10]), 0.05f, 0.95f);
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
                                value out_v, value insts_v) {
  CAMLparam5(tris_v, mats_v, lights_v, params_v, out_v);
  CAMLxparam1(insts_v);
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
  f.out = (unsigned char *)Bytes_val(out_v);
  size_t npix = (size_t)f.w * f.h;
  f.depth = calloc(npix * 8, sizeof(float));
  f.tri_id = malloc(npix * 8 * sizeof(int));
  f.inst_id = malloc(npix * 8 * sizeof(int));
  f.bary = calloc(npix * 8 * 2, sizeof(float));
  f.hdr = calloc(npix * 3, sizeof(float));
  for (size_t i = 0; i < npix * 8; i++) {
    f.tri_id[i] = -1; f.inst_id[i] = -1;
  }
  /* scene bounds for shadow maps */
  V3 lo = v3(1e30f,1e30f,1e30f), hi = v3(-1e30f,-1e30f,-1e30f);
  for (int ii = 0; ii < ninsts; ii++) {
   const float *inst = insts + (size_t)ii * INST_STRIDE;
   const float *xa = inst + 3;
  for (int i = (int)inst[0]; i < (int)inst[0] + (int)inst[1]; i++) {
    const float *t = tris + (size_t)i * TRI_STRIDE;
    for (int k = 0; k < 3; k++) {
      V3 p = xform_p(xa, v3(t[k*3], t[k*3+1], t[k*3+2]));
      lo = v3(fminf(lo.x,p.x), fminf(lo.y,p.y), fminf(lo.z,p.z));
      hi = v3(fmaxf(hi.x,p.x), fmaxf(hi.y,p.y), fmaxf(hi.z,p.z));
    }
  }
  }
  if (ntris == 0) { lo = v3(-1,-1,-1); hi = v3(1,1,1); }
  for (int li = 0; li < nlights && li < MAX_LIGHTS; li++)
    build_shadow(&f, li, lo, hi);
  /* pass 0 opaque, shade, pass 1 glass over hdr */
  run_bands(&f, 0, nthreads);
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
  CAMLreturn(Val_unit);
}
CAMLprim value caml_fast_render_bc(value *argv, int argn) {
  (void)argn;
  return caml_fast_render(argv[0], argv[1], argv[2], argv[3],
                          argv[4], argv[5]);
}
