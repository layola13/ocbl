#!/usr/bin/env bash
# Build the blender plugin server executable: json + plugin_sdk
# + blender_common + server, thin like swarm/cxu-savmtool.
set -euo pipefail
cd "$(dirname "$0")"
if [ -n "${OCOC_LIB:-}" ]; then LIB="$OCOC_LIB"
elif [ -f ../../lib/json.ml ]; then LIB="../../lib"
else LIB="./lib"; fi
stage="$(mktemp -d)"
# C kernels compiled once, reused by server+bob (was 2x, trace_kernel alone 70% of build)
trap 'rm -rf "$stage"' EXIT
cp "$LIB/json.ml" "$LIB/plugin_sdk.ml" blender_common.ml server.ml bob_cli.ml spec_text.ml "$stage/"
cp src/*.ml src/gaussian_kernel.c src/bvh_kernel.c src/denoise_kernel.c src/trace_kernel.c src/eval_hot_kernel.c src/fast_kernel.c src/sculpt_kernel.c src/mv_kernel.c src/csgfit_kernel.c src/morph_kernel.c "$stage/"
(cd "$stage" && pids=""; for k in morph_kernel.c bvh_kernel.c denoise_kernel.c trace_kernel.c eval_hot_kernel.c fast_kernel.c gaussian_kernel.c sculpt_kernel.c mv_kernel.c csgfit_kernel.c; do if [ "${BOB_JOBS:-}" = 1 ]; then cc -O3 -I"$(ocamlc -where)" -ffp-contract=off -fno-math-errno -c "$k" || exit 1; else cc -O3 -I"$(ocamlc -where)" -ffp-contract=off -fno-math-errno -c "$k" & pids="$pids $!"; fi; done; for pid in $pids; do wait $pid || exit 1; done)
if [ -z "${BOB_SKIP_SERVER:-}" ]; then
(cd "$stage" && ocamlopt -ccopt -static -ccopt -s -ccopt -Wl,--no-export-dynamic -ccopt -O3 -ccopt -ffp-contract=off -ccopt -fno-math-errno -thread -o "$OLDPWD/server" unix.cmxa \
  threads.cmxa json.ml plugin_sdk.ml math.ml morph.ml mpfb_face.ml mpfb_macro.ml eval_kernel.ml mesh.ml fall.ml mpfb_data.ml mpfb_aux_data.ml mpfb.ml mpfb_character.ml csg.ml num.ml real.ml rig.ml anim.ml at.ml blend.ml cli.ml conv.ml decimate.ml export.ml fbx.ml files.ml flat.ml gauge.ml inset.ml lang.ml main.ml mend.ml calibrate.ml sculpt.ml implicit.ml ops.ml gaussian.ml packed.ml read.ml render.ml text.ml unwrap.ml uv.ml vector2d.ml constraint_engine.ml wireframe.ml gate.ml blender_common.ml server.ml morph_kernel.o bvh_kernel.o denoise_kernel.o trace_kernel.o eval_hot_kernel.o fast_kernel.o gaussian_kernel.o sculpt_kernel.o mv_kernel.o csgfit_kernel.o -cclib -lm -cclib -lpthread)
chmod +x server
echo "built: server"
ls -la server
fi
# Lazy entry for bob: a user-provided main (the OCaml runtime
# explicitly supports overriding main and calling caml_main
# later) answers version/help/no-args/spec in C, plus the
# small exact subsets below (unknown command, inspect/
# convert with too few arguments, and a trivial eval whose
# script is only whitespace/comments), so those paths pay
# no OCaml startup.  That startup is dominated by
# caml_init_frame_descriptors walking every module frametable
# (~1.07MB across this program) to build its hash table, plus
# module entry code: ~2.2-2.9ms and ~332 minor faults for
# `bob version`, vs ~44 faults through this stub.  Static
# linking and stripping were already optimal (dynamic and
# static-pie measured slower); GC parameters and madvise
# prefetch measured no effect.  Every other command falls
# through to caml_main unchanged, so eval/render still pay
# full module init (a real eval can reach the interpreter,
# mesh/CSG, materials, render and every export format, so
# there is no small exact subset to answer in C).  The
# version/help/usage strings below duplicate bob_cli.ml's
# output and must be kept in sync with it; the spec text is
# generated from spec_text.ml at build time, never copied.
cat > "$stage/gen_spec.ml" <<'EOF'
let () =
  let text = Spec_text.text in
  print_string "static const char bob_spec_text[] =\n";
  let buf = Buffer.create 1024 in
  let flush () =
    if Buffer.length buf > 0 then begin
      print_string "  \"";
      print_string (Buffer.contents buf);
      print_string "\"\n";
      Buffer.clear buf
    end in
  String.iter (fun c ->
    let code = Char.code c in
    let esc =
      match c with
      | '"' -> "\\\""
      | '\\' -> "\\\\"
      | '\n' -> "\\n"
      | '\r' -> "\\r"
      | '\t' -> "\\t"
      | c when code >= 32 && code < 127 -> String.make 1 c
      | _ -> Printf.sprintf "\\%03o" code in
    if Buffer.length buf + String.length esc > 900 then flush ();
    Buffer.add_string buf esc) text;
  flush ();
  print_string "  \"\";\n";
  Printf.printf "static const size_t bob_spec_len = %d;\n"
    (String.length text)
EOF
(cd "$stage" && ocamlopt -o gen_spec spec_text.ml gen_spec.ml \
  && ./gen_spec > bob_spec.h)
cat > "$stage/bob_main.c" <<'EOF'
#define _GNU_SOURCE
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#include "bob_spec.h"
extern void caml_main(char **argv);
extern void caml_do_exit(int retcode);
static void emit_len(int fd, const char *s, size_t n) {
  while (n > 0) {
    ssize_t w = write(fd, s, n);
    if (w <= 0) break;
    s += w; n -= (size_t)w;
  }
}
static void emit(const char *s) { emit_len(1, s, strlen(s)); }
/* upstream lang.rt spec_text: core for no topic, @TOPIC
   section, all, else lines having it as a word (or at
   all) with indented followers after the core. */
static long spec_find(const char *pat, size_t from) {
  size_t lp = strlen(pat);
  if (lp == 0) return (long)from;
  for (size_t i = from; i + lp <= bob_spec_len; i++)
    if (!memcmp(bob_spec_text + i, pat, lp)) return (long)i;
  return -1;
}
static int line_has(const char *l, size_t n, const char *pat) {
  size_t lp = strlen(pat);
  if (lp == 0) return 1;
  for (size_t i = 0; i + lp <= n; i++)
    if (!memcmp(l + i, pat, lp)) return 1;
  return 0;
}
static int spec_part(char c) {
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
      || c == '_' || (c >= '0' && c <= '9');
}
static int line_has_word(const char *l, size_t n, const char *t) {
  size_t lt = strlen(t);
  if (!lt) return 0;
  for (size_t i = 0; i + lt <= n; i++) {
    if (memcmp(l + i, t, lt)) continue;
    size_t e = i + lt;
    int many = e < n && l[e] == 's' && !(e + 1 < n && l[e+1] == '=');
    if (!(i > 0 && spec_part(l[i-1]))
        && !(e + (many ? 1 : 0) < n
             && spec_part(l[e + (many ? 1 : 0)])))
      return 1;
  }
  return 0;
}
static int run_spec(int argc, char **argv) {
  const char *t = argc > 2 ? argv[2] : "";
  if (!strcmp(t, "all")) {
    emit_len(1, bob_spec_text, bob_spec_len);
    return 0;
  }
  long topic = -1;
  if (!t[0]) topic = 0;
  else {
    char pat[512];
    if (strlen(t) + 4 < sizeof pat) {
      snprintf(pat, sizeof pat, "\n@%s\n", t);
      long i = spec_find(pat, 0);
      if (i >= 0) topic = i + 1;
    }
  }
  if (topic >= 0) {
    long e = spec_find("\n@", (size_t)topic + 1);
    if (e < 0) e = (long)bob_spec_len;
    emit_len(1, bob_spec_text + topic, (size_t)(e - topic));
    emit_len(1, "\n", 1);
    return 0;
  }
  long core = spec_find("\n@", 0);
  if (core < 0) core = 0;
  char tparen[512];
  snprintf(tparen, sizeof tparen, "%s(", t);
  for (int own = 1; own >= 0; own--) {
    /* first pass only decides emptiness via a dry run */
    size_t total = 0;
    for (int pass = 0; pass < 2; pass++) {
      int on = 9;
      size_t i = 0;
      while (i < bob_spec_len) {
        long j = spec_find("\n", i);
        size_t end = j < 0 ? bob_spec_len : (size_t)j;
        const char *l = bob_spec_text + i;
        size_t n = end - i;
        int hit = !(n >= 5 && !memcmp(l, " More", 5))
          && (own ? line_has_word(l, n, t) : line_has(l, n, t));
        int pad = (n > 0 && l[0] == ' ') + (n > 1 && l[1] == ' ');
        if (pad <= on)
          on = (hit && (long)i > core
                && (line_has(l, n, tparen)
                    || (n - pad >= strlen(t)
                        && !memcmp(l + pad, t, strlen(t)))))
               ? pad : 9;
        if (hit || pad > on) {
          if (pass) { emit_len(1, l, n); emit_len(1, "\n", 1); }
          total += n + 1;
        }
        i = end + 1;
      }
      if (!total) break;
    }
    if (total) { emit_len(1, "\n", 1); return 0; }
  }
  emit_len(2, "error: no spec topic '", 22);
  emit_len(2, t, strlen(t));
  emit_len(2, "' (see `bob spec`)\n", 19);
  return 1;
}
/* ---- small exact lazy subsets (bob_cli.ml semantics,
   verbatim; anything outside them falls through) ---- */
static struct timespec bob_t0;
static double elapsed_ms(void) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (now.tv_sec - bob_t0.tv_sec) * 1000.0
       + (now.tv_nsec - bob_t0.tv_nsec) / 1000000.0;
}
/* inspect: path is the last arg that is not --json/--full;
   empty path is the needs-a-file error.  convert:
   --from/--to consume a value, --json is skipped, the rest
   are positional; fewer than two is the needs-IN-and-OUT
   error.  Both scans mirror bob_cli.ml exactly. */
static int lazy_inspect(int argc, char **argv) {
  int npath = 0, json = 0, i;
  for (i = 2; i < argc; i++)
    if (!strcmp(argv[i], "--json") || !strcmp(argv[i], "--full"))
      json = 1;
    else npath++;
  if (npath == 1 || json) return -1;
  emit_len(2, "error: inspect needs one file\n", 30);
  return 1;
}
static int lazy_convert(int argc, char **argv) {
  int positional = 0, i;
  for (i = 2; i < argc; i++) {
    if ((!strcmp(argv[i], "--from") || !strcmp(argv[i], "--to"))
        && i + 1 < argc)
      i++;
    else if (strcmp(argv[i], "--json"))
      positional++;
  }
  if (positional >= 2) return -1;
  emit_len(2, "error: convert needs a file to read\n", 36);
  return 1;
}
/* trivial eval: script bytes are only whitespace
   (space/tab/CR/LF), #-comments, and an optional UTF-8 BOM
   at the start -- the empty scene, parts=0.  Forms:
   eval|render [--json|-q|--quiet] [FILE|-], FILE optional
   (stdin).  A non-trivial file falls through untouched; a
   non-trivial stdin is replayed through a memfd so
   caml_main reads the identical bytes. */
static int trivial_scan(const unsigned char *buf, size_t n,
                        int *state, size_t *pos) {
  /* state: 0 normal, 1 comment, 2..4 BOM prefix matched */
  size_t i = *pos;
  for (; i < n; i++) {
    unsigned char c = buf[i];
    if (*state == 1) {
      if (c == '\n') *state = 0;
    } else if (*state == 2 && c == 0xef) {
      *state = 3;
    } else if (*state >= 3) {
      static const unsigned char bom[3] = {0xef, 0xbb, 0xbf};
      if (c != bom[*state - 2]) return 0;
      *state = (*state == 4) ? 0 : *state + 1;
    } else if (c == '#') {
      *state = 1;
    } else if (*state == 2 && c != ' ' && c != '\t'
               && c != '\r' && c != '\n') {
      return 0;
    } else if (c == '#') {
      *state = 1;
    } else if (c != ' ' && c != '\t' && c != '\r' && c != '\n') {
      return 0;
    }
  }
  *pos = i;
  return 1;
}
static int lazy_eval(int argc, char **argv) {
  int json = 0, quiet = 0, i = 2;
  const char *file = NULL;
  int fd;
  unsigned char chunk[8192];
  int state;
  size_t pos;
  if (i < argc && !strcmp(argv[i], "--json")) { json = 1; i++; }
  else if (i < argc && (!strcmp(argv[i], "-q")
                        || !strcmp(argv[i], "--quiet"))) {
    quiet = 1; i++;
  }
  if (i < argc) file = argv[i++];
  if (i != argc) return -1;
  if (file && strcmp(file, "-")) {
    ssize_t r;
    fd = open(file, O_RDONLY);
    if (fd < 0) return -1;  /* OCaml prints the read error */
    state = 2; pos = 0;
    while ((r = read(fd, chunk, sizeof chunk)) > 0) {
      size_t p = 0;
      if (!trivial_scan(chunk, (size_t)r, &state, &p)) {
        close(fd);
        return -1;
      }
    }
    close(fd);
    if (r < 0) return -1;
    /* a truncated BOM prefix is not a trivial script */
    if (state >= 3) return -1;
  } else {
    /* stdin: buffer, scan, replay via memfd if non-trivial */
    unsigned char *buf = NULL;
    size_t len = 0, cap = 0;
    ssize_t r;
    int trivial = 1;
    state = 2; pos = 0;
    while ((r = read(0, chunk, sizeof chunk)) > 0) {
      if (len + (size_t)r > cap) {
        cap = (len + (size_t)r) * 2 + 8192;
        buf = realloc(buf, cap);
        if (!buf) return -1;
      }
      memcpy(buf + len, chunk, (size_t)r);
      if (trivial) {
        size_t p = pos;
        if (!trivial_scan(buf, len + (size_t)r, &state, &p))
          trivial = 0;
        pos = p;
      }
      len += (size_t)r;
    }
    if (r < 0) { free(buf); return -1; }
    if (!trivial || state >= 3) {
      int mfd = memfd_create("bob-stdin", 0);
      if (mfd < 0) { free(buf); return -1; }
      if (len && write(mfd, buf, len) != (ssize_t)len) {
        close(mfd); free(buf); return -1;
      }
      free(buf);
      lseek(mfd, 0, SEEK_SET);
      dup2(mfd, 0);
      close(mfd);
      return -1;
    }
    free(buf);
  }
  if (quiet) return 0;
  if (json) {
    char out[96];
    int n = snprintf(out, sizeof out,
      "{\"ok\":true,\"elapsed_ms\":%d,\"parts\":{}}\n",
      (int)elapsed_ms());
    emit_len(1, out, (size_t)n);
  } else {
    char out[64];
    int n = snprintf(out, sizeof out, "OK [%.2fms] parts=0\n",
                     elapsed_ms());
    emit_len(1, out, (size_t)n);
  }
  return 0;
}
int main(int argc, char **argv) {
  clock_gettime(CLOCK_MONOTONIC, &bob_t0);
  if (argc == 1) {
    emit("bob: 3D modeling and path tracing from a script; `bob spec` gives the language.\n"
         "bob eval [--json|--full] [--strict|--no-strict] [--out f.TYPE]... [--draw f.svg] [--format TYPE] [--render f.png|.gif|.y4m] [--fast] [--wire[=wire|overlay|solid]|--overlay|--xray] [--wire-step N] [--res 140|240|360|480|640|720|1080|1280] [--preview] [--scene] [--merge] [--spp N] [--size WxH] [--frames N] [--fps F] [--set name=value]... [script|-]\n"
         "bob eval [options] [--out-dir DIR] [--ext TYPE|png]... [--variant \"a=1;b=2\"]... a.pipe b.pipe ...   bob render --out f.png|.gif|.y4m [options] script   bob inspect [--json] FILE   bob convert IN OUT... [--from U] [--to U]   bob spec [topic]   bob version   TYPE: glb|stl|obj|3mf|step|usdz|usda|ply|off|amf|dae|x3d|wrl|svg\n"
         "");
    return 0;
  }
  if (!strcmp(argv[1], "version") || !strcmp(argv[1], "--version")
      || !strcmp(argv[1], "-V")) {
    emit("bob 1.3.3\n"
         "https://github.com/Bndrwe/bob\n");
    return 0;
  }
  if (!strcmp(argv[1], "--help") || !strcmp(argv[1], "help")) {
    emit("bob: 3D modeling and path tracing from a script; `bob spec` gives the language.\n"
         "bob eval [--json|--full] [--strict|--no-strict] [--out f.TYPE]... [--draw f.svg] [--format TYPE] [--render f.png|.gif|.y4m] [--fast] [--wire[=wire|overlay|solid]|--overlay|--xray] [--wire-step N] [--res 140|240|360|480|640|720|1080|1280] [--preview] [--scene] [--merge] [--spp N] [--size WxH] [--frames N] [--fps F] [--set name=value]... [script|-]\n"
         "bob eval [options] [--out-dir DIR] [--ext TYPE|png]... [--variant \"a=1;b=2\"]... a.pipe b.pipe ...   bob render --out f.png|.gif|.y4m [options] script   bob inspect [--json] FILE   bob convert IN OUT... [--from U] [--to U]   bob spec [topic]   bob version   TYPE: glb|stl|obj|3mf|step|usdz|usda|ply|off|amf|dae|x3d|wrl|svg\n"
         "");
    return 0;
  }
  if (!strcmp(argv[1], "spec")) return run_spec(argc, argv);
  if (!strcmp(argv[1], "inspect")) {
    int r = lazy_inspect(argc, argv);
    if (r >= 0) return r;
  } else if (!strcmp(argv[1], "convert")) {
    int r = lazy_convert(argc, argv);
    if (r >= 0) return r;
  } else if (!strcmp(argv[1], "vector2d") || !strcmp(argv[1], "gate")) {
    /* fall through to caml_main */
  } else if (!strcmp(argv[1], "eval")
             || !strcmp(argv[1], "render")) {
    int i;
    for (i = 2; i < argc; i++)
      if (!strcmp(argv[i], "--help") || !strcmp(argv[i], "-h")) {
        emit("bob: 3D modeling and path tracing from a script; `bob spec` gives the language.\n"
             "bob eval [--json|--full] [--strict|--no-strict] [--out f.TYPE]... [--draw f.svg] [--format TYPE] [--render f.png|.gif|.y4m] [--fast] [--wire[=wire|overlay|solid]|--overlay|--xray] [--wire-step N] [--res 140|240|360|480|640|720|1080|1280] [--preview] [--scene] [--merge] [--spp N] [--size WxH] [--frames N] [--fps F] [--set name=value]... [script|-]\n"
             "bob eval [options] [--out-dir DIR] [--ext TYPE|png]... [--variant \"a=1;b=2\"]... a.pipe b.pipe ...   bob render --out f.png|.gif|.y4m [options] script   bob inspect [--json] FILE   bob convert IN OUT... [--from U] [--to U]   bob spec [topic]   bob version   TYPE: glb|stl|obj|3mf|step|usdz|usda|ply|off|amf|dae|x3d|wrl|svg\n"
             "");
        return 0;
      }
    int r = lazy_eval(argc, argv);
    if (r >= 0) return r;
  } else {
    /* unknown command: upstream error, rc1 */
    {
      char out[512];
      int n = snprintf(out, sizeof out,
        "error: unknown command '%s' (eval render convert inspect spec version; --help)\n", argv[1]);
      if (n > 0) emit_len(2, out, (size_t)n < sizeof out ? (size_t)n : sizeof out - 1);
    }
    return 1;
  }
  caml_main(argv);
  caml_do_exit(0);
  return 0;
}
EOF
(cd "$stage" && ocamlopt -w -11 -ccopt -static -ccopt -s -ccopt -Wl,--no-export-dynamic -ccopt -O3 -ccopt -ffp-contract=off -ccopt -fno-math-errno -thread -o "$OLDPWD/bob" bob_main.c unix.cmxa threads.cmxa math.ml morph.ml mpfb_face.ml mpfb_macro.ml eval_kernel.ml mesh.ml fall.ml mpfb_data.ml mpfb_aux_data.ml mpfb.ml mpfb_character.ml csg.ml num.ml real.ml rig.ml anim.ml at.ml blend.ml cli.ml conv.ml decimate.ml export.ml fbx.ml files.ml flat.ml gauge.ml inset.ml lang.ml main.ml mend.ml calibrate.ml sculpt.ml implicit.ml ops.ml gaussian.ml packed.ml read.ml render.ml text.ml unwrap.ml uv.ml vector2d.ml constraint_engine.ml wireframe.ml gate.ml spec_text.ml blender_common.ml bob_cli.ml morph_kernel.o bvh_kernel.o denoise_kernel.o trace_kernel.o eval_hot_kernel.o fast_kernel.o gaussian_kernel.o sculpt_kernel.o mv_kernel.o csgfit_kernel.o -cclib -lm -cclib -lpthread)
chmod +x bob
echo "built: bob"
ls -la bob
