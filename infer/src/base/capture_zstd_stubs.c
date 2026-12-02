/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* zstd frames of the protobuf rows of the capture database (see CaptureFormat). Every frame records
   its content size and a checksum of its content, and names the dictionary it was compressed with
   (0: none). A dictionary is digested once per process; the (de)compression contexts are per
   thread. Written against libzstd directly because the OCaml bindings do not expose the frame
   parameters (checksum) together with digested dictionaries. */

#include <pthread.h>
#include <stdlib.h>
#include <zstd.h>

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#define LEVEL 3
#define DICTIONARIES 256
/* the largest content size a frame may announce, so that a corrupt one cannot make us allocate
   without bound */
#define MAX_CONTENT (1ULL << 30)

static pthread_mutex_t digest_lock = PTHREAD_MUTEX_INITIALIZER;
static ZSTD_CDict* cdicts[DICTIONARIES];
static ZSTD_DDict* ddicts[DICTIONARIES];
static __thread ZSTD_CCtx* cctx;
static __thread ZSTD_DCtx* dctx;

static void digest(int id, value dict) {
  if (id <= 0) return;
  if (id >= DICTIONARIES) caml_failwith("capture zstd: dictionary id out of range");
  pthread_mutex_lock(&digest_lock);
  if (!cdicts[id])
    cdicts[id] = ZSTD_createCDict(String_val(dict), caml_string_length(dict), LEVEL);
  if (!ddicts[id])
    ddicts[id] = ZSTD_createDDict(String_val(dict), caml_string_length(dict));
  pthread_mutex_unlock(&digest_lock);
  if (!cdicts[id] || !ddicts[id]) caml_failwith("capture zstd: cannot load a dictionary");
}

static void check(size_t code) {
  if (ZSTD_isError(code)) caml_failwith(ZSTD_getErrorName(code));
}

/* capture_zstd_compress id dict src: one frame of src, with dictionary [id] whose content is [dict] */
value capture_zstd_compress(value vid, value vdict, value vsrc) {
  CAMLparam3(vid, vdict, vsrc);
  CAMLlocal1(out);
  int id = Int_val(vid);
  digest(id, vdict);
  if (!cctx && !(cctx = ZSTD_createCCtx())) caml_failwith("capture zstd: out of memory");
  check(ZSTD_CCtx_reset(cctx, ZSTD_reset_session_and_parameters));
  check(ZSTD_CCtx_setParameter(cctx, ZSTD_c_compressionLevel, LEVEL));
  check(ZSTD_CCtx_setParameter(cctx, ZSTD_c_checksumFlag, 1));
  check(ZSTD_CCtx_setParameter(cctx, ZSTD_c_contentSizeFlag, 1));
  if (id > 0) check(ZSTD_CCtx_refCDict(cctx, cdicts[id]));
  size_t n = caml_string_length(vsrc);
  size_t bound = ZSTD_compressBound(n);
  /* into a C buffer: an OCaml one could move while the result is allocated */
  char* buf = malloc(bound);
  if (!buf) caml_failwith("capture zstd: out of memory");
  size_t got = ZSTD_compress2(cctx, buf, bound, String_val(vsrc), n);
  if (ZSTD_isError(got)) {
    free(buf);
    caml_failwith(ZSTD_getErrorName(got));
  }
  out = caml_alloc_initialized_string(got, buf);
  free(buf);
  CAMLreturn(out);
}

/* capture_zstd_frame_dictionary src pos: the dictionary id the frame at src[pos..] names, -1 if
   there is no frame header there */
value capture_zstd_frame_dictionary(value vsrc, value vpos) {
  size_t pos = Long_val(vpos), n = caml_string_length(vsrc);
  if (pos > n || ZSTD_getFrameContentSize(String_val(vsrc) + pos, n - pos) == ZSTD_CONTENTSIZE_ERROR)
    return Val_long(-1);
  return Val_long(ZSTD_getDictID_fromFrame(String_val(vsrc) + pos, n - pos));
}

/* capture_zstd_decompress id dict src pos: the content of the frame src[pos..], which must be
   exactly one frame, compressed with dictionary [id], whose content matches its size and checksum */
value capture_zstd_decompress(value vid, value vdict, value vsrc, value vpos) {
  CAMLparam4(vid, vdict, vsrc, vpos);
  CAMLlocal1(out);
  int id = Int_val(vid);
  size_t pos = Long_val(vpos), n = caml_string_length(vsrc) - pos;
  const char* src = String_val(vsrc) + pos;
  unsigned long long size = ZSTD_getFrameContentSize(src, n);
  if (size == ZSTD_CONTENTSIZE_ERROR || size == ZSTD_CONTENTSIZE_UNKNOWN || size > MAX_CONTENT)
    caml_failwith("not a zstd frame with a bounded content size");
  size_t frame = ZSTD_findFrameCompressedSize(src, n);
  if (ZSTD_isError(frame) || frame != n) caml_failwith("not exactly one zstd frame");
  digest(id, vdict);
  if (!dctx && !(dctx = ZSTD_createDCtx())) caml_failwith("capture zstd: out of memory");
  out = caml_alloc_string(size);
  src = String_val(vsrc) + pos; /* the allocation may have moved vsrc */
  size_t got = id > 0 ? ZSTD_decompress_usingDDict(dctx, (char*)Bytes_val(out), size, src, n,
                                                   ddicts[id])
                      : ZSTD_decompressDCtx(dctx, (char*)Bytes_val(out), size, src, n);
  if (ZSTD_isError(got)) caml_failwith(ZSTD_getErrorName(got));
  if (got != size) caml_failwith("the zstd frame does not match its content size");
  CAMLreturn(out);
}
