/*
 * Copyright (C) 2020-2021 Anil Madhavapeddy
 * Copyright (C) 2020-2021 Sadiq Jaffer
 * Copyright (C) 2022 Christiano Haesbaert
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 */

#include "primitives.h"
#include "statx_config.h"

#include <endian.h>	/* liburing.h needs this for __BYTE_ORDER */
#include <liburing.h>
#include <caml/alloc.h>
#include <caml/bigarray.h>
#include <caml/callback.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>
#include <caml/unixsupport.h>
#include <caml/socketaddr.h>
#include <sys/socket.h>
#include <errno.h>
#include <string.h>
#include <poll.h>
#include <sys/uio.h>
#include <fcntl.h>
#include <unistd.h>
#include <sys/stat.h>
#include <sys/sysmacros.h>
#include <limits.h>
// Check for something related to statx
// this is needed for Alpine.
#ifndef STATX_TYPE
#include <linux/stat.h>
#endif


#undef URING_DEBUG
#ifdef URING_DEBUG
#define dprintf(fmt, ...) fprintf(stderr, fmt, ##__VA_ARGS__)
#else
#define dprintf(fmt, ...) ((void)0)
#endif

// TODO: this belongs in Optint
#ifdef ARCH_SIXTYFOUR
#define Int63_val(v) Long_val(v)
#else
#define Int63_val(v) (Int64_val(v) >> 1)
#endif

#define Ring_val(v) *((struct io_uring**)Data_custom_val(v))

/* SQE lengths are 32-bit and the kernel never transfers more than 2 GiB per
   operation anyway, so clamp rather than letting a larger value wrap. */
static unsigned clamp_rw_len(value v) {
  intnat len = Long_val(v);
  return len > INT_MAX ? (unsigned) INT_MAX : (unsigned) len;
}

#define Sketch_ptr_val(vsp) ((void *) ((char *)Caml_ba_data_val(Field(vsp, 0)) + Long_val(Field(vsp, 1))))
#define Sketch_ptr_len_val(vsp) Long_val(Field(vsp, 2))

// Note that this does not free the ring data. You must not allow this to be
// GC'd until the ring has been released by calling ocaml_uring_exit.
static struct custom_operations ring_ops = {
  "uring.ring",
  custom_finalize_default,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

value ocaml_uring_setup(value entries, value polling_timeout, value v_flags) {
  CAMLparam2(entries, polling_timeout);
  CAMLlocal1(v_uring);
  struct io_uring_params params;

  v_uring = caml_alloc_custom_mem(&ring_ops, sizeof(struct io_uring*), sizeof(struct io_uring));
  Ring_val(v_uring) = NULL;

  // On OOM, this raises. [v_uring] will be freed by the GC.
  struct io_uring* ring = (struct io_uring*)caml_stat_alloc(sizeof(struct io_uring));
  Ring_val(v_uring) = ring;

  memset(&params, 0, sizeof(params));
  params.flags = Int_val(v_flags);
  if (Is_some(polling_timeout)) {
    params.flags |= IORING_SETUP_SQPOLL;
    params.sq_thread_idle = Int_val(Some_val(polling_timeout));
  }
  int status = io_uring_queue_init_params(Long_val(entries), ring, &params);

  if (status == 0) {
    CAMLreturn(v_uring);
  } else {
    caml_stat_free(ring);
    // The GC will free [v_uring].
    unix_error(-status, "io_uring_queue_init", Nothing);
  }
}

// Note that the ring must be idle when calling this.
value ocaml_uring_register_ba(value v_uring, value v_ba) {
  CAMLparam2(v_uring, v_ba);
  struct io_uring *ring = Ring_val(v_uring);
  struct iovec iov[1];
  iov[0].iov_base = Caml_ba_data_val(v_ba);
  iov[0].iov_len = Caml_ba_array_val(v_ba)->dim[0];
  dprintf("uring %p: registering iobuf base %p len %lu\n", ring, iov[0].iov_base, iov[0].iov_len);
  int ret = io_uring_register_buffers(ring, iov, 1);
  if (ret)
    unix_error(-ret, "io_uring_register_buffers", Nothing);
  CAMLreturn(Val_unit);
}

// Note that the ring must be idle when calling this.
value ocaml_uring_unregister_buffers(value v_uring) {
  CAMLparam1(v_uring);
  struct io_uring *ring = Ring_val(v_uring);
  dprintf("uring %p: unregistering buffers\n", ring);
  int ret = io_uring_unregister_buffers(ring);
  if (ret)
    unix_error(-ret, "io_uring_unregister_buffers", Nothing);
  CAMLreturn(Val_unit);
}

// Note that the ring must be idle when calling this.
value ocaml_uring_exit(value v_uring) {
  CAMLparam1(v_uring);
  struct io_uring *ring = Ring_val(v_uring);
  dprintf("uring %p: exit\n", ring);
  if (ring) {
    io_uring_queue_exit(ring);
    caml_stat_free(ring);
    Ring_val(v_uring) = NULL;
    // Can now allow the GC to release v_uring
  }
  CAMLreturn(Val_unit);
}

value /* noalloc */
ocaml_uring_submit_nop(value v_uring, value v_id) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_nop(sqe);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_sq_ready(value v_uring) {
  struct io_uring *ring = Ring_val(v_uring);
  if (ring) {
    return Val_int(io_uring_sq_ready(ring));
  } else {
    return Val_int(0);
  }
}

value /* noalloc */
ocaml_uring_set_timespec(value v_sketch_ptr, value v_timeout)
{
  struct __kernel_timespec *t = Sketch_ptr_val(v_sketch_ptr);
  t->tv_sec = 0;
  t->tv_nsec = Int64_val(v_timeout);
  return Val_unit;
}

#define Val_boottime Val_int(0)

value /* noalloc */
ocaml_uring_submit_timeout(value v_uring, value v_id, value v_sketch_ptr, value v_clock, value v_absolute)
{
  struct __kernel_timespec *t = Sketch_ptr_val(v_sketch_ptr);
  struct io_uring* ring = Ring_val(v_uring);
  struct io_uring_sqe* sqe;
  int flags;

  if (v_clock == Val_boottime)
    flags = IORING_TIMEOUT_BOOTTIME;
  else
    flags = IORING_TIMEOUT_REALTIME;

  if(Bool_val(v_absolute))
    flags |= IORING_TIMEOUT_ABS;

  sqe = io_uring_get_sqe(ring);
  if (!sqe) return Val_false;
  io_uring_prep_timeout(sqe, t, 0, flags);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return Val_true;
}

struct open_how_data {
  struct open_how how;
  char path[];
};

#define Open_how_val(v) (*((struct open_how_data **) Data_custom_val(v)))

static void finalize_open_how(value v) {
  caml_stat_free(Open_how_val(v));
  Open_how_val(v) = NULL;
}

static struct custom_operations open_how_ops = {
  "uring.open_how",
  finalize_open_how,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

// v_path is copied into the returned block.
value
ocaml_uring_make_open_how(value v_flags, value v_mode, value v_resolve, value v_path) {
  CAMLparam1(v_path);
  CAMLlocal1(v);
  if (!caml_string_is_c_safe(v_path))
    caml_invalid_argument("ocaml_uring_make_open_how: path is not C-safe");
  size_t path_len = caml_string_length(v_path) + 1;
  struct open_how_data *data;
  v = caml_alloc_custom_mem(&open_how_ops, sizeof(struct open_how_data *), sizeof(struct open_how_data) + path_len);
  Open_how_val(v) = NULL;
  data = (struct open_how_data *) caml_stat_alloc(sizeof(struct open_how_data) + path_len);
  data->how.flags = Long_val(v_flags);
  data->how.mode = Long_val(v_mode);
  data->how.resolve = Long_val(v_resolve);
  memcpy(data->path, String_val(v_path), path_len);
  Open_how_val(v) = data;
  CAMLreturn(v);
}

static int with_at_fdcwd(value v_fd)
{
  if (Is_none(v_fd))
    return AT_FDCWD;
  else
    return Int_val(Some_val(v_fd));
}

// Caller must ensure v_open_how is not GC'd until the job is finished.
value /* noalloc */
ocaml_uring_submit_openat2(value v_uring, value v_id, value v_fd, value v_open_how) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  struct open_how_data *data = Open_how_val(v_open_how);
  io_uring_prep_openat2(sqe, with_at_fdcwd(v_fd), data->path, &data->how);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_close(value v_uring, value v_fd, value v_id) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  dprintf("submit_close: fd:%d\n", Int_val(v_fd));
  io_uring_prep_close(sqe, Int_val(v_fd));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_poll_add(value v_uring, value v_fd, value v_id, value v_poll_mask) {
  int poll_mask = Int_val(v_poll_mask);
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  dprintf("submit_poll_add: fd:%d mask:%x\n", Int_val(v_fd), poll_mask);
  io_uring_prep_poll_add(sqe, Int_val(v_fd), poll_mask);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_set_iovec(value v_sketch_ptr, value v_csl)
{
  int i;
  value v_aux;
  struct iovec *iovs = Sketch_ptr_val(v_sketch_ptr);

  for (i = 0, v_aux = v_csl;
       v_aux != Val_emptylist;
       v_aux = Field(v_aux, 1), i++) {
    value v_cs = Field(v_aux, 0);
    value v_ba = Field(v_cs, 0);
    value v_off = Field(v_cs, 1);
    value v_len = Field(v_cs, 2);
    iovs[i].iov_base = (char *)Caml_ba_data_val(v_ba) + Long_val(v_off);
    iovs[i].iov_len = Long_val(v_len);
  }
  return Val_unit;
}

// Caller must ensure the buffers pointed to by v_sketch_ptr are not GC'd until the job is finished.
value /* noalloc */
ocaml_uring_submit_readv_native(value v_uring, value v_fd, value v_id, value v_sketch_ptr, value v_fileoff, value v_rw_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  struct iovec *iovs = Sketch_ptr_val(v_sketch_ptr);
  size_t len = Sketch_ptr_len_val(v_sketch_ptr) / sizeof(*iovs);

  if (sqe == NULL)
    return (Val_false);
  dprintf("submit_readv: %zu ents len[0] %lu off %ld\n", len, iovs[0].iov_len, Int63_val(v_fileoff));
  io_uring_prep_readv2(sqe, Int_val(v_fd), iovs, len, Int63_val(v_fileoff), Int_val(v_rw_flags));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_readv_byte(value* values, int argc) {
  return ocaml_uring_submit_readv_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5]);
}

// Caller must ensure the buffers pointed to by v_sketch_ptr are not GC'd until the job is finished.
value /* noalloc */
ocaml_uring_submit_writev_native(value v_uring, value v_fd, value v_id, value v_sketch_ptr, value v_fileoff, value v_rw_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  struct iovec *iovs = Sketch_ptr_val(v_sketch_ptr);
  size_t len = Sketch_ptr_len_val(v_sketch_ptr) / sizeof(*iovs);

  if (sqe == NULL)
    return (Val_false);
  dprintf("submit_writev: %zu ents len[0] %lu off %ld\n", len, iovs[0].iov_len, Int63_val(v_fileoff));
  io_uring_prep_writev2(sqe, Int_val(v_fd), iovs, len, Int63_val(v_fileoff), Int_val(v_rw_flags));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_writev_byte(value* values, int argc) {
  return ocaml_uring_submit_writev_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5]);
}

// Caller must ensure the buffer is not released until this job completes.
value /* noalloc */
ocaml_uring_submit_read_fixed_native(value v_uring, value v_fd, value v_id, value v_ba, value v_off, value v_len, value v_fileoff, value v_rw_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  void *buf = (char *)Caml_ba_data_val(v_ba) + Long_val(v_off);
  if (!sqe) return (Val_false);
  dprintf("submit_read_fixed: buf %p off %d len %d fileoff %ld\n", buf, Int_val(v_off), Int_val(v_len), Int63_val(v_fileoff));
  io_uring_prep_read_fixed(sqe, Int_val(v_fd), buf, clamp_rw_len(v_len), Int63_val(v_fileoff), 0);
  sqe->rw_flags = Int_val(v_rw_flags);  /* no io_uring_prep_read_fixed2 in liburing */
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_read_fixed_byte(value* values, int argc) {
  return ocaml_uring_submit_read_fixed_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5],
			  values[6],
			  values[7]);
}

// Caller must ensure the buffer is not released until this job completes.
value /* noalloc */
ocaml_uring_submit_write_fixed_native(value v_uring, value v_fd, value v_id, value v_ba, value v_off, value v_len, value v_fileoff, value v_rw_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  void *buf = (char *)Caml_ba_data_val(v_ba) + Long_val(v_off);
  if (!sqe)
    return (Val_false);
  dprintf("submit_write_fixed: buf %p off %d len %d fileoff %ld\n", buf, Int_val(v_off), Int_val(v_len), Int63_val(v_fileoff));
  io_uring_prep_write_fixed(sqe, Int_val(v_fd), buf, clamp_rw_len(v_len), Int63_val(v_fileoff), 0);
  sqe->rw_flags = Int_val(v_rw_flags);  /* no io_uring_prep_write_fixed2 in liburing */
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_write_fixed_byte(value* values, int argc) {
  return ocaml_uring_submit_write_fixed_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5],
			  values[6],
			  values[7]);
}

// Vectored read into registered (fixed) buffers at index 0.
// Emits IORING_OP_READV_FIXED. The iovecs must point inside the registered
// buffer. Caller must ensure the buffers pointed to by v_sketch_ptr are not
// GC'd until the job is finished.
value /* noalloc */
ocaml_uring_submit_readv_fixed_native(value v_uring, value v_fd, value v_id, value v_sketch_ptr, value v_fileoff, value v_rw_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  struct iovec *iovs = Sketch_ptr_val(v_sketch_ptr);
  size_t len = Sketch_ptr_len_val(v_sketch_ptr) / sizeof(*iovs);

  if (sqe == NULL)
    return (Val_false);
  dprintf("submit_readv_fixed: %zu ents len[0] %lu off %ld\n", len, iovs[0].iov_len, Int63_val(v_fileoff));
  io_uring_prep_readv_fixed(sqe, Int_val(v_fd), iovs, len, Int63_val(v_fileoff), Int_val(v_rw_flags), 0);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_readv_fixed_byte(value* values, int argc) {
  return ocaml_uring_submit_readv_fixed_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5]);
}

// Vectored write from registered (fixed) buffers at index 0.
// Emits IORING_OP_WRITEV_FIXED. The iovecs must point inside the registered
// buffer. Caller must ensure the buffers pointed to by v_sketch_ptr are not
// GC'd until the job is finished.
value /* noalloc */
ocaml_uring_submit_writev_fixed_native(value v_uring, value v_fd, value v_id, value v_sketch_ptr, value v_fileoff, value v_rw_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  struct iovec *iovs = Sketch_ptr_val(v_sketch_ptr);
  size_t len = Sketch_ptr_len_val(v_sketch_ptr) / sizeof(*iovs);

  if (sqe == NULL)
    return (Val_false);
  dprintf("submit_writev_fixed: %zu ents len[0] %lu off %ld\n", len, iovs[0].iov_len, Int63_val(v_fileoff));
  io_uring_prep_writev_fixed(sqe, Int_val(v_fd), iovs, len, Int63_val(v_fileoff), Int_val(v_rw_flags), 0);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_writev_fixed_byte(value* values, int argc) {
  return ocaml_uring_submit_writev_fixed_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5]);
}

value /* noalloc */
ocaml_uring_submit_read_native(value v_uring, value v_fd, value v_id, value v_cstruct, value v_fileoff, value v_rw_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  value v_ba = Field(v_cstruct, 0);
  value v_off = Field(v_cstruct, 1);
  value v_len = Field(v_cstruct, 2);
  void *buf = (char *)Caml_ba_data_val(v_ba) + Long_val(v_off);
  if (!sqe) return (Val_false);
  dprintf("submit_read: fd %d buff %p len %zd fileoff %ld\n",
	  Int_val(v_fd), buf, Long_val(v_len), Int63_val(v_fileoff));
  io_uring_prep_read(sqe, Int_val(v_fd), buf, clamp_rw_len(v_len), Int63_val(v_fileoff));
  sqe->rw_flags = Int_val(v_rw_flags);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_read_byte(value* values, int argc) {
  return ocaml_uring_submit_read_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5]);
}

value /* noalloc */
ocaml_uring_submit_write_native(value v_uring, value v_fd, value v_id, value v_cstruct, value v_fileoff, value v_rw_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  value v_ba = Field(v_cstruct, 0);
  value v_off = Field(v_cstruct, 1);
  value v_len = Field(v_cstruct, 2);
  void *buf = (char *)Caml_ba_data_val(v_ba) + Long_val(v_off);
  if (!sqe) return (Val_false);
  dprintf("submit_write: fd %d buff %p len %zd fileoff %ld\n",
	  Int_val(v_fd), buf, Long_val(v_len), Int63_val(v_fileoff));
  io_uring_prep_write(sqe, Int_val(v_fd), buf, clamp_rw_len(v_len), Int63_val(v_fileoff));
  sqe->rw_flags = Int_val(v_rw_flags);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_write_byte(value* values, int argc) {
  return ocaml_uring_submit_write_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5]);
}

value /* noalloc */
ocaml_uring_submit_splice(value v_uring, value v_id, value v_fd_in, value v_fd_out, value v_nbytes) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_splice(sqe,
		       Int_val(v_fd_in), (int64_t) -1,
		       Int_val(v_fd_out), (int64_t) -1,
		       clamp_rw_len(v_nbytes), 0);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

#define Statx_val(v) (*((struct statx **) Data_custom_val(v)))

static void finalize_statx(value v) {
  caml_stat_free(Statx_val(v));
  Statx_val(v) = NULL;
}

static struct custom_operations statx_ops = {
  "uring.statx",
  finalize_statx,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

value
ocaml_uring_make_statx(value v_unit) {
  CAMLparam0();
  CAMLlocal1(v);
  struct statx *data;
  v = caml_alloc_custom_mem(&statx_ops, sizeof(struct statx *), sizeof(struct statx));
  Statx_val(v) = NULL;
  data = caml_stat_calloc_noexc(1, sizeof(struct statx));
  if (data == NULL) caml_raise_out_of_memory();
  Statx_val(v) = data;
  CAMLreturn(v);
}

static value get_file_type_variant(struct statx *sb) {
  int filetype = sb->stx_mode & S_IFMT;
  switch (filetype) {
    case S_IFREG:
      return caml_hash_variant("Regular_file");
    case S_IFSOCK:
      return caml_hash_variant("Socket");
    case S_IFLNK:
      return caml_hash_variant("Symbolic_link");
    case S_IFBLK:
      return caml_hash_variant("Block_device");
    case S_IFDIR:
      return caml_hash_variant("Directory");
    case S_IFCHR:
      return caml_hash_variant("Character_special");
    case S_IFIFO:
      return caml_hash_variant("Fifo");
    default:
      return caml_hash_variant("Unknown");
  }
}

value
ocaml_uring_submit_statx_native(value v_uring, value v_id, value v_fd, value v_statx, value v_sketch_ptr, value v_flags, value v_mask) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  char *path = Sketch_ptr_val(v_sketch_ptr);
  io_uring_prep_statx(sqe, with_at_fdcwd(v_fd), path, Int_val(v_flags), Int_val(v_mask), Statx_val(v_statx));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value
ocaml_uring_submit_statx_byte(value* values, int argc) {
  return ocaml_uring_submit_statx_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5],
			  values[6]);
}

// Non-allocating (for native mode) accessors for statx
#define STATX_GETTER(field, return_type, ocaml_value_maker) \
return_type ocaml_uring_statx_##field##_native(value v_statx) { \
  struct statx *s = Statx_val(v_statx); \
  return s->stx_##field; \
} \
value ocaml_uring_statx_ ## field ## _bytes(value v_statx) { \
  return ocaml_value_maker(ocaml_uring_statx_##field##_native(v_statx)); \
}

// Int64
STATX_GETTER(blksize, int64_t, caml_copy_int64)
STATX_GETTER(nlink, int64_t, caml_copy_int64)
STATX_GETTER(uid, int64_t, caml_copy_int64)
STATX_GETTER(gid, int64_t, caml_copy_int64)
STATX_GETTER(ino, int64_t, caml_copy_int64)
STATX_GETTER(size, int64_t, caml_copy_int64)
STATX_GETTER(blocks, int64_t, caml_copy_int64)

int64_t
ocaml_uring_statx_rdev_native(value v_statx) {
  struct statx *s = Statx_val(v_statx);
  return makedev(s->stx_rdev_major,s->stx_rdev_minor);
}

value
ocaml_uring_statx_rdev_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_rdev_native(v_statx));
}

int64_t
ocaml_uring_statx_dev_native(value v_statx) {
  struct statx *s = Statx_val(v_statx);
  return makedev(s->stx_dev_major,s->stx_dev_minor);
}

value
ocaml_uring_statx_dev_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_dev_native(v_statx));
}

int64_t
ocaml_uring_statx_mnt_id_native(value v_statx) {
  #ifdef STATX_MNT_ID // Linux 5.8 and above
  struct statx *s = Statx_val(v_statx);
  return s->stx_mnt_id;
  #else
  return 0;
  #endif
}

value
ocaml_uring_statx_mnt_id_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_mnt_id_native(v_statx));
}

int64_t
ocaml_uring_statx_dio_mem_align_native(value v_statx) {
  #ifdef STATX_DIOALIGN // Linux 6.1 and above
  struct statx *s = Statx_val(v_statx);
  return s->stx_dio_mem_align;
  #else
  return 0;
  #endif
}

value
ocaml_uring_statx_dio_mem_align_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_dio_mem_align_native(v_statx));
}

int64_t
ocaml_uring_statx_dio_offset_align_native(value v_statx) {
  #ifdef STATX_DIOALIGN // Linux 6.1 and above
  struct statx *s = Statx_val(v_statx);
  return s->stx_dio_offset_align;
  #else
  return 0;
  #endif
}

value
ocaml_uring_statx_dio_offset_align_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_dio_offset_align_native(v_statx));
}

int64_t
ocaml_uring_statx_subvol_native(value v_statx) {
  #ifdef HAVE_STX_SUBVOL // Linux 6.10 and above
  struct statx *s = Statx_val(v_statx);
  return s->stx_subvol;
  #else
  return 0;
  #endif
}

value
ocaml_uring_statx_subvol_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_subvol_native(v_statx));
}

int64_t
ocaml_uring_statx_atomic_write_unit_min_native(value v_statx) {
  #ifdef HAVE_STX_ATOMIC_WRITE // Linux 6.11 and above
  struct statx *s = Statx_val(v_statx);
  return s->stx_atomic_write_unit_min;
  #else
  return 0;
  #endif
}

value
ocaml_uring_statx_atomic_write_unit_min_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_atomic_write_unit_min_native(v_statx));
}

int64_t
ocaml_uring_statx_atomic_write_unit_max_native(value v_statx) {
  #ifdef HAVE_STX_ATOMIC_WRITE // Linux 6.11 and above
  struct statx *s = Statx_val(v_statx);
  return s->stx_atomic_write_unit_max;
  #else
  return 0;
  #endif
}

value
ocaml_uring_statx_atomic_write_unit_max_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_atomic_write_unit_max_native(v_statx));
}

int64_t
ocaml_uring_statx_atomic_write_unit_max_opt_native(value v_statx) {
  #ifdef HAVE_STX_ATOMIC_WRITE_OPT // Linux 6.15 and above
  struct statx *s = Statx_val(v_statx);
  return s->stx_atomic_write_unit_max_opt;
  #else
  return 0;
  #endif
}

value
ocaml_uring_statx_atomic_write_unit_max_opt_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_atomic_write_unit_max_opt_native(v_statx));
}

int64_t
ocaml_uring_statx_atomic_write_segments_max_native(value v_statx) {
  #ifdef HAVE_STX_ATOMIC_WRITE // Linux 6.11 and above
  struct statx *s = Statx_val(v_statx);
  return s->stx_atomic_write_segments_max;
  #else
  return 0;
  #endif
}

value
ocaml_uring_statx_atomic_write_segments_max_bytes(value v_statx) {
  return caml_copy_int64(ocaml_uring_statx_atomic_write_segments_max_native(v_statx));
}

#define STATX_TIME_GETTER(field) \
int64_t ocaml_uring_statx_##field##_sec_native(value v_statx) { \
  struct statx *s = Statx_val(v_statx); \
  return s->stx_##field.tv_sec; \
} \
value ocaml_uring_statx_##field##_sec_bytes(value v_statx) { \
  return caml_copy_int64(ocaml_uring_statx_##field##_sec_native(v_statx)); \
} \
value ocaml_uring_statx_##field##_nsec(value v_statx) { \
  struct statx *s = Statx_val(v_statx); \
  return Val_int(s->stx_##field.tv_nsec); \
}

// Seconds and ns
STATX_TIME_GETTER(atime)
STATX_TIME_GETTER(btime)
STATX_TIME_GETTER(ctime)
STATX_TIME_GETTER(mtime)

// Int
STATX_GETTER(mode, intnat, Val_int)
STATX_GETTER(attributes, intnat, Val_int)
STATX_GETTER(attributes_mask, intnat, Val_int)
STATX_GETTER(mask, intnat, Val_int)

intnat
ocaml_uring_statx_perm_native(value v_statx) {
  struct statx *s = Statx_val(v_statx);
  return (s->stx_mode & ~S_IFMT);
}

value
ocaml_uring_statx_perm_bytes(value v_statx) {
  return Val_int(ocaml_uring_statx_perm_native(v_statx));
}

// Allocating
value
ocaml_uring_statx_kind(value v_statx) {
  struct statx *s = Statx_val(v_statx);
  return get_file_type_variant(s);
}

struct sock_addr_data {
  union sock_addr_union sock_addr_addr;
  socklen_param_type sock_addr_len;
};

#define Sock_addr_val(v) (*((struct sock_addr_data **) Data_custom_val(v)))

static void finalize_sock_addr(value v) {
  caml_stat_free(Sock_addr_val(v));
  Sock_addr_val(v) = NULL;
}

static struct custom_operations sockaddr_ops = {
  "uring.sockaddr",
  finalize_sock_addr,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

value
ocaml_uring_make_sockaddr(value v_sockaddr) {
  CAMLparam1(v_sockaddr);
  CAMLlocal1(v);
  struct sock_addr_data *data;
  v = caml_alloc_custom_mem(&sockaddr_ops, sizeof(struct sock_addr_data *), sizeof(struct sock_addr_data));
  Sock_addr_val(v) = NULL;
  data = (struct sock_addr_data *) caml_stat_alloc(sizeof(struct sock_addr_data));
  Sock_addr_val(v) = data;
  // If this raises, the GC will free [v], which will free [data]:
  caml_unix_get_sockaddr(v_sockaddr, &data->sock_addr_addr, &data->sock_addr_len);
  CAMLreturn(v);
}

value
ocaml_uring_extract_sockaddr(value v) {
  CAMLparam1(v);
  CAMLlocal1(v_sockaddr);
  struct sock_addr_data *data = Sock_addr_val(v);
  v_sockaddr = caml_unix_alloc_sockaddr(&data->sock_addr_addr, data->sock_addr_len, -1);
  CAMLreturn(v_sockaddr);
}

struct msghdr_base {
  struct msghdr msg;
  size_t controllen;                    // Bytes allocated for [msg.msg_control]
};

#define Msghdr_val(v) (*((struct msghdr_base **) Data_custom_val(v)))

static void finalize_msghdr(value v) {
  caml_stat_free(Msghdr_val(v));
  Msghdr_val(v) = NULL;
}

static struct custom_operations msghdr_ops = {
  "uring.msghdr_ops",
  finalize_msghdr,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

// There are two possible layouts for a msghdr, depending on whether we have
// space allocated for an address:

struct msghdr_with_cmsg {
  struct msghdr_base base;            // msg.msg_name is NULL in this case
  struct cmsghdr cmsg;
};

struct msghdr_with_addr_and_cmsg {
  struct msghdr_base base;            // msg.msg_name points to msg_name below
  struct sockaddr_storage msg_name;
  struct cmsghdr cmsg;
};

value /* v_n_fds can go away, count ourselves */
ocaml_uring_make_msghdr(value v_n_fds, value v_fds, value v_msg_name) {
  CAMLparam1(v_fds);
  CAMLlocal1(v);
  struct msghdr *msg;
  struct msghdr_base *base;
  int n_fds = Int_val(v_n_fds);
  size_t cmsg_offset;
  if (Bool_val(v_msg_name)) {
    cmsg_offset = offsetof(struct msghdr_with_addr_and_cmsg, cmsg);
  } else {
    cmsg_offset = offsetof(struct msghdr_with_cmsg, cmsg);
  }
  size_t controllen = n_fds > 0 ? CMSG_SPACE(sizeof(int) * n_fds) : 0;
  size_t total_size = cmsg_offset + controllen;
  //dprintf("using %d bytes to hold %d FDs\n", total_size, n_fds);
  // Allocate a pointer on the OCaml heap for the msghdr
  v = caml_alloc_custom_mem(&msghdr_ops, sizeof(struct msghdr *), total_size);
  Msghdr_val(v) = NULL;
  base = caml_stat_calloc_noexc(1, total_size);
  if (base == NULL) caml_raise_out_of_memory();
  base->controllen = controllen;
  Msghdr_val(v) = base;
  msg = &base->msg;
  msg->msg_namelen = 0;
  msg->msg_controllen = controllen;
  if (Bool_val(v_msg_name)) {
    struct msghdr_with_addr_and_cmsg *outer = (struct msghdr_with_addr_and_cmsg *) base;
    msg->msg_name = &outer->msg_name;
    if (n_fds > 0) {
      msg->msg_control = &outer->cmsg;
    }
  } else {
    struct msghdr_with_cmsg *outer = (struct msghdr_with_cmsg *) base;
    msg->msg_name = NULL;
    if (n_fds > 0) {
      msg->msg_control = &outer->cmsg;
    }
  }
  msg->msg_iov = NULL;          /* will be filled in sendmsg or recvmsg */
  msg->msg_iovlen = 0;          /* will be filled in sendmsg or recvmsg */
  // Add the FDs to the message
  if (n_fds > 0 && Is_block(v_fds)) {
    int i;
    struct cmsghdr *cm;
    cm = CMSG_FIRSTHDR(msg);
    cm->cmsg_level = SOL_SOCKET;
    cm->cmsg_type = SCM_RIGHTS;
    cm->cmsg_len = CMSG_LEN(n_fds * sizeof(int));
    for (i = 0; i < n_fds; i++) {
      int fd = -1;
      if (Is_block(v_fds)) {
        fd = Int_val(Field(v_fds, 0));
        v_fds = Field(v_fds, 1);
      }
      ((int *)CMSG_DATA(cm))[i] = fd;
    }
  }
  CAMLreturn(v);
}

value
ocaml_uring_get_msghdr_msg_name(value v_msghdr) {
  CAMLparam1(v_msghdr);
  CAMLlocal1(v_sockaddr);
  struct msghdr *msg = &Msghdr_val(v_msghdr)->msg;

  if (msg->msg_name == NULL)
    caml_invalid_argument("No msg_name buffer in msghdr");

  v_sockaddr = caml_unix_alloc_sockaddr(msg->msg_name, msg->msg_namelen, -1);
  CAMLreturn(v_sockaddr);
}

value
ocaml_uring_set_msghdr_msg_name(value v_msghdr, value v_sockaddr) {
  CAMLparam2(v_msghdr, v_sockaddr);
  struct msghdr *msg = &Msghdr_val(v_msghdr)->msg;

  if (msg->msg_name == NULL)
    caml_invalid_argument("No msg_name buffer in msghdr");

  // From OCaml 5.5, we can cast to (struct sockaddr_storage *) instead.
  caml_unix_get_sockaddr(v_sockaddr, (union sock_addr_union *) msg->msg_name, &msg->msg_namelen);
  CAMLreturn(Val_unit);
}

value
ocaml_uring_get_msghdr_fds(value v_msghdr) {
  CAMLparam1(v_msghdr);
  CAMLlocal2(v_list, v_cons);
  struct msghdr *msg = &Msghdr_val(v_msghdr)->msg;
  struct cmsghdr *cm;
  v_list = Val_int(0);
  for (cm = CMSG_FIRSTHDR(msg); cm; cm = CMSG_NXTHDR(msg, cm)) {
    if (cm->cmsg_level == SOL_SOCKET && cm->cmsg_type == SCM_RIGHTS) {
      int *fds = (int *) CMSG_DATA(cm);
      int n_fds = (cm->cmsg_len - CMSG_LEN(0)) / sizeof(int);
      int i;
      for (i = n_fds - 1; i >= 0; i--) {
	value fd = Val_int(fds[i]);
	v_cons = caml_alloc_tuple(2);
	Store_field(v_cons, 0, fd);
	Store_field(v_cons, 1, v_list);
	v_list = v_cons;
      }
    }
  }
  CAMLreturn(v_list);
}

// v_sockaddr must not be GC'd while the call is in progress
value /* noalloc */
ocaml_uring_submit_bind(value v_uring, value v_id, value v_fd, value v_sockaddr) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe;
  struct sock_addr_data *addr = Sock_addr_val(v_sockaddr);
  sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_bind(sqe, Int_val(v_fd), &(addr->sock_addr_addr.s_gen), addr->sock_addr_len);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_listen(value v_uring, value v_id, value v_fd, value v_backlog) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe;
  sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_listen(sqe, Int_val(v_fd), Int_val(v_backlog));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

// v_sockaddr must not be GC'd while the call is in progress
value /* noalloc */
ocaml_uring_submit_connect(value v_uring, value v_id, value v_fd, value v_sockaddr) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe;
  struct sock_addr_data *addr = Sock_addr_val(v_sockaddr);
  sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_connect(sqe, Int_val(v_fd), &(addr->sock_addr_addr.s_gen), addr->sock_addr_len);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

// v_msghdr must not be GC'd while the call is in progress
value /* noalloc */
ocaml_uring_submit_send_msg(value v_uring, value v_id, value v_fd, value v_msghdr, value v_sketch_ptr) {
  struct io_uring *ring = Ring_val(v_uring);
  struct msghdr *msg = &Msghdr_val(Field(v_msghdr, 0))->msg;
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (sqe == NULL) return (Val_false);
  msg->msg_iov = Sketch_ptr_val(v_sketch_ptr);
  msg->msg_iovlen = Sketch_ptr_len_val(v_sketch_ptr) / sizeof(struct iovec);
  dprintf("submit_sendmsg\n");
  io_uring_prep_sendmsg(sqe, Int_val(v_fd), msg, 0);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

// v_msghdr must not be GC'd while the call is in progress
value /* noalloc */
ocaml_uring_submit_recv_msg(value v_uring, value v_id, value v_fd, value v_msghdr, value v_sketch_ptr) {
  struct io_uring *ring = Ring_val(v_uring);
  struct msghdr_base *base = Msghdr_val(Field(v_msghdr, 0));
  struct msghdr *msg = &base->msg;
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (sqe == NULL) return (Val_false);
  msg->msg_iov = Sketch_ptr_val(v_sketch_ptr);
  msg->msg_iovlen = Sketch_ptr_len_val(v_sketch_ptr) / sizeof(struct iovec);
  // A successful receive overwrites these lengths (and the kernel leaves the
  // control data alone on failure), so reset them in case this is a reuse.
  if (msg->msg_name) {
    msg->msg_namelen = sizeof(union sock_addr_union);
  }
  if (msg->msg_control) {
    msg->msg_controllen = base->controllen;
    memset(msg->msg_control, 0, base->controllen);
  }
  msg->msg_flags = 0;
  dprintf("submit_recvmsg:msghdr %p: registering iobuf base %p len %lu\n", msg, msg->msg_iov[0].iov_base, msg->msg_iov[0].iov_len);
  io_uring_prep_recvmsg(sqe, Int_val(v_fd), msg, MSG_CMSG_CLOEXEC);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

// v_sockaddr must not be GC'd while the call is in progress
value /* noalloc */
ocaml_uring_submit_accept(value v_uring, value v_id, value v_fd, value v_sockaddr) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe;
  struct sock_addr_data *addr = Sock_addr_val(v_sockaddr);
  sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  addr->sock_addr_len = sizeof(union sock_addr_union);
  io_uring_prep_accept(sqe, Int_val(v_fd), &(addr->sock_addr_addr.s_gen), &addr->sock_addr_len, SOCK_CLOEXEC);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

static const int shutdown_command_table[] = {
  SHUT_RD, SHUT_WR, SHUT_RDWR,
};

value /* noalloc */
ocaml_uring_submit_shutdown(value v_uring, value v_id, value v_fd, value v_command) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_shutdown(sqe, Int_val(v_fd),
                         shutdown_command_table[Int_val(v_command)]);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

extern const int caml_unix_socket_domain_table[];
extern const int caml_unix_socket_type_table[];

value /* noalloc */
ocaml_uring_submit_socket_native(value v_uring, value v_id, value v_domain, value v_type, value v_protocol, value v_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  /* SOCK_CLOEXEC / SOCK_NONBLOCK are OR'd into the type argument, matching the
     socket(2) convention; the kernel rejects a non-zero io_uring flags field. */
  io_uring_prep_socket(sqe,
                       caml_unix_socket_domain_table[Int_val(v_domain)],
                       caml_unix_socket_type_table[Int_val(v_type)] | Int_val(v_flags),
                       Int_val(v_protocol), 0);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_socket_byte(value *argv, int argn __attribute__((unused))) {
  return ocaml_uring_submit_socket_native(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

// Returns false if v_string contains a NUL (the copy would be truncated).
value /* noalloc */
ocaml_uring_set_string(value v_sketch_ptr, value v_string)
{
  char *dst = Sketch_ptr_val(v_sketch_ptr);
  mlsize_t len = caml_string_length(v_string);
  char *end = memccpy(dst, String_val(v_string), 0, len + 1);
  return Val_bool(end == dst + len + 1);
}

// Caller must ensure the path pointed to by v_sketch_ptr is not GC'd until the job is finished.
value /* noalloc */
ocaml_uring_submit_unlinkat(value v_uring, value v_id, value v_fd, value v_sketch_ptr, value v_rmdir) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  int flags = Bool_val(v_rmdir) ? AT_REMOVEDIR : 0;
  char *path = Sketch_ptr_val(v_sketch_ptr);
  if (!sqe) return (Val_false);
  io_uring_prep_unlinkat(sqe, with_at_fdcwd(v_fd), path, flags);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_mkdirat(value v_uring, value v_id, value v_fd, value v_sketch_ptr, value v_mode) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  char *path = Sketch_ptr_val(v_sketch_ptr);
  if (!sqe) return (Val_false);
  io_uring_prep_mkdirat(sqe, with_at_fdcwd(v_fd), path, Int_val(v_mode));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_fsync(value v_uring, value v_id, value v_fd, value v_off, value v_len)
{
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  intnat len = Long_val(v_len);
  if (!sqe) return (Val_false);
  io_uring_prep_fsync(sqe, Int_val(v_fd), 0);
  if (len >= 0 && len <= UINT_MAX) {
    sqe->off = Int64_val(v_off);
    sqe->len = len;
  } // else just sync the whole file
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_fdatasync(value v_uring, value v_id, value v_fd, value v_off, value v_len)
{
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  intnat len = Long_val(v_len);
  if (!sqe) return (Val_false);
  io_uring_prep_fsync(sqe, Int_val(v_fd), IORING_FSYNC_DATASYNC);
  if (len >= 0 && len <= UINT_MAX) {
    sqe->off = Int64_val(v_off);
    sqe->len = len;
  } // else just sync the whole file
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_fallocate_native(value v_uring, value v_id, value v_fd, value v_mode, value v_off, value v_len)
{
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_fallocate(sqe, Int_val(v_fd), Int_val(v_mode), Int64_val(v_off), Int64_val(v_len));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_fallocate_byte(value* values, int argc)
{
  return ocaml_uring_submit_fallocate_native(
			  values[0],
			  values[1],
			  values[2],
			  values[3],
			  values[4],
			  values[5]);
}

value /* noalloc */
ocaml_uring_submit_ftruncate(value v_uring, value v_id, value v_fd, value v_len)
{
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_ftruncate(sqe, Int_val(v_fd), Int64_val(v_len));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value /* noalloc */
ocaml_uring_submit_cancel(value v_uring, value v_id, value v_target) {
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_sqe *sqe;
  sqe = io_uring_get_sqe(ring);
  if (!sqe) return (Val_false);
  io_uring_prep_cancel(sqe, (void *)Long_val(v_target), 0);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));
  return (Val_true);
}

value ocaml_uring_submit(value v_uring)
{
  CAMLparam1(v_uring);
  struct io_uring *ring = Ring_val(v_uring);
  caml_enter_blocking_section();
  int num = io_uring_submit(ring);
  caml_leave_blocking_section();
  if (num < 0) {
    caml_unix_error(-num, "io_uring_submit", Nothing);
  }
  CAMLreturn (Val_int(num));
}

#define Val_cqe_none Val_int(0)

static value Val_cqe_some(value id, value res) {
  CAMLparam2(id, res);
  CAMLlocal1(some);
  some = caml_alloc(2, 0);
  Store_field(some, 0, id);
  Store_field(some, 1, res);
  CAMLreturn(some);
}

value ocaml_uring_wait_cqe_timeout(value v_timeout, value v_uring)
{
  CAMLparam2(v_uring, v_timeout);
  double timeout = Double_val(v_timeout);
  struct __kernel_timespec t;
  long id;
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_cqe *cqe;
  int res;
  t.tv_sec = (time_t) timeout;
  t.tv_nsec = (timeout - t.tv_sec) * 1e9;
  dprintf("cqe: waiting, timeout %fs\n", timeout);
  caml_enter_blocking_section();
  res = io_uring_submit_and_wait_timeout(ring, &cqe, 1, &t, NULL);
  caml_leave_blocking_section();
  if (res < 0) {
    if (res == -EAGAIN || res == -EINTR || res == -ETIME) {
      CAMLreturn(Val_cqe_none);
    } else {
      unix_error(-res, "io_uring_wait_cqe_timeout", Nothing);
    }
  } else {
    if (!cqe)
      CAMLreturn(Val_cqe_none);
    id = (long)io_uring_cqe_get_data(cqe);
    int cqe_res = cqe->res;
    io_uring_cqe_seen(ring, cqe);
    CAMLreturn(Val_cqe_some(Val_int(id), Val_int(cqe_res)));
  }
}

value ocaml_uring_wait_cqe(value v_uring)
{
  CAMLparam1(v_uring);
  struct io_uring *ring = Ring_val(v_uring);
  int res;
  dprintf("cqe: waiting\n");
  caml_enter_blocking_section();
  res = io_uring_submit_and_wait(ring, io_uring_cq_ready(ring) ? 0 : 1);
  caml_leave_blocking_section();
  if (res >= 0)
    CAMLreturn(ocaml_uring_peek_cqe(v_uring));
  if (res == -EAGAIN || res == -EINTR)
    CAMLreturn(Val_cqe_none);
  unix_error(-res, "io_uring_wait_cqe", Nothing);
}

value ocaml_uring_peek_cqe(value v_uring)
{
  CAMLparam1(v_uring);
  long id;
  struct io_uring *ring = Ring_val(v_uring);
  struct io_uring_cqe *cqe;
  int res;
  dprintf("cqe: peeking\n");
  res = io_uring_peek_cqe(ring, &cqe);
  if (res < 0) {
    if (res == -EAGAIN || res == -EINTR) {
      CAMLreturn(Val_cqe_none);
    } else {
      unix_error(-res, "io_uring_peek_cqe", Nothing);
    }
  } else {
    id = (long)io_uring_cqe_get_data(cqe);
    int cqe_res = cqe->res;
    io_uring_cqe_seen(ring, cqe);
    CAMLreturn(Val_cqe_some(Val_int(id), Val_int(cqe_res)));
  }
}

// Allocates
value ocaml_uring_error_of_errno(value v_errno) {
  return unix_error_of_code(Int_val(v_errno));
}

#define Probe_val(v) (*((struct io_uring_probe **) Data_custom_val(v)))

static void finalize_probe(value v) {
  struct io_uring_probe *p = Probe_val(v);
  if (p)
    io_uring_free_probe(p);
  Probe_val(v) = NULL;
}

static struct custom_operations probe_ops = {
  "uring.probe_ops",
  finalize_probe,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

// Allocates
value ocaml_uring_get_probe_ring(value v_uring) {
  CAMLparam1(v_uring);
  CAMLlocal1(v_probe);

  v_probe = caml_alloc_custom_mem(&probe_ops, sizeof(struct io_uring_probe *), sizeof(struct io_uring_probe));
  Probe_val(v_probe) = io_uring_get_probe_ring(Ring_val(v_uring));

  CAMLreturn(v_probe);
}

value /* noalloc */
ocaml_uring_opcode_supported(value v_probe, value v_op)
{
  struct io_uring_probe *probe = Probe_val(v_probe);
  if (probe)
    return Val_bool(io_uring_opcode_supported(probe, Int_val(v_op)));
  else
    return Val_false;
}

value
ocaml_uring_register_eventfd(value v_uring, value v_fd) {
  struct io_uring *ring = Ring_val(v_uring);
  int fd = Int_val(v_fd);

  int ret = io_uring_register_eventfd(ring, fd);
  if (ret)
    unix_error(-ret, "io_uring_register_eventfd", Nothing);

  return Val_unit;
}

value /* noalloc */
ocaml_uring_submit_linkat_native(value v_uring, value v_id,
    value v_old_dir, value v_old_path,
    value v_new_dir, value v_new_path,
    value v_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  char *old_path = Sketch_ptr_val(v_old_path);
  char *new_path = Sketch_ptr_val(v_new_path);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);

  if (!sqe)
    return Val_false;

  io_uring_prep_linkat(sqe, with_at_fdcwd(v_old_dir), old_path, with_at_fdcwd(v_new_dir), new_path, Int_val(v_flags));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));

  return Val_true;
}

value
ocaml_uring_submit_linkat_byte(value* values, int argc) {
  return ocaml_uring_submit_linkat_native(
    values[0],
    values[1],
    values[2],
    values[3],
    values[4],
    values[5],
    values[6]
  );
}

value /* noalloc */
ocaml_uring_submit_renameat_native(value v_uring, value v_id,
    value v_old_dir, value v_old_path,
    value v_new_dir, value v_new_path,
    value v_flags) {
  struct io_uring *ring = Ring_val(v_uring);
  char *old_path = Sketch_ptr_val(v_old_path);
  char *new_path = Sketch_ptr_val(v_new_path);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);

  if (!sqe)
    return Val_false;

  io_uring_prep_renameat(sqe, with_at_fdcwd(v_old_dir), old_path, with_at_fdcwd(v_new_dir), new_path, Int_val(v_flags));
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));

  return Val_true;
}

value
ocaml_uring_submit_renameat_byte(value* values, int argc) {
  return ocaml_uring_submit_renameat_native(
    values[0],
    values[1],
    values[2],
    values[3],
    values[4],
    values[5],
    values[6]
  );
}

// Creates a symlink at v_link_path (relative to v_new_dir) whose contents are
// v_target. v_target is not resolved relative to any directory.
value /* noalloc */
ocaml_uring_submit_symlinkat(value v_uring, value v_id,
    value v_target, value v_new_dir, value v_link_path) {
  struct io_uring *ring = Ring_val(v_uring);
  char *target = Sketch_ptr_val(v_target);
  char *link_path = Sketch_ptr_val(v_link_path);
  struct io_uring_sqe *sqe = io_uring_get_sqe(ring);

  if (!sqe)
    return Val_false;

  io_uring_prep_symlinkat(sqe, target, with_at_fdcwd(v_new_dir), link_path);
  io_uring_sqe_set_data(sqe, (void *)Long_val(v_id));

  return Val_true;
}
