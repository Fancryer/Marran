/* The small C runtime of the Mårran FFI: dynamic loading and libffi calls.
 *
 * Mårran values are marshalled into marran_arg rows by Haskell and converted
 * here to the C ABI described in design/ffi-interop.md §13:
 *   - C scalars use their corresponding C type,
 *   - Boolean is uint8_t,
 *   - String and Bytes cross as a by-value struct { const uint8_t *ptr; size_t len; }
 *     with a boundary copy in each direction,
 *   - a foreign handle crosses as uint64_t.
 */

#include <stdint.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#else
#include <dlfcn.h>
#endif

#include "ffi.h"

enum {
  MARRAN_KIND_I8 = 1,
  MARRAN_KIND_I16 = 2,
  MARRAN_KIND_I32 = 3,
  MARRAN_KIND_I64 = 4,
  MARRAN_KIND_U8 = 5,
  MARRAN_KIND_U16 = 6,
  MARRAN_KIND_U32 = 7,
  MARRAN_KIND_U64 = 8,
  MARRAN_KIND_SIZE = 9,
  MARRAN_KIND_FLOAT = 10,
  MARRAN_KIND_DOUBLE = 11,
  MARRAN_KIND_BOOL = 12,
  MARRAN_KIND_SLICE = 13,
  MARRAN_KIND_HANDLE = 14,
  MARRAN_KIND_CALLBACK = 15
};

typedef struct {
  const uint8_t *ptr;
  size_t len;
} marran_slice;

typedef struct {
  int32_t kind;
  int32_t pad;
  int64_t i;
  uint64_t u;
  double d;
  uint8_t *ptr;
  size_t len;
  int owns_ptr;
  void *fn;
  void *ctx;
} marran_arg;

typedef union {
  int8_t i8;
  int16_t i16;
  int32_t i32;
  int64_t i64;
  uint8_t u8;
  uint16_t u16;
  uint32_t u32;
  uint64_t u64;
  float f;
  double d;
  void *p;
  marran_slice s;
} marran_slot;

typedef struct {
  void *hs_fn;
  void *hs_ctx;
  int nargs;
  int ret_kind;
  ffi_cif cif;
  ffi_type **atypes;
  ffi_closure *closure;
  void *code;
} marran_closure;

typedef int (*marran_hs_callback)(void *ctx, void *ret, void **args,
                                  char *err, size_t errlen);

static ffi_type *marran_slice_elements[] = {
  &ffi_type_pointer,
  &ffi_type_uint64,
  NULL
};
static ffi_type marran_slice_type = {
  0, 0, FFI_TYPE_STRUCT, marran_slice_elements
};

static void set_error(char *err, size_t errlen, const char *msg) {
  if (err != NULL && errlen > 0) {
    snprintf(err, errlen, "%s", msg);
  }
}

static ffi_type *type_for_kind(int kind) {
  switch (kind) {
    case MARRAN_KIND_I8: return &ffi_type_sint8;
    case MARRAN_KIND_I16: return &ffi_type_sint16;
    case MARRAN_KIND_I32: return &ffi_type_sint32;
    case MARRAN_KIND_I64: return &ffi_type_sint64;
    case MARRAN_KIND_U8: return &ffi_type_uint8;
    case MARRAN_KIND_U16: return &ffi_type_uint16;
    case MARRAN_KIND_U32: return &ffi_type_uint32;
    case MARRAN_KIND_U64: return &ffi_type_uint64;
    case MARRAN_KIND_SIZE: return &ffi_type_uint64;
    case MARRAN_KIND_FLOAT: return &ffi_type_float;
    case MARRAN_KIND_DOUBLE: return &ffi_type_double;
    case MARRAN_KIND_BOOL: return &ffi_type_uint8;
    case MARRAN_KIND_SLICE: return &marran_slice_type;
    case MARRAN_KIND_HANDLE: return &ffi_type_uint64;
    case MARRAN_KIND_CALLBACK: return &ffi_type_pointer;
    default: return NULL;
  }
}

marran_arg *marran_args_new(int n) {
  if (n < 0) return NULL;
  size_t count = (size_t)n;
  marran_arg *args = (marran_arg *)calloc(count == 0 ? 1 : count, sizeof(marran_arg));
  return args;
}

void marran_args_free(marran_arg *args, int n) {
  if (args == NULL) return;
  for (int i = 0; i < n; i++) {
    if (args[i].owns_ptr) free(args[i].ptr);
  }
  free(args);
}

void marran_arg_set_kind(marran_arg *args, int index, int kind) {
  args[index].kind = kind;
}

void marran_arg_set_i(marran_arg *args, int index, int64_t value) {
  args[index].i = value;
}

void marran_arg_set_u(marran_arg *args, int index, uint64_t value) {
  args[index].u = value;
}

void marran_arg_set_d(marran_arg *args, int index, double value) {
  args[index].d = value;
}

int marran_arg_set_slice(marran_arg *args, int index, const uint8_t *ptr, size_t len) {
  marran_arg *a = &args[index];
  size_t alloc_len = len > 0 ? len : 1;
  uint8_t *copy = (uint8_t *)malloc(alloc_len);
  if (copy == NULL) return 0;
  if (len > 0) memcpy(copy, ptr, len);
  else copy[0] = 0;
  a->ptr = copy;
  a->len = len;
  a->owns_ptr = 1;
  return 1;
}

void marran_arg_set_callback(marran_arg *args, int index, void *fn, void *ctx) {
  args[index].fn = fn;
  args[index].ctx = ctx;
}

#ifdef _WIN32
static void marran_loader_error(char *buf, size_t len) {
  DWORD code = GetLastError();
  if (buf == NULL || len == 0) return;
  DWORD written = FormatMessageA(
      FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS,
      NULL, code, 0, buf, (DWORD)len, NULL);
  if (written == 0) {
    snprintf(buf, len, "windows loader error %lu", (unsigned long)code);
  } else {
    while (written > 0 && (buf[written - 1] == '\r' || buf[written - 1] == '\n' ||
                           buf[written - 1] == ' ')) {
      buf[--written] = '\0';
    }
  }
}
#endif

int marran_ffi_load(const char *path, void **handle_out, char *err, size_t errlen) {
#ifdef _WIN32
  HMODULE handle = LoadLibraryA(path);
  if (handle == NULL) {
    char reason[256];
    marran_loader_error(reason, sizeof(reason));
    if (err != NULL && errlen > 0) {
      snprintf(err, errlen, "cannot load foreign library `%s`: %s",
               path, reason[0] != '\0' ? reason : "unknown loader error");
    }
    return 1;
  }
  *handle_out = (void *)handle;
#else
  dlerror();
  void *handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
  if (handle == NULL) {
    const char *e = dlerror();
    if (err != NULL && errlen > 0) {
      snprintf(err, errlen, "cannot load foreign library `%s`: %s",
               path, e != NULL ? e : "unknown loader error");
    }
    return 1;
  }
  *handle_out = handle;
#endif
  return 0;
}

int marran_ffi_symbol(void *handle, const char *symbol, void **fn_out,
                      char *err, size_t errlen) {
#ifdef _WIN32
  FARPROC sym = GetProcAddress((HMODULE)handle, symbol);
  if (sym == NULL) {
    char reason[256];
    marran_loader_error(reason, sizeof(reason));
    if (err != NULL && errlen > 0) {
      snprintf(err, errlen, "cannot find foreign symbol `%s`: %s",
               symbol, reason[0] != '\0' ? reason : "not found");
    }
    return 1;
  }
  union {
    FARPROC proc;
    void *ptr;
  } converted;
  converted.proc = sym;
  *fn_out = converted.ptr;
#else
  dlerror();
  void *fn = dlsym(handle, symbol);
  const char *e = dlerror();
  if (e != NULL || fn == NULL) {
    if (err != NULL && errlen > 0) {
      snprintf(err, errlen, "cannot find foreign symbol `%s`: %s",
               symbol, e != NULL ? e : "not found");
    }
    return 1;
  }
  *fn_out = fn;
#endif
  return 0;
}

static void marran_closure_invoke(ffi_cif *cif, void *ret, void **args,
                                  void *user_data) {
  marran_closure *self = (marran_closure *)user_data;
  size_t sz = self->cif.rtype != NULL ? self->cif.rtype->size : 0;
  if (sz == 0) sz = 16;
  memset(ret, 0, sz);
  char err[512];
  err[0] = '\0';
  marran_hs_callback fn = (marran_hs_callback)self->hs_fn;
  int rc = fn(self->hs_ctx, ret, args, err, sizeof(err));
  (void)cif;
  (void)rc;
}

int marran_ffi_callback_new(int nargs, const int *arg_kinds, int ret_kind,
                            void *hs_fn, void *hs_ctx,
                            void **code_out, void **handle_out,
                            char *err, size_t errlen) {
  if (nargs < 0) {
    set_error(err, errlen, "invalid callback argument count");
    return 1;
  }
  ffi_type *rtype = type_for_kind(ret_kind);
  if (rtype == NULL) {
    set_error(err, errlen, "unknown callback result type");
    return 1;
  }
  marran_closure *self = (marran_closure *)calloc(1, sizeof(marran_closure));
  if (self == NULL) {
    set_error(err, errlen, "out of memory while preparing a callback");
    return 1;
  }
  size_t count = (size_t)nargs;
  if (count > 0) {
    self->atypes = (ffi_type **)malloc(count * sizeof(ffi_type *));
    if (self->atypes == NULL) {
      free(self);
      set_error(err, errlen, "out of memory while preparing a callback");
      return 1;
    }
    for (size_t i = 0; i < count; i++) {
      ffi_type *t = type_for_kind(arg_kinds[i]);
      if (t == NULL) {
        free(self->atypes);
        free(self);
        set_error(err, errlen, "unknown callback argument type");
        return 1;
      }
      self->atypes[i] = t;
    }
  }
  ffi_status status = ffi_prep_cif(&self->cif, FFI_DEFAULT_ABI,
                                   (unsigned int)nargs, rtype, self->atypes);
  if (status != FFI_OK) {
    free(self->atypes);
    free(self);
    set_error(err, errlen, "libffi could not prepare the callback");
    return 1;
  }
  void *code = NULL;
  ffi_closure *cl = (ffi_closure *)ffi_closure_alloc(sizeof(ffi_closure), &code);
  if (cl == NULL) {
    free(self->atypes);
    free(self);
    set_error(err, errlen, "libffi could not allocate a callback closure");
    return 1;
  }
  self->hs_fn = hs_fn;
  self->hs_ctx = hs_ctx;
  self->nargs = nargs;
  self->ret_kind = ret_kind;
  self->closure = cl;
  self->code = code;
  status = ffi_prep_closure_loc(cl, &self->cif, marran_closure_invoke, self, code);
  if (status != FFI_OK) {
    ffi_closure_free(cl);
    free(self->atypes);
    free(self);
    set_error(err, errlen, "libffi could not prepare the callback closure");
    return 1;
  }
  *code_out = code;
  *handle_out = self;
  return 0;
}

void marran_ffi_callback_free(void *handle) {
  marran_closure *self = (marran_closure *)handle;
  if (self == NULL) return;
  if (self->closure != NULL) ffi_closure_free(self->closure);
  free(self->atypes);
  free(self);
}

int64_t marran_cb_arg_i(void **args, int index, int kind) {
  switch (kind) {
    case MARRAN_KIND_I8: return (int64_t)*(int8_t *)args[index];
    case MARRAN_KIND_I16: return (int64_t)*(int16_t *)args[index];
    case MARRAN_KIND_I32: return (int64_t)*(int32_t *)args[index];
    case MARRAN_KIND_I64: return *(int64_t *)args[index];
    default: return 0;
  }
}

uint64_t marran_cb_arg_u(void **args, int index, int kind) {
  switch (kind) {
    case MARRAN_KIND_U8: return (uint64_t)*(uint8_t *)args[index];
    case MARRAN_KIND_U16: return (uint64_t)*(uint16_t *)args[index];
    case MARRAN_KIND_U32: return (uint64_t)*(uint32_t *)args[index];
    case MARRAN_KIND_U64: return *(uint64_t *)args[index];
    case MARRAN_KIND_SIZE: return (uint64_t)*(size_t *)args[index];
    case MARRAN_KIND_BOOL: return (uint64_t)*(uint8_t *)args[index];
    case MARRAN_KIND_HANDLE: return *(uint64_t *)args[index];
    default: return 0;
  }
}

double marran_cb_arg_d(void **args, int index, int kind) {
  switch (kind) {
    case MARRAN_KIND_FLOAT: return (double)*(float *)args[index];
    case MARRAN_KIND_DOUBLE: return *(double *)args[index];
    default: return 0.0;
  }
}

void marran_cb_arg_slice(void **args, int index, const uint8_t **ptr, size_t *len) {
  marran_slice *s = (marran_slice *)args[index];
  *ptr = s->ptr;
  *len = s->len;
}

void marran_cb_write_i(void *ret, int kind, int64_t v) {
  switch (kind) {
    case MARRAN_KIND_I8: *(int8_t *)ret = (int8_t)v; break;
    case MARRAN_KIND_I16: *(int16_t *)ret = (int16_t)v; break;
    case MARRAN_KIND_I32: *(int32_t *)ret = (int32_t)v; break;
    case MARRAN_KIND_I64: *(int64_t *)ret = v; break;
    default: break;
  }
}

void marran_cb_write_u(void *ret, int kind, uint64_t v) {
  switch (kind) {
    case MARRAN_KIND_U8: *(uint8_t *)ret = (uint8_t)v; break;
    case MARRAN_KIND_U16: *(uint16_t *)ret = (uint16_t)v; break;
    case MARRAN_KIND_U32: *(uint32_t *)ret = (uint32_t)v; break;
    case MARRAN_KIND_U64: *(uint64_t *)ret = v; break;
    case MARRAN_KIND_SIZE: *(size_t *)ret = (size_t)v; break;
    case MARRAN_KIND_BOOL: *(uint8_t *)ret = v ? 1 : 0; break;
    case MARRAN_KIND_HANDLE: *(uint64_t *)ret = v; break;
    default: break;
  }
}

void marran_cb_write_d(void *ret, int kind, double v) {
  switch (kind) {
    case MARRAN_KIND_FLOAT: *(float *)ret = (float)v; break;
    case MARRAN_KIND_DOUBLE: *(double *)ret = v; break;
    default: break;
  }
}

void marran_cb_write_slice(void *ret, const uint8_t *ptr, size_t len) {
  marran_slice *s = (marran_slice *)ret;
  s->ptr = ptr;
  s->len = len;
}

int marran_ffi_call(void *fn, int nargs, const marran_arg *args, int ret_kind,
                    int64_t *ret_i, uint64_t *ret_u, double *ret_d,
                    uint8_t **ret_ptr, size_t *ret_len,
                    char *err, size_t errlen) {
  if (nargs < 0) {
    set_error(err, errlen, "invalid foreign argument count");
    return 1;
  }
  ffi_type *rtype = type_for_kind(ret_kind);
  if (rtype == NULL) {
    set_error(err, errlen, "unknown foreign result type");
    return 1;
  }
  size_t count = (size_t)nargs;
  ffi_type **atypes = NULL;
  void **avalues = NULL;
  marran_slot *slots = NULL;
  if (count > 0) {
    atypes = (ffi_type **)malloc(count * sizeof(ffi_type *));
    avalues = (void **)malloc(count * sizeof(void *));
    slots = (marran_slot *)calloc(count, sizeof(marran_slot));
    if (atypes == NULL || avalues == NULL || slots == NULL) {
      free(atypes); free(avalues); free(slots);
      set_error(err, errlen, "out of memory while preparing a foreign call");
      return 1;
    }
  }
  for (size_t i = 0; i < count; i++) {
    const marran_arg *a = &args[i];
    ffi_type *t = type_for_kind(a->kind);
    if (t == NULL) {
      free(atypes); free(avalues); free(slots);
      if (err != NULL && errlen > 0) {
        snprintf(err, errlen, "unknown foreign argument type at argument %zu", i);
      }
      return 1;
    }
    atypes[i] = t;
    avalues[i] = &slots[i];
    switch (a->kind) {
      case MARRAN_KIND_I8: slots[i].i8 = (int8_t)a->i; break;
      case MARRAN_KIND_I16: slots[i].i16 = (int16_t)a->i; break;
      case MARRAN_KIND_I32: slots[i].i32 = (int32_t)a->i; break;
      case MARRAN_KIND_I64: slots[i].i64 = a->i; break;
      case MARRAN_KIND_U8: slots[i].u8 = (uint8_t)a->u; break;
      case MARRAN_KIND_U16: slots[i].u16 = (uint16_t)a->u; break;
      case MARRAN_KIND_U32: slots[i].u32 = (uint32_t)a->u; break;
      case MARRAN_KIND_U64: slots[i].u64 = a->u; break;
      case MARRAN_KIND_SIZE: slots[i].u64 = (uint64_t)a->u; break;
      case MARRAN_KIND_FLOAT: slots[i].f = (float)a->d; break;
      case MARRAN_KIND_DOUBLE: slots[i].d = a->d; break;
      case MARRAN_KIND_BOOL: slots[i].u8 = a->u ? 1 : 0; break;
      case MARRAN_KIND_SLICE:
        slots[i].s.ptr = a->ptr;
        slots[i].s.len = a->len;
        break;
      case MARRAN_KIND_HANDLE: slots[i].u64 = a->u; break;
      case MARRAN_KIND_CALLBACK: slots[i].p = a->fn; break;
      default: break;
    }
  }

  ffi_cif cif;
  ffi_status status = ffi_prep_cif(&cif, FFI_DEFAULT_ABI, (unsigned int)nargs, rtype, atypes);
  if (status != FFI_OK) {
    free(atypes); free(avalues); free(slots);
    set_error(err, errlen, "libffi could not prepare the foreign call");
    return 1;
  }

  marran_slot out;
  memset(&out, 0, sizeof(out));
  ffi_call(&cif, FFI_FN(fn), &out, avalues);

  int rc = 0;
  switch (ret_kind) {
    case MARRAN_KIND_I8: if (ret_i) *ret_i = out.i8; break;
    case MARRAN_KIND_I16: if (ret_i) *ret_i = out.i16; break;
    case MARRAN_KIND_I32: if (ret_i) *ret_i = out.i32; break;
    case MARRAN_KIND_I64: if (ret_i) *ret_i = out.i64; break;
    case MARRAN_KIND_U8: if (ret_u) *ret_u = out.u8; break;
    case MARRAN_KIND_U16: if (ret_u) *ret_u = out.u16; break;
    case MARRAN_KIND_U32: if (ret_u) *ret_u = out.u32; break;
    case MARRAN_KIND_U64: if (ret_u) *ret_u = out.u64; break;
    case MARRAN_KIND_SIZE: if (ret_u) *ret_u = out.u64; break;
    case MARRAN_KIND_FLOAT: if (ret_d) *ret_d = (double)out.f; break;
    case MARRAN_KIND_DOUBLE: if (ret_d) *ret_d = out.d; break;
    case MARRAN_KIND_BOOL: if (ret_u) *ret_u = out.u8 ? 1 : 0; break;
    case MARRAN_KIND_HANDLE: if (ret_u) *ret_u = out.u64; break;
    case MARRAN_KIND_SLICE: {
      size_t len = out.s.len;
      if (len > 0 && out.s.ptr == NULL) {
        set_error(err, errlen, "the foreign call returned a null buffer with a non-zero length");
        rc = 1;
        break;
      }
      uint8_t *copy = NULL;
      if (len > 0) {
        copy = (uint8_t *)malloc(len);
        if (copy == NULL) {
          set_error(err, errlen, "out of memory while copying a foreign result buffer");
          rc = 1;
          break;
        }
        memcpy(copy, out.s.ptr, len);
      }
      if (ret_ptr) *ret_ptr = copy;
      if (ret_len) *ret_len = len;
      break;
    }
    case MARRAN_KIND_CALLBACK:
      set_error(err, errlen, "a C callback result is not supported yet");
      rc = 1;
      break;
    default:
      set_error(err, errlen, "unknown foreign result type");
      rc = 1;
      break;
  }

  free(atypes); free(avalues); free(slots);
  return rc;
}

void marran_ffi_free(void *ptr) {
  free(ptr);
}
