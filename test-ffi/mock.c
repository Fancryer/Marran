/* The mock shared library used only by the FFI integration suite.  Every
 * operation takes at least one argument because a Mårran foreign operation
 * has one tuple argument; the dummy value is ignored where convenient. */
#include <stdint.h>
#include <stddef.h>
#include <stdio.h>
#include <string.h>

typedef struct {
  const uint8_t *ptr;
  size_t len;
} marran_slice;

int8_t echo_i8(int8_t x) { return x; }
int16_t echo_i16(int16_t x) { return x; }
int32_t echo_i32(int32_t x) { return x; }
int32_t echo_i32_b(int32_t x) { return x; }
int64_t echo_i64(int64_t x) { return x; }
uint8_t echo_u8(uint8_t x) { return x; }
uint16_t echo_u16(uint16_t x) { return x; }
uint32_t echo_u32(uint32_t x) { return x; }
uint64_t echo_u64(uint64_t x) { return x; }
size_t echo_size(size_t x) { return x; }
float echo_float(float x) { return x; }
double echo_double(double x) { return x; }
int32_t add_i32(int32_t a, int32_t b) { return a + b; }
int32_t sum_i32_3(int32_t a, int32_t b, int32_t c) { return a + b + c; }
uint8_t not_bool(uint8_t x) { return x ? 0 : 1; }

marran_slice id_slice(marran_slice s) { return s; }
marran_slice id_bytes_slice(marran_slice s) { return s; }
size_t slice_len(marran_slice s) { return s.len; }
size_t bytes_slice_len(marran_slice s) { return s.len; }
int32_t slice_first(marran_slice s) {
  return s.len > 0 ? (int32_t)s.ptr[0] : -1;
}
static const uint8_t static_text[] = {'a', 0, 'b', 0xc3, 0xa9};
marran_slice static_text_value(int32_t d) {
  (void)d;
  marran_slice s = { static_text, sizeof static_text };
  return s;
}
static const uint8_t bad_text[] = {0xff, 0xfe};
marran_slice bad_text_value(int32_t d) {
  (void)d;
  marran_slice s = { bad_text, sizeof bad_text };
  return s;
}
marran_slice null_text_value(int32_t d) {
  (void)d;
  marran_slice s = { NULL, 3 };
  return s;
}

uint8_t call_bool(uint8_t (*cb)(uint8_t), uint8_t x) { return cb(x); }
int32_t call_i32(int32_t (*cb)(int32_t), int32_t x) { return cb(x); }
double call_double(double (*cb)(double), double x) { return cb(x) + 1.0; }
marran_slice call_slice(marran_slice (*cb)(marran_slice), marran_slice s) {
  return cb(s);
}
marran_slice call_slice_bytes(marran_slice (*cb)(marran_slice), marran_slice s) {
  return cb(s);
}
int32_t call_pair(int32_t (*cb)(int32_t, int32_t), int32_t a, int32_t b) {
  return cb(a, b);
}
marran_slice call_slice_bad(marran_slice (*cb)(marran_slice), int32_t d) {
  (void)d;
  marran_slice s = { bad_text, sizeof bad_text };
  return cb(s);
}

static int close_calls = 0;

uint64_t make_handle(int32_t seed) { return 1000u + (uint64_t)(int64_t)seed; }
uint64_t pass_handle(uint64_t h) { return h; }
int32_t close_handle(uint64_t h) {
  (void)h;
  close_calls++;
  return 0;
}
int32_t count_close(int32_t d) {
  (void)d;
  return close_calls;
}
int32_t reset_close(int32_t d) {
  (void)d;
  close_calls = 0;
  return 0;
}
uint64_t make_noisy(int32_t seed) { return 9000u + (uint64_t)(int64_t)seed; }
int32_t close_noisy(uint64_t h) {
  printf("noisy-close %llu\n", (unsigned long long)h);
  fflush(stdout);
  return 0;
}
