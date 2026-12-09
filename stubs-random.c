/* Cryptographically secure random bytes from the operating system, for
   encryption keys, salts and initialisation vectors. If no secure source is
   available, an exception is raised: we never fall back to an insecure one. */

#ifdef _WIN32
#define _CRT_RAND_S /* Must come before stdlib.h, to declare rand_s */
#endif

#include <stdlib.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>

#if !defined(_WIN32) && !defined(__APPLE__) && !defined(__FreeBSD__) \
  && !defined(__OpenBSD__) && !defined(__NetBSD__) && !defined(__DragonFly__)
#define CAMLPDF_USE_DEV_URANDOM
#include <errno.h>
#include <fcntl.h>
#include <unistd.h>
#endif

/* Fill buf with len random bytes. Returns 0 on success, -1 on failure. */
static int camlpdf_fill_random(unsigned char *buf, size_t len)
{
#if defined(_WIN32)
  /* rand_s uses the operating system's cryptographically secure generator */
  size_t i = 0;
  while (i < len) {
    unsigned int r;
    size_t k;
    if (rand_s(&r) != 0) return -1;
    for (k = 0; k < sizeof(r) && i < len; k++, i++) {
      buf[i] = (unsigned char) (r & 0xff);
      r >>= 8;
    }
  }
  return 0;
#elif defined(CAMLPDF_USE_DEV_URANDOM)
  size_t got = 0;
  int fd;
  do { fd = open("/dev/urandom", O_RDONLY); } while (fd < 0 && errno == EINTR);
  if (fd < 0) return -1;
  while (got < len) {
    ssize_t n = read(fd, buf + got, len - got);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0) { close(fd); return -1; }
    got += (size_t) n;
  }
  close(fd);
  return 0;
#else
  /* macOS and the BSDs: arc4random_buf cannot fail */
  arc4random_buf(buf, len);
  return 0;
#endif
}

CAMLprim value camlpdf_caml_random_bytes(value vlen)
{
  CAMLparam1(vlen);
  CAMLlocal1(result);
  intnat len = Long_val(vlen);
  unsigned char *tmp;
  if (len < 0) caml_invalid_argument("camlpdf_caml_random_bytes");
  result = caml_alloc_string(len);
  if (len == 0) CAMLreturn(result);
  /* Fill a C buffer, not the OCaml string directly, since the source may block
     (and in future we may release the runtime lock while it does). */
  tmp = malloc((size_t) len);
  if (tmp == NULL) caml_raise_out_of_memory();
  if (camlpdf_fill_random(tmp, (size_t) len) != 0) {
    free(tmp);
    caml_failwith("camlpdf: no secure source of random numbers");
  }
  memcpy(Bytes_val(result), tmp, (size_t) len);
  memset(tmp, 0, (size_t) len);
  free(tmp);
  CAMLreturn(result);
}
