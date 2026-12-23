/* wasi-libc declares flock(2) but does not define it. The `filelock` package
 * calls it from Root.withRootLock / Root.withRegistryLock. The compiler runs as
 * the only process in its WASI instance (one per Web Worker), so there is
 * nothing to exclude: a successful no-op is correct. */
int flock(int fd, int operation) {
  (void)fd;
  (void)operation;
  return 0;
}
