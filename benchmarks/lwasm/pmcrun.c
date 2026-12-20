/* pmcrun [-c CPUS] [-i STDIN] [-o STDOUT] [-m METRICS] -- PROG ARGS...
   Runs PROG and writes a JSON object with its wall time, rusage and the user
   space hardware counters of the process and its children. */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <linux/perf_event.h>
#include <sched.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/resource.h>
#include <sys/syscall.h>
#include <sys/time.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

static const struct {
  const char *name;
  uint32_t type;
  uint64_t config;
} events[] = {
    {"instructions", PERF_TYPE_HARDWARE, PERF_COUNT_HW_INSTRUCTIONS},
    {"cycles", PERF_TYPE_HARDWARE, PERF_COUNT_HW_CPU_CYCLES},
    {"branch_misses", PERF_TYPE_HARDWARE, PERF_COUNT_HW_BRANCH_MISSES},
    {"l1d_misses", PERF_TYPE_HW_CACHE,
     PERF_COUNT_HW_CACHE_L1D | (PERF_COUNT_HW_CACHE_OP_READ << 8) |
         (PERF_COUNT_HW_CACHE_RESULT_MISS << 16)},
};
#define NEVENTS (sizeof events / sizeof events[0])

static double now(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return t.tv_sec + t.tv_nsec * 1e-9;
}

static void redirect(const char *path, int fd, int flags) {
  if (!path) return;
  int f = open(path, flags, 0644);
  if (f < 0 || dup2(f, fd) < 0) {
    perror(path);
    _exit(127);
  }
  close(f);
}

static void parse_cpus(const char *s, cpu_set_t *set) {
  CPU_ZERO(set);
  while (*s) {
    char *end;
    long lo = strtol(s, &end, 10), hi = lo;
    if (*end == '-') hi = strtol(end + 1, &end, 10);
    for (long c = lo; c <= hi; c++) CPU_SET(c, set);
    s = *end == ',' ? end + 1 : end;
    if (*end && *end != ',') break;
  }
}

int main(int argc, char **argv) {
  const char *cpus = NULL;
  const char *in = NULL, *out = NULL, *metrics = NULL;
  int opt;
  while ((opt = getopt(argc, argv, "+c:i:o:m:")) != -1) {
    switch (opt) {
    case 'c': cpus = optarg; break;
    case 'i': in = optarg; break;
    case 'o': out = optarg; break;
    case 'm': metrics = optarg; break;
    default: return 2;
    }
  }
  if (optind >= argc) {
    fprintf(stderr, "usage: pmcrun [-c CPUS] [-i IN] [-o OUT] [-m METRICS] -- PROG ARGS...\n");
    return 2;
  }
  int go[2];
  if (pipe2(go, O_CLOEXEC)) return 2;
  double t0 = now();
  pid_t pid = fork();
  if (pid == 0) {
    if (cpus) {
      cpu_set_t s;
      parse_cpus(cpus, &s);
      sched_setaffinity(0, sizeof s, &s);
    }
    redirect(in, 0, O_RDONLY);
    redirect(out, 1, O_WRONLY | O_CREAT | O_TRUNC);
    char c;
    close(go[1]);
    if (read(go[0], &c, 1) != 1) _exit(127);
    execvp(argv[optind], argv + optind);
    perror(argv[optind]);
    _exit(127);
  }
  close(go[0]);
  int fds[NEVENTS];
  for (size_t i = 0; i < NEVENTS; i++) {
    struct perf_event_attr a;
    memset(&a, 0, sizeof a);
    a.size = sizeof a;
    a.type = events[i].type;
    a.config = events[i].config;
    a.disabled = 1;
    a.enable_on_exec = 1;
    a.inherit = 1;
    a.exclude_kernel = 1;
    a.exclude_hv = 1;
    a.read_format = PERF_FORMAT_TOTAL_TIME_ENABLED | PERF_FORMAT_TOTAL_TIME_RUNNING;
    fds[i] = syscall(SYS_perf_event_open, &a, pid, -1, -1, PERF_FLAG_FD_CLOEXEC);
  }
  t0 = now();
  if (write(go[1], "x", 1) != 1) return 2;
  close(go[1]);
  int status;
  struct rusage ru;
  while (wait4(pid, &status, 0, &ru) < 0)
    if (errno != EINTR) return 2;
  double wall = now() - t0;
  FILE *m = metrics ? fopen(metrics, "w") : stderr;
  if (!m) return 2;
  int code = WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status);
  fprintf(m, "{\"status\": %d, \"wall\": %.6f, \"user\": %.6f, \"sys\": %.6f, \"maxrss_kb\": %ld",
          code, wall, ru.ru_utime.tv_sec + ru.ru_utime.tv_usec * 1e-6,
          ru.ru_stime.tv_sec + ru.ru_stime.tv_usec * 1e-6, ru.ru_maxrss);
  for (size_t i = 0; i < NEVENTS; i++) {
    uint64_t v[3];
    if (fds[i] >= 0 && read(fds[i], v, sizeof v) == sizeof v && v[2] > 0)
      fprintf(m, ", \"%s\": %.0f", events[i].name, (double)v[0] * v[1] / v[2]);
  }
  fprintf(m, "}\n");
  if (metrics) fclose(m);
  return code;
}
