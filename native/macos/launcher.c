/* The main executable of a bundled Mac app (almighty-bolt/bundle): it runs the SBCL beside it with
 * the app's core in Resources. exec replaces this process, so there is one process, the one that
 * LaunchServices started, and SBCL finds the bundle from where its own executable is.
 *
 * BOLT_HEAP, when the bundle's manifest has :heap, is the dynamic space size, such as "4096MB". */

#include <libgen.h>
#include <limits.h>
#include <mach-o/dyld.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

int main(int argc, char **argv) {
  char path[PATH_MAX], real[PATH_MAX], runtime[PATH_MAX], core[PATH_MAX];
  uint32_t size = sizeof path;
  if (_NSGetExecutablePath(path, &size) != 0 || !realpath(path, real)) {
    fprintf(stderr, "%s: cannot find where this program is\n", argv[0]);
    return 1;
  }
  const char *directory = dirname(real);
  if (snprintf(runtime, sizeof runtime, "%s/sbcl", directory) >= (int)sizeof runtime ||
      snprintf(core, sizeof core, "%s/../Resources/app.core", directory) >= (int)sizeof core) {
    fprintf(stderr, "%s: its path is too long\n", argv[0]);
    return 1;
  }

  /* The runtime's options end before anything the system or a person gave, so that nothing on the
   * command line can name another core. */
  char **arguments = calloc((size_t)argc + 8, sizeof *arguments);
  if (!arguments)
    return 1;
  int n = 0;
  arguments[n++] = runtime;
  arguments[n++] = "--core";
  arguments[n++] = core;
#ifdef BOLT_HEAP
  arguments[n++] = "--dynamic-space-size";
  arguments[n++] = BOLT_HEAP;
#endif
  arguments[n++] = "--noinform";
  arguments[n++] = "--end-runtime-options";
  for (int i = 1; i < argc; i++)
    if (strncmp(argv[i], "-psn_", 5) != 0)
      arguments[n++] = argv[i];
  arguments[n] = NULL;

  /* An SBCL installed on this Mac has no say in what this one loads. */
  unsetenv("SBCL_HOME");
  execv(runtime, arguments);
  perror(runtime);
  return 1;
}
