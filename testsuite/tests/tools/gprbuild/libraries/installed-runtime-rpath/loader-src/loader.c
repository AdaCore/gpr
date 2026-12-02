#include <dlfcn.h>
#include <stdio.h>

int
main (int argc, char **argv)
{
  void *library;

  if (argc != 2)
    return 1;

  library = dlopen (argv[1], RTLD_NOW);
  if (library == NULL)
    {
      fprintf (stderr, "%s\n", dlerror ());
      return 1;
    }

  return dlclose (library) != 0;
}
