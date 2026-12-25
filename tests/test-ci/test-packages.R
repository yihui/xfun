library(testit)

new_pkg = function(pkg, path, ...) {
  dir_create(file.path(path, 'R'))
  writeLines(c(
    paste('Package:', pkg), 'Version: 0.0.1', 'Title: T', 'Description: T.',
    'License: MIT', ...
  ), file.path(path, 'DESCRIPTION'))
}

assert('pkg_source() loads packages with compiled code and reloads them', {
  pkg = paste0('xfunsrc', Sys.getpid())
  path = tempfile()
  new_pkg(pkg, path, 'Imports: stats')
  dir_create(file.path(path, 'src'))
  on.exit({
    if (isNamespaceLoaded(pkg)) unloadNamespace(pkg)
    unlink(path, recursive = TRUE)
  }, add = TRUE)
  writeLines(c(
    sprintf('useDynLib(%s, .registration = TRUE)', pkg), 'export(foo)',
    'importFrom(stats, setNames)', 'S3method(print, foo)'
  ), file.path(path, 'NAMESPACE'))
  r_code = function(n) writeLines(c(
    sprintf(
      "foo = function() setNames(.Call('answer', PACKAGE = '%s') + %d, 'x')",
      pkg, n
    ),
    '.hidden = function() 1',
    ".onLoad = function(lib, pkg) assign('hooked', TRUE, topenv())",
    "print.foo = function(x, ...) cat('foo\\n')"
  ), file.path(path, 'R', 'foo.R'))
  c_code = function(n) writeLines(c(
    '#include <Rinternals.h>', '#include <R_ext/Rdynload.h>',
    sprintf('SEXP answer(void) { return ScalarInteger(%d); }', n),
    'static const R_CallMethodDef calls[] = {',
    '  {"answer", (DL_FUNC) &answer, 0}, {NULL, NULL, 0}', '};',
    sprintf('void R_init_%s(DllInfo *dll) {', pkg),
    '  R_registerRoutines(dll, NULL, calls, NULL, NULL);', '}'
  ), file.path(path, 'src', 'init.c'))
  r_code(0L); c_code(42L)

  ns = pkg_source(path)
  (unname(ns$foo()) %==% 42)
  (ns$hooked)
  (exists('.hidden', paste0('package:', pkg)))
  (paste0('package:', pkg) %in% search())
  (capture.output(print(structure(1, class = 'foo'))) %==% 'foo')

  # modify R code
  r_code(1L)
  (unname(pkg_source(path)$foo()) %==% 43)
  # modify C code: the shared library must be rebuilt and reloaded
  c_code(100L)
  (unname(pkg_source(path)$foo()) %==% 101)
  c_code(200L)
  unloadNamespace(pkg)
  (unname(pkg_source(path, attach = FALSE)$foo()) %==% 201)
  (!paste0('package:', pkg) %in% search())
  # a compilation error must not break the loaded package
  writeLines('syntax error', file.path(path, 'src', 'init.c'))
  (has_error(suppressMessages(pkg_source(path))))
  (unname(asNamespace(pkg)$foo()) %==% 201)
})

assert('pkg_source() makes inst/ files available and keeps them on reload', {
  pkg = paste0('xfuninst', Sys.getpid())
  path = tempfile()
  new_pkg(pkg, path)
  dir_create(file.path(path, 'inst', 'extdata'))
  on.exit({
    if (isNamespaceLoaded(pkg)) unloadNamespace(pkg)
    unlink(path, recursive = TRUE)
  }, add = TRUE)
  f = file.path(path, 'inst', 'extdata', 'a.txt')
  writeLines('a', f)
  pkg_source(path, attach = FALSE)
  g = system.file('extdata', 'a.txt', package = pkg)
  (readLines(g) %==% 'a')
  writeLines('b', f)
  # symlinks are not used on Windows
  if (.Platform$OS.type == 'unix') (readLines(g) %==% 'b')
  pkg_source(path, attach = FALSE)
  (file.exists(f))
  (length(list.files(file.path(path, 'inst'), recursive = TRUE)) %==% 1L)
  (readLines(system.file('extdata', 'a.txt', package = pkg)) %==% 'b')
})

assert('pkg_source() reloads packages that depend on the target', {
  pkgs = paste0('xfun', c('target', 'dependent'), Sys.getpid())
  dirs = replicate(2, tempfile())
  on.exit({
    for (p in rev(pkgs)) if (isNamespaceLoaded(p)) unloadNamespace(p)
    unlink(dirs, recursive = TRUE)
  }, add = TRUE)
  new_pkg(pkgs[1], dirs[1])
  new_pkg(pkgs[2], dirs[2], paste('Imports:', pkgs[1]))
  writeLines('export(foo)', file.path(dirs[1], 'NAMESPACE'))
  writeLines(
    sprintf('importFrom(%s, foo)', pkgs[1]), file.path(dirs[2], 'NAMESPACE')
  )
  writeLines("foo = function() 'old'", file.path(dirs[1], 'R', 'a.R'))
  writeLines('bar = function() foo()', file.path(dirs[2], 'R', 'a.R'))
  pkg_source(dirs[1], attach = FALSE)
  (pkg_source(dirs[2])$bar() %==% 'old')
  writeLines("foo = function() 'new'", file.path(dirs[1], 'R', 'a.R'))
  s1 = search()
  pkg_source(dirs[1], attach = FALSE)
  # the dependent is reloaded, and is still attached at the same position
  (asNamespace(pkgs[2])$bar() %==% 'new')
  (search() %==% s1)
  # a loaded (but not attached) dependent stays unattached
  detach(paste0('package:', pkgs[2]), character.only = TRUE)
  s2 = search()
  writeLines("foo = function() 'newer'", file.path(dirs[1], 'R', 'a.R'))
  pkg_source(dirs[1], attach = FALSE)
  (asNamespace(pkgs[2])$bar() %==% 'newer')
  (search() %==% s2)
  # an attached target keeps its position even if attach = FALSE
  pkg_source(dirs[1])
  s3 = search()
  (s3[2] %==% paste0('package:', pkgs[1]))
  pkg_source(dirs[1], attach = FALSE)
  (search() %==% s3)
})

assert('install_devtools_stub() installs a devtools that calls pkg_source()', {
  lib = tempfile(); dir.create(lib)
  pkg = paste0('xfunstub', Sys.getpid()); dir = tempfile()
  on.exit({
    if (isNamespaceLoaded(pkg)) unloadNamespace(pkg)
    unlink(c(lib, dir), recursive = TRUE)
  }, add = TRUE)
  new_pkg(pkg, dir)
  writeLines('foo = function() 7', file.path(dir, 'R', 'a.R'))
  install_devtools_stub(lib)
  (nzchar(system.file(package = 'devtools', lib.loc = lib)))
  (has_error(install_devtools_stub(lib)))
  # load_all() in a new R session loads the package via xfun::pkg_source()
  v = set_envvar(c(R_LIBS = paste(
    c(lib, .libPaths()), collapse = .Platform$path.sep
  )))
  on.exit(set_envvar(v), add = TRUE)
  out = Rscript(c('-e', shQuote(sprintf(
    'devtools::load_all("%s"); cat(%s::foo())', dir, pkg
  ))), stdout = TRUE, stderr = TRUE)
  (out[length(out)] %==% '7')
})
