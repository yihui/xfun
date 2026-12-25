#' Attach or load packages, and automatically install missing packages if
#' requested
#'
#' `pkg_attach()` is a vectorized version of [library()] over
#' the `package` argument to attach multiple packages in a single function
#' call. `pkg_load()` is a vectorized version of
#' [requireNamespace()] to load packages (without attaching them).
#' The functions `pkg_attach2()` and `pkg_load2()` are wrappers of
#' `pkg_attach(install = TRUE)` and `pkg_load(install = TRUE)`,
#' respectively. `loadable()` is an abbreviation of
#' `requireNamespace(quietly = TRUE)`. `pkg_available()` tests if a
#' package with a minimal version is available.
#'
#' These are convenience functions that aim to solve these common problems: (1)
#' We often need to attach or load multiple packages, and it is tedious to type
#' several `library()` calls; (2) We are likely to want to install the
#' packages when attaching/loading them but they have not been installed.
#' @param ... Package names (character vectors, and must always be quoted).
#' @param install Whether to automatically install packages that are not
#'   available using [install.packages()]. Besides `TRUE` and
#'   `FALSE`, the value of this argument can also be a function to install
#'   packages (`install = TRUE` is equivalent to `install =
#'   install.packages`), or a character string `"pak"` (equivalent to
#'   `install = pak::pkg_install`, which requires the \pkg{pak} package).
#'   You are recommended to set a CRAN mirror in the global option `repos`
#'   via [options()] if you want to automatically install packages.
#' @param message Whether to show the package startup messages (if any startup
#'   messages are provided in a package).
#' @return `pkg_attach()` returns `NULL` invisibly. `pkg_load()`
#'   returns a logical vector, indicating whether the packages can be loaded.
#' @seealso `pkg_attach2()` is similar to `pacman::p_load()`, but does
#'   not allow non-standard evaluation (NSE) of the `...` argument, i.e.,
#'   you must pass a real character vector of package names to it, and all names
#'   must be quoted. Allowing NSE adds too much complexity with too little gain
#'   (the only gain is that it saves your effort in typing two quotes).
#' @import utils
#' @export
#' @examples library(xfun)
#' pkg_attach("stats", "graphics")
#' # pkg_attach2('servr')  # automatically install servr if it is not installed
#'
#' (pkg_load("stats", "graphics"))
pkg_attach = function(
  ..., install = FALSE, message = getOption('xfun.pkg_attach.message', TRUE)
) {
  if (!message) library = function(...) {
    suppressPackageStartupMessages(base::library(...))
  }
  for (i in c(...)) {
    if (!identical(install, FALSE) && !loadable(i)) pkg_install(i, install)
    library(i, character.only = TRUE)
  }
}

#' @param error Whether to signal an error when certain packages cannot be loaded.
#' @rdname pkg_attach
#' @export
pkg_load = function(..., error = TRUE, install = FALSE) {
  n = length(pkg <- c(...)); res = logical(n)
  if (n == 0) return(invisible(res))
  for (i in seq_len(n)) {
    res[i] = loadable(p <- pkg[i])
    if (!identical(install, FALSE) && !res[i]) {
      pkg_install(p, install); res[i] = loadable(p)
    }
  }
  if (error && any(!res)) stop('Package(s) not loadable: ', paste(pkg[!res], collapse = ' '))
  invisible(res)
}

#' @param pkg A single package name.
#' @param strict If `TRUE`, use [requireNamespace()] to test if
#'   a package is loadable; otherwise only check if the package is in
#'   [`.packages`]`(TRUE)` (this does not really load the package, so it
#'   is less rigorous but on the other hand, it can keep the current R session
#'   clean).
#' @param new_session Whether to test if a package is loadable in a new R
#'   session. Note that `new_session = TRUE` implies `strict = TRUE`.
#' @rdname pkg_attach
#' @export
loadable = function(pkg, strict = TRUE, new_session = FALSE) {
  if (length(pkg) != 1L) stop("'pkg' must be a character vector of length one")
  if (new_session) {
    Rscript(c('-e', shQuote(sprintf('library("%s")', pkg))), stdout = FALSE, stderr = FALSE) == 0
  } else {
    if (strict) {
      suppressPackageStartupMessages(requireNamespace(pkg, quietly = TRUE))
    } else pkg %in% .packages(TRUE)
  }
}

#' @param version A minimal version number. If `NULL`, only test if a
#'   package is available and do not check its version.
#' @rdname pkg_attach
#' @export
pkg_available = function(pkg, version = NULL) {
  loadable(pkg) && (is.null(version) || packageVersion(pkg) >= version)
}

#' @rdname pkg_attach
#' @export
pkg_attach2 = function(...) pkg_attach(..., install = TRUE)

#' @rdname pkg_attach
#' @export
pkg_load2 = function(...) pkg_load(..., install = TRUE)

#' Load a package from its source directory
#'
#' Simulate `R CMD INSTALL` into a fixed directory of the current R session
#' (without calling it), and load or attach the result, so a package can be
#' reloaded quickly after its source files are modified. Native code in `src/`
#' is compiled with `R CMD SHLIB` in a fixed build directory, so unchanged
#' source files are not recompiled. If the package is already loaded, it is
#' unloaded first, together with all loaded packages that depend on it; these
#' packages are reloaded afterwards, and the packages that were attached are
#' attached again at their original positions on the search path.
#'
#' The package is loaded by [loadNamespace()] from a minimal installed
#' layout: `DESCRIPTION`, `NAMESPACE`, the contents of `inst/` and `data/`, the
#' shared library, and `R/` code (sourced from the original files, so that
#' source references and `R/sysdata.rda` work). Not supported: `configure`
#' scripts, lazy data (`LazyData`), roxygen comments, and other files that
#' `R CMD INSTALL` would process (such as `man/` and vignettes).
#' @param path The package source directory.
#' @param export_all Whether to export all objects (including those starting
#'   with a dot, except for internal ones such as `.__NAMESPACE__.`), in
#'   addition to the exports declared in `NAMESPACE`.
#' @param attach Whether to attach the package to the search path (a package
#'   that is already attached always stays attached).
#' @return The package namespace, invisibly.
#' @seealso `pkgload::load_all()` (also `devtools::load_all()`) has a similar
#'   purpose but works differently. It constructs the namespace environment by
#'   itself, sources the code into it, and patches base R functions (e.g.,
#'   `library.dynam()` and `system.file()`) for the loaded package. This
#'   function does not construct namespaces; it only prepares a minimal
#'   installed package directory and lets base R's own [loadNamespace()] and
#'   [library()] load it, so imports, S3 methods, hooks, and DLLs are handled
#'   by R itself, as if the package had been installed. It also has no
#'   dependencies. The price is that it supports less than `pkgload` does
#'   (e.g., no `LazyData`, and `system.file()` points to symbolic links to
#'   `inst/` in a temporary directory (copies on Windows, so changes in
#'   `inst/` require reloading there) rather than to the source tree itself).
#' @export
pkg_source = function(path = '.', export_all = TRUE, attach = TRUE) {
  path = normalizePath(path, '/', mustWork = TRUE)
  desc = read.dcf(file.path(path, 'DESCRIPTION'))[1, ]
  pkg = desc[['Package']]
  pkgs = function(x) dep_names(desc[x])
  root = file.path(tempdir(), 'pkg_source')
  lib = file.path(root, 'lib'); dest = file.path(lib, pkg)
  build = file.path(root, 'build', pkg)

  dll = if (dir.exists(src <- file.path(path, 'src'))) {
    src_re = '[.](c|cc|cpp|cxx|f|f90|f95|m|mm)$'
    dir_create(build)
    # copy only changed files (with new timestamps, so make rebuilds them), and
    # remove stale sources
    files = list.files(src, recursive = TRUE, all.files = TRUE)
    old = list.files(build, recursive = TRUE, all.files = TRUE)
    stale = setdiff(old, files)
    unlink(file.path(build, stale[!grepl('[.](o|obj|so|dll|dylib|a)$', stale)]))
    same = vapply(files, function(f) {
      f2 = file.path(build, f)
      file.exists(f2) && identical(read_bin(file.path(src, f)), read_bin(f2))
    }, logical(1))
    files = files[!same]
    for (d in unique(dirname(files))) dir_create(file.path(build, d))
    file.copy(file.path(src, files), file.path(build, files), overwrite = TRUE)
    # make only compares timestamps by the second on some systems, so delete
    # the objects and library to rebuild explicitly (all objects if a
    # non-source file changed)
    objs = if (all(grepl(src_re, files))) sub(src_re, '.o', files) else
      list.files(build, '[.]o$', recursive = TRUE)
    lib_file = paste0(pkg, .Platform$dynlib.ext)
    unlink(file.path(build, c(objs, if (length(files)) lib_file)))
    inc = vapply(pkgs('LinkingTo'), function(p) {
      if ((d <- system.file('include', package = p)) == '') '' else
        paste0('-I"', d, '"')
    }, '')
    v = set_envvar(c(CLINK_CPPFLAGS = paste(inc[inc != ''], collapse = ' ')))
    on.exit(set_envvar(v), add = TRUE)
    out = in_dir(build, Rcmd(
      c('SHLIB', '-o', lib_file, all_files(src_re, '.', full.names = FALSE)),
      stdout = TRUE, stderr = TRUE
    ))
    if (!is.null(attr(out, 'status'))) {
      message(paste(out, collapse = '\n'))
      stop('Failed to compile the native code of ', pkg)
    }
    file.path(build, lib_file)
  }

  snap = search()
  old = unload_deps(pkg)
  # unloadNamespace() doesn't unload DLLs (packages do it in .onUnload); a DLL
  # must be unloaded before it can be replaced (especially on Windows)
  # DLLs live in libs/<arch>/ on Windows
  libs = file.path(dest, 'libs')
  if (nzchar(.Platform$r_arch)) libs = file.path(libs, .Platform$r_arch)
  old_dll = getLoadedDLLs()[[pkg]][['path']]
  if (!is.null(old_dll) && dir.exists(dest) && same_path(
    dirname(old_dll), libs
  )) library.dynam.unload(pkg, dest)
  unlink(dest, recursive = TRUE)
  for (d in c(file.path(dest, c('R', 'Meta')), if (length(dll)) libs))
    dir_create(d)
  # symlink inst/ and data/ so that changes are visible without reloading; copy
  # them on Windows, where directory symlinks are junctions that unlink() cannot
  # delete (so a reload would create links inside the source directory)
  from = c(
    list.files(
      file.path(path, 'inst'), full.names = TRUE, all.files = TRUE, no.. = TRUE
    ),
    file.path(path, 'data')[dir.exists(file.path(path, 'data'))]
  )
  for (f in from) {
    to = file.path(dest, basename(f))
    if (.Platform$OS.type != 'unix' || !suppressWarnings(file.symlink(f, to)))
      file.copy(f, dest, recursive = TRUE)
  }
  if (length(dll)) file.copy(dll, libs)
  file.copy(file.path(path, 'DESCRIPTION'), dest)
  # loadNamespace() refuses to load a package with libs/ unless its
  # Meta/features.rds has the internals ID of the running R; the ID is only
  # available via .Internal(), so reuse the file of a package that ships with R
  file.copy(
    system.file('Meta', 'features.rds', package = 'stats'),
    file.path(dest, 'Meta')
  )

  ns = file.path(path, 'NAMESPACE')
  write_utf8(
    c(
      if (file.exists(ns)) read_utf8(ns),
      if (export_all) "exportPattern('^([^.]|[.]($|[^_]|_($|[^_])))')"
    ),
    file.path(dest, 'NAMESPACE')
  )
  rdir = file.path(path, 'R')
  files = if (is.na(desc['Collate'])) {
    sort(list.files(rdir, '[.][Rr]$'), method = 'radix')
  } else scan(text = desc[['Collate']], what = '', quiet = TRUE)
  sysdata = file.path(rdir, 'sysdata.rda')
  writeLines(c(
    sprintf(
      'for (f in %s) sys.source(f, environment(), keep.source = TRUE)',
      paste(deparse(file.path(rdir, files)), collapse = ' ')
    ),
    if (file.exists(sysdata))
      sprintf('load(%s, environment())', deparse(sysdata))
  ), file.path(dest, 'R', pkg))

  deps = function(x) {
    x = setdiff(pkgs(x), 'R')
    setNames(lapply(x, function(p) list(name = p)), x)
  }
  saveRDS(list(
    DESCRIPTION = desc,
    Built = list(
      R = getRversion(), Date = format(Sys.time()), OStype = .Platform$OS.type,
      Platform = if (length(dll)) R.version$platform else ''
    ),
    Rdepends = list(), Rdepends2 = list(), Suggests = list(),
    Depends = deps('Depends'), Imports = deps('Imports'),
    LinkingTo = deps('LinkingTo')
  ), file.path(dest, 'Meta', 'package.rds'))

  loadNamespace(pkg, lib.loc = lib)
  # reload the packages unloaded above (dependencies first), and restore their
  # positions on the search path (in the ascending order of positions)
  old$pos = match(sprintf('package:%s', old$name), snap)
  for (i in rev(seq_len(nrow(old)))) if (old$name[i] != pkg) tryCatch(
    loadNamespace(old$name[i], lib.loc = old$lib[i]),
    error = function(e) warning2(
      "Failed to reload '", old$name[i], "': ", conditionMessage(e)
    )
  )
  old = old[!is.na(old$pos), ]
  for (i in order(old$pos)) if (isNamespaceLoaded(old$name[i]))
    attachNamespace(old$name[i], min(old$pos[i], length(search())))
  if (attach && !paste0('package:', pkg) %in% search())
    library(pkg, lib.loc = lib, character.only = TRUE)
  invisible(asNamespace(pkg))
}

# install a stub 'devtools' package that only provides load_all(), which calls
# pkg_source(), so that RStudio's "Load All" (Ctrl + Shift + L), which runs
# devtools::load_all(), works without installing devtools and its dependencies
install_devtools_stub = function(lib = .libPaths()[1]) {
  if (nzchar(system.file(package = 'devtools', lib.loc = lib)))
    stop("The 'devtools' package is already installed in ", lib)
  d = file.path(tempfile(), 'devtools')
  dir_create(file.path(d, 'R'))
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  write_utf8(c(
    'Package: devtools', 'Version: 99.0.0', 'Title: Stub of devtools',
    'Description: Only provides load_all() via xfun::pkg_source().',
    'License: MIT + file LICENSE', 'Imports: xfun'
  ), file.path(d, 'DESCRIPTION'))
  write_utf8('export(load_all)', file.path(d, 'NAMESPACE'))
  write_utf8(
    "load_all = function(path = '.', ...) xfun::pkg_source(path)",
    file.path(d, 'R', 'load_all.R')
  )
  write_utf8('YEAR: 2026', file.path(d, 'LICENSE'))
  res = Rcmd(
    c('INSTALL', paste0('--library=', shQuote(lib)), shQuote(d)),
    stdout = TRUE, stderr = TRUE
  )
  if (!is.null(attr(res, 'status'))) stop(paste(res, collapse = '\n'))
  invisible(file.path(lib, 'devtools'))
}

# package names in a dependency field (without version requirements)
dep_names = function(x) {
  x = if (is.na(x)) character() else strsplit(as.character(x), ',')[[1]]
  sub('\\s*\\(.*', '', trimws(x))
}

# unload a package and loaded/attached packages that depend on it; return their
# names and library paths in the order of unloading
unload_deps = function(pkg) {
  if (!isNamespaceLoaded(pkg)) return(data.frame(name = character(), lib = character()))
  deps = getNamespaceUsers(pkg)
  for (a in grep_sub('^package:', '', search())) {
    d = suppressWarnings(packageDescription(a, fields = 'Depends'))
    if (pkg %in% dep_names(d)) deps = c(deps, a)
  }
  res = NULL
  for (d in unique(deps)) res = rbind(res, unload_deps(d))
  lib = dirname(getNamespaceInfo(pkg, 'path'))
  unloadNamespace(pkg)
  rbind(res, data.frame(name = pkg, lib = lib))
}

pkg_require = function(pkgs, which = length(sys.calls()) - 1) {
  f = func_name(which)
  for (p in pkgs) if (!loadable(p)) stop2(
    "The '", p, "' package is required by the function '", f, "' but not available.",
    if (is_R_CMD_check()) c(
      " If you are developing an R package, you need to declare the dependency on '",
      p, "' in the DESCRIPTION file (e.g., in 'Imports')."
    )
  )
}

# update all packages in libraries that are writable by the current user
pkg_update = function(...) {
  libs = .libPaths()
  libs = libs[file.access(libs, 2) >= 0]
  for (l in libs) update.packages(l, ask = FALSE, checkBuilt = TRUE, ...)
}

# allow users to specify a custom install.packages() function via the global
# option xfun.install.packages
pkg_install = function(pkgs, install = TRUE, ...) {
  if (length(pkgs) == 0) return(invisible())
  # in case the CRAN repo is not set up
  repos = getOption('repos')
  if (length(repos) == 0 || identical(repos, c(CRAN = '@CRAN@'))) {
    opts = options(repos = c(CRAN = 'https://cloud.r-project.org'))
    on.exit(options(opts), add = TRUE)
  }
  if (length(pkgs) > 1)
    message('Installing ', length(pkgs), ' packages: ', paste(pkgs, collapse = ' '))
  if (isTRUE(install)) install = getOption(
    'xfun.install.packages',
    if (is.na(Sys.getenv('RENV_PROJECT', NA)) || !loadable('renv')) install.packages else {
      function(pkgs, lib = NULL, ...) getFromNamespace('install', 'renv')(pkgs, library = lib, ...)
    }
  )
  if (identical(install, 'pak')) install = pak::pkg_install
  invisible(retry(install, pkgs, ..., .pause = 0))
}

#' Find out broken packages and reinstall them
#'
#' If a package is broken (i.e., not [loadable()]), reinstall it.
#'
#' Installed R packages could be broken for several reasons. One common reason
#' is that you have upgraded R to a newer `x.y` version, e.g., from `4.0.5` to
#' `4.1.0`, in which case you need to reinstall previously installed packages.
#' @param reinstall Whether to reinstall the broken packages, or only list their
#'   names.
#' @return A character vector of names of broken package.
#' @export
broken_packages = function(reinstall = TRUE) {
  libs = .libPaths()
  pkgs = unlist(lapply(libs, function(lib) {
    p = unlist(lapply(.packages(TRUE, lib), function(p) {
      if (!loadable(p, new_session = TRUE)) p
    }))
    if (length(p) && reinstall) {
      remove.packages(p, lib); pkg_install(p, lib = lib)
    }
    p
  }))
  if(reinstall) invisible(pkgs) else pkgs
}

#' Install a source package from a directory
#'
#' Run \command{R CMD build} to build a tarball from a source directory, and run
#' \command{R CMD INSTALL} to install it.
#' @param pkg The package source directory.
#' @param build Whether to build a tarball from the source directory. If
#'   `FALSE`, run \command{R CMD INSTALL} on the directory directly (note
#'   that vignettes will not be automatically built).
#' @param build_opts The options for \command{R CMD build}.
#' @param install_opts The options for \command{R CMD INSTALL}.
#' @export
#' @return Invisible status from \command{R CMD INSTALL}.
install_dir = function(pkg = '.', build = TRUE, build_opts = NULL, install_opts = NULL) {
  if (build) {
    pkg = pkg_build(pkg, build_opts)
    on.exit(unlink(pkg), add = TRUE)
  }
  res = Rcmd(c('INSTALL', install_opts, pkg))
  if (res != 0) stop('Failed to install the package ', pkg)
  invisible(res)
}

# Build a source package tarball via `R CMD build`, with optional hooks run
# before and after the build (see `run_hooks()` for what a hook can be). By
# default the hooks are auto-detected scripts under the package's tools/ dir
# (build-before.* / build-after.*). A `before` hook can modify the source tree
# (e.g. download or minify assets) so the build ships the result; the `after`
# hook always runs (even on failure) to undo those changes (e.g. git checkout).
pkg_build = function(
  dir = '.', opts = NULL, before = build_hooks('before', dir),
  after = build_hooks('after', dir)
) {
  desc = file.path(dir, 'DESCRIPTION')
  pv = read.dcf(desc, fields = c('Package', 'Version'))
  # delete existing tarballs
  unlink(sprintf('%s_*.tar.gz', pv[1, 1]))
  # run `after` hooks no matter what follows (build error, or a failing `before`
  # that left the source tree half-modified) — the place to restore the tree
  if (length(after)) on.exit(run_hooks(after, dir), add = TRUE)
  run_hooks(before, dir)
  Rcmd(c('build', opts, shQuote(dir)))
  pkg = sprintf('%s_%s.tar.gz', pv[1, 1], pv[1, 2])
  if (!file_exists(pkg)) stop('Failed to build the package ', pkg)
  pkg
}

# default hooks: tools/build-before.* / tools/build-after.* under the pkg dir
build_hooks = function(when, dir) {
  all_files(sprintf('^build-%s[.]', when), file.path(dir, 'tools'), recursive = FALSE)
}

# run each hook in `dir`: a function is called in-process; a script path is run
# in a separate process, dispatched by extension (.R -> Rscript, .sh -> sh)
run_hooks = function(hooks, dir = '.') for (h in hooks) in_dir(dir, {
  if (is.function(h)) h() else {
    res = switch(
      tolower(file_ext(h)),
      r = Rscript(shQuote(h)), sh = system2('sh', shQuote(h)), system2(h)
    )
    if (res != 0) stop('Build hook failed (exit ', res, '): ', h)
  }
})

# install dependencies given a package DESCRIPTION
install_deps = function(dir = '.') {
  d = read.dcf(file.path(dir, 'DESCRIPTION'))
  d = d[1, intersect(colnames(d), c('Depends', 'Imports', 'Suggests', 'LinkingTo'))]
  d = unlist(strsplit(d, ',\\s*'), use.names = FALSE)
  d = gsub('\\(.*\\)', '', d)
  d = gsub('^\\s+|\\s+$', '', d)
  d = setdiff(d, c('R', base_pkgs()))
  if (length(d)) {
    db = available.packages()
    d2 = NULL
    for (p in intersect(d, rownames(db))) d2 = c(d2, tryCatch(
      if (packageVersion(p) < db[p, 'Version']) p,
      error = function(e) p
    ))
    pkg_install(d2)
  }
}

#' An alias of `remotes::install_github()`
#'
#' This alias is to make autocomplete faster via `xfun::install_github`, because
#' most `remotes::install_*` functions are never what I want. I only use
#' `install_github` and it is inconvenient to autocomplete it, e.g.
#' `install_git` always comes before `install_github`, but I never use it. In
#' RStudio, I only need to type `xfun::ig` to get `xfun::install_github`.
#' @param ... Arguments to be passed to [remotes::install_github()].
#' @export
install_github = function(...) remotes::install_github(...)

# Remove packages not installed from CRAN
reinstall_from_cran = function(dry_run = TRUE, skip_github = TRUE) {
  r = paste(c('Repository', if (skip_github) 'GithubRepo'), collapse = '|')
  r = paste0('^(', r, '): ')
  for (lib in .libPaths()) {
    pkgs = .packages(TRUE, lib)
    pkgs = setdiff(pkgs, c('xfun', 'rstudio', base_pkgs()))
    for (p in pkgs) {
      desc = read_utf8(system.file('DESCRIPTION', package = p, lib.loc = lib))
      if (!any(grepl(r, desc))) {
        if (dry_run) message(p, ': ', lib) else install.packages(p, lib = lib)
      }
    }
  }
}

#' Convert package news to the Markdown format
#'
#' Read the package news with [news()], convert the result to
#' Markdown, and write to an output file (e.g., \file{NEWS.md}). Each package
#' version appears in a first-level header, each category (e.g., \samp{NEW
#' FEATURES} or \samp{BUG FIXES}) is in a second-level header, and the news
#' items are written into bullet lists.
#' @param package,... Arguments to be passed to [news()].
#' @param output The output file path.
#' @param category Whether to keep the category names.
#' @return If `output = NA`, returns the Markdown content as a character
#'   vector, otherwise the content is written to the output file.
#' @export
#' @examplesIf interactive()
#' # news for the current version of R
#' xfun::news2md("R", Version == getRversion(), output = NA)
news2md = function(package, ..., output = 'NEWS.md', category = TRUE) {
  db = news(package = package, ...)
  k = db[, 'Category']
  db[is.na(k), 'Category'] = ''  # replace NA category with ''
  res = unlist(lapply(unique(db[, 'Version']), function(v) {
    d1 = db[db[, 'Version'] == v, ]
    res = unlist(lapply(unique(d1[, 'Category']), function(k) {
      txt = d1[d1[, 'Category'] == k, 'Text']
      txt = txt[txt != '']
      if (k == '' && length(txt) == 0) return()
      txt = gsub('\n *', ' ', txt)
      c(if (category && k != '') paste('##', k), if (length(txt)) paste('-', txt))
    }))
    if (is.na(dt <- d1[1, 'Date'])) dt = '' else dt = paste0(' (', dt, ')')
    c(sprintf('# CHANGES IN %s VERSION %s%s', package, v, dt), res)
  }))
  res = c(rbind(res, ''))  # add a blank line after each line
  if (is.na(output)) raw_string(res) else write_utf8(res, output)
}

#' Get base R package names
#'
#' Return base R package names.
#' @return A character vector of base R package names.
#' @export
#' @examples
#' xfun::base_pkgs()
base_pkgs = function() {
  if (is.function(f <- asNamespace('tools')$standard_package_names)) f()[['base']] else c(
    'base', 'compiler', 'datasets', 'graphics', 'grDevices', 'grid', 'methods',
    'parallel', 'splines', 'stats', 'stats4', 'tcltk', 'tools', 'utils'
  )
}
