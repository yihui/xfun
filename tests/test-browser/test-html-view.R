library(testit)

if (has_fun('serverSocket')) assert(
  'html_view() navigates shared history across app names in a browser',
  {
  d = tempfile(); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  dir.create(file.path(d, 'a')); dir.create(file.path(d, 'b'))
  writeLines('#content { color: rgb(1, 2, 3); }', file.path(d, 'a', 'style.css'))
  writeLines('#content { color: rgb(4, 5, 6); }', file.path(d, 'b', 'style.css'))

  env = set_envvar(c(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  on.exit(set_envvar(env), add = TRUE)
  p = Rscript_bg(function(d, libs) {
    .libPaths(libs)
    options(help.ports = xfun::random_port())
    page = function(text, prefix) sprintf(paste0(
      '<!doctype html><html><head><link rel="stylesheet" href="%s/style.css">',
      '</head><body><main id="content">%s</main>',
      '<script>setTimeout(() => {',
      'document.getElementById("content").style.height = "200px"',
      '}, 200)</script></body></html>'
    ), prefix, text)
    url = xfun::html_view(
      page('one', '_a'), name = 'html-view-browser-test-a',
      assets = c('_a/' = file.path(d, 'a')), open = FALSE
    )
    saveRDS(url, file.path(d, 'url.rds'))
    repeat {
      if (file.exists(file.path(d, 'stop'))) break
      if (file.exists(file.path(d, 'update'))) {
        unlink(file.path(d, 'update'))
        url2 = xfun::html_view(
          page('two', '_b'), name = 'html-view-browser-test-b',
          assets = c('_b/' = file.path(d, 'b')), open = FALSE
        )
        saveRDS(url2, file.path(d, 'url-b.rds'))
      }
      Sys.sleep(.1)
    }
  }, list(d, .libPaths()))
  set_envvar(env)
  on.exit({
    file.create(file.path(d, 'stop'))
    for (i in seq_len(30)) {
      if (!p$is_alive()) break
      Sys.sleep(.1)
    }
    if (p$is_alive()) proc_kill(p$pid)
  }, add = TRUE, after = FALSE)
  for (i in seq_len(100)) {
    if (file.exists(file.path(d, 'url.rds'))) break
    Sys.sleep(.1)
  }
  (file.exists(file.path(d, 'url.rds')))

  s = browser_session(size = c(800, 600))
  on.exit(s$close(), add = TRUE, after = FALSE)
  s$open(readRDS(file.path(d, 'url.rds')))
  (s$eval('document.getElementById("content").textContent') %==% 'one')
  (s$eval('getComputedStyle(document.getElementById("content")).color') %==%
    'rgb(1, 2, 3)')
  (s$eval('document.getElementById("xfun-html-view-forward").hasAttribute("href")') %==%
    'false')

  file.create(file.path(d, 'update'))
  updated = FALSE
  for (i in seq_len(50)) {
    Sys.sleep(.2)
    updated = s$eval('document.readyState === "complete" &&
      document.getElementById("content")?.textContent === "two" &&
      !!document.querySelector("#xfun-html-view-back span")') == 'true'
    if (updated) break
  }
  if (!updated) stop('The browser did not display the updated page')
  (s$eval('document.getElementById("content").textContent') %==% 'two')
  (s$eval('getComputedStyle(document.getElementById("content")).color') %==%
    'rgb(4, 5, 6)')
  Sys.sleep(1)
  (s$eval('(() => {
    const content = document.getElementById("content").getBoundingClientRect();
    const caret = document.querySelector("#xfun-html-view-back span").getBoundingClientRect();
    return Math.abs(caret.top + caret.height / 2 - content.bottom / 2) < 2;
  })()') %==% 'true')
  (s$eval('document.elementFromPoint(10, innerHeight - 10).id') %==%
    'xfun-html-view-back')

  s$eval('document.getElementById("xfun-html-view-back").click()')
  Sys.sleep(3)
  (s$eval('document.getElementById("content").textContent') %==% 'one')
  (s$eval('getComputedStyle(document.getElementById("content")).color') %==%
    'rgb(1, 2, 3)')
  s$eval('document.getElementById("xfun-html-view-forward").click()')
  Sys.sleep(2)
  (s$eval('document.getElementById("content").textContent') %==% 'two')

  s$open(readRDS(file.path(d, 'url-b.rds')))
  (s$eval('document.getElementById("content").textContent') %==% 'two')
  s$eval('document.getElementById("xfun-html-view-back").click()')
  Sys.sleep(2)
  (s$eval('document.getElementById("content").textContent') %==% 'one')
  s$eval('document.getElementById("xfun-html-view-forward").click()')
  Sys.sleep(2)
  (s$eval('document.getElementById("content").textContent') %==% 'two')
  }
)
