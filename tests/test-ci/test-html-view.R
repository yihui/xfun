library(testit)

if (has_fun('serverSocket')) assert(
  'html_view() serves registered assets and shared, bounded history',
  {
  old = list(history = .html_views$history, assets = .html_views$assets)
  opts = options(xfun.html_view.max = 2L, help.ports = random_port())
  d = tempfile(); dir.create(d)
  dir.create(file.path(d, 'nested'))
  writeLines('body { color: red; }', file.path(d, 'nested', 'table.css'))
  on.exit({
    stop_app(c('html-view-test-a', 'html-view-test-b'))
    .html_views$history = old$history
    .html_views$assets = old$assets
    options(opts)
    unlink(d, recursive = TRUE)
  }, add = TRUE)
  .html_views$history = NULL

  url = html_view(
    '<html><body>first</body></html>', name = 'html-view-test-a',
    assets = c('_table/' = d), open = FALSE
  )
  handler = get0('html-view-test-a', .httpd_env(), inherits = FALSE)
  prefix = '/custom/html-view-test-a/'
  asset = handler(paste0(prefix, '_table/nested/table.css'))
  (readLines(asset$file) %==% 'body { color: red; }')
  (asset$`content-type` %==% 'text/css')

  url2 = html_view(
    '<html><body>second</body></html>', name = 'html-view-test-a', open = FALSE
  )
  (url2 %==% url)
  (has_match(handler(prefix, query = c(v = '1'))$payload, I('first')))
  (has_match(handler(prefix, query = c(v = '2'))$payload, I('second')))
  (handler(prefix, query = c(v = ''))$payload %==% '2')

  html_view('<html><body>third</body></html>', name = 'html-view-test-b', open = FALSE)
  handler2 = get0('html-view-test-b', .httpd_env(), inherits = FALSE)
  (has_match(handler2('/custom/html-view-test-b/', query = c(v = '2'))$payload,
    I('second')))
  (has_match(handler(prefix, query = c(v = '1'))$payload, I('second')))
  (has_match(handler(prefix, query = c(v = '3'))$payload, I('third')))
  (readLines(handler2('/custom/html-view-test-b/_table/nested/table.css')$file) %==%
    'body { color: red; }')

  replacement = file.path(d, 'replacement')
  dir.create(replacement); dir.create(file.path(replacement, 'nested'))
  writeLines('body { color: blue; }', file.path(replacement, 'nested', 'table.css'))
  html_view(
    '<html><body>fourth</body></html>', name = 'html-view-test-a',
    assets = c('_table/' = replacement), open = FALSE
  )
  (readLines(handler2('/custom/html-view-test-b/_table/nested/table.css')$file) %==%
    'body { color: blue; }')

  handler(prefix, query = c(alive = 'false'))
  (.html_views$history$alive %==% FALSE)
  }
)
