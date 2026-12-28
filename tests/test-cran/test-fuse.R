library(testit)

assert('fuse() evaluates inline code in text blocks', {
  src = 'Value is `{r} 1 + 1`.'
  out = fuse(text = src, output = 'markdown')
  ('Value is 2.' %==% as.character(out))
})

assert('fuse() handles text input without code chunks', {
  src = '# My Document\n\nJust some text.'
  out = fuse(text = src, output = 'markdown')
  (src %==% as.character(out))
})

assert('code blocks after asis HTML output are rendered correctly (regression)', {
  # regression: asis output containing HTML tags must not cause following code
  # blocks to be treated as HTML content (the resulting HTML should have no
  # triple backticks)
  out = fuse(text = '#| results="asis"\ncat("<p>hi</p>\\n")\n#| foo\n1:2')
  (has_match(out, !'```'))
  (as.character(gsub('.*<pre><code class="language-r">1:2.*', '', out)) %==% '')
})

assert('fill_label() leaves an unmatched `<...>` alone (regression)', {
  # a `<...>` in chunk source that matches no chunk label previously sent
  # fill_label() into infinite recursion (node stack overflow); it must pass
  # through verbatim, while a real `<label>` still expands to that chunk source
  src = paste(c(
    '```{r lab}', '#| eval: false', 'secret_val', '```', '',
    '```{js}', 'const a = `<lab>`, b = `<${s}>`;', '```'
  ), collapse = '\n')
  out = as.character(fuse(text = src, output = 'markdown'))
  (has_match(out, 'secret_val'))          # real label expanded
  (has_match(out, I('${s}')))  # unmatched marker preserved
})

assert('fuse() fig.path option controls plot file location', {
  src = c(
    '---', 'output:', '  html:', '    options:', '      embed_resources: false',
    '---', '', '```{r}', 'plot(1)', '```'
  )
  old = reactor(fig.path = 'foo')
  out = fuse(text = src, output = 'markdown')
  reactor(old)
  (has_match(out, I('foochunk-1-1.png')))
  (file_exists('foochunk-1-1.png'))
  unlink('foochunk-1-1.png')

  old = reactor(fig.path = 'foo/bar')
  out = fuse(text = src, output = 'markdown')
  reactor(old)
  (has_match(out, I('foo/barchunk-1-1.png')))
  (file_exists(file.path('foo', 'barchunk-1-1.png')))
  unlink('foo', recursive = TRUE)
})

assert('fuse() does not let nested fuse() override outer plot files (#127)', {
  b = tempfile(fileext = '.Rmd')
  a = tempfile(fileext = '.Rmd')
  writeLines(c('```{r}', 'plot(1)', '```'), b)
  writeLines(c(
    '```{r}', 'plot(1)', '```', '',
    '```{r}',
    paste0('fuse(b, output = "markdown")'),
    '```'
  ), a)
  out = fuse(a, output = 'markdown')
  a_files = paste0(tools::file_path_sans_ext(a), '__files')
  b_files = paste0(tools::file_path_sans_ext(b), '__files')
  (has_match(out, I(basename(a_files))))
  (has_match(out, I(basename(b_files))))
  # outer and inner plots must be in separate directories
  (dir.exists(a_files))
  (dir.exists(b_files))
  (length(list.files(a_files, '\\.png$')) > 0L)
  (length(list.files(b_files, '\\.png$')) > 0L)
  unlink(c(a, b, a_files, b_files), recursive = TRUE)
})


assert('fiss() extracts R code from an R Markdown document', {
  src = c('```{r}', 'x = 1', '```', 'text', '```{r}', 'x + 1', '```')
  out = fiss(I(src))
  (c('x = 1', '', 'x + 1', '') %==% as.character(out))
})

assert('fiss() respects purl = FALSE chunk option', {
  src = c('```{r, purl=FALSE}', 'secret = 1', '```', '```{r}', 'public = 2', '```')
  out = fiss(I(src))
  (c('public = 2', '') %==% as.character(out))
})

# fuse() code chunk / inline output is snapshot-tested in test-fuse.md; the
# asserts below cover behavior that isn't a simple output comparison (S3
# classes, and the register/restore lifecycle of a custom engine).

assert('engines() registers a custom engine and restores the old value', {
  (is.null(engines('foo')))
  old = engines(foo = function(x, inline = FALSE, ...) 'x')
  (is.function(engines('foo')))
  engines(old)  # restore
  (is.null(engines('foo')))
})

assert('raw_text() wraps content in a raw block for a given format', {
  x = one_string(as.character(raw_text('<b>hi</b>', 'html')))
  (inherits(raw_text('<b>hi</b>', 'html'), 'record_asis'))
  (has_match(x, I('{=html}')))
  (has_match(x, I('<b>hi</b>')))
  # no format leaves the content unfenced
  (as.character(raw_text('plain')) %==% 'plain')
})

assert('the pele and mermaid engines output diagram code blocks', {
  (is.function(engines('pele')))
  for (e in c('pele', 'mermaid')) {
    x = fuse(
      c(sprintf('```{%s}', e), 'flowchart LR', '  A --> B', '```'),
      output = 'markdown'
    )
    (has_match(x, sprintf('``` {.%s .%s-source}\nflowchart LR', e, e)))
    (has_match(x, sprintf('``` ?%s\n', e)))
    h = mark(x)
    (has_match(h, sprintf(
      '<pre><code class="language-%s %s-source">', e, e
    )))
    (has_match(h, sprintf('<pre class="%s">', e)))

    x = fuse(
      c(sprintf('```{%s, echo = FALSE}', e), 'flowchart LR', '  A --> B', '```'),
      output = 'markdown'
    )
    (has_match(x, !sprintf('``` {.%s .%s-source}\nflowchart LR', e, e)))
    (has_match(x, sprintf('``` ?%s\n', e)))
  }
})

assert('a pinned diagram library is not added twice but its renderer is', {
  x = '---\ntitle: T\n---\n\n```pele\nflowchart LR\n  A --> B\n```'
  h = mark(x, meta = list(js = '@npm/pele@1.8.0/dist/pele.global.js'))
  (has_match(h, 'render-pele'))
  (length(gregexpr('pele[.]global', h)[[1]]) %==% 1L)
})

assert('fuse() applies the YAML resource_base to vest() in chunks', {
  src = c(
    '---', 'title: T', 'resource_base: "https://mirror.example.com/lib"', '---', '',
    '```{r, echo=FALSE, results="asis"}',
    'cat(as.character(vest(css = "@tabsets")))', '```'
  )
  out = as.character(fuse(text = src))
  (has_match(out, I('https://mirror.example.com/lib/npm/@xiee/utils/css/tabsets.min.css')))
  (has_match(out, !I('cdn.jsdelivr.net')))
})

assert('nested rendering inherits the enclosing resource_base and restores it', {
  glob = 'https://global.example.com/lib'
  base = 'https://outer.example.com/lib'
  op = options(litedown.html.options = list(resource_base = glob))
  on.exit(options(op), add = TRUE)
  src = c(
    '---', 'title: T', paste0('resource_base: "', base, '"'), '---', '',
    '```{r, echo=FALSE, results="asis"}',
    'cat(as.character(mark(I(c("---", "title: child", "---", "", "$x$")), NA)))',
    'cat(as.character(vest(css = "@tabsets")))',
    '```'
  )
  out = as.character(fuse(text = src))
  (has_match(out, I(base)))
  (has_match(out, !I(glob)))
  # outside the render context, the global option applies again
  x = as.character(vest(css = '@tabsets'))
  (has_match(x, I(glob)))
  (has_match(x, !I(base)))
})
