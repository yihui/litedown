library(testit)

# mark() returns a raw_string (with a 'lang' attribute); strip it for %==% checks
mark2 = function(...) as.character(mark(...))

assert('mark() with empty or trivial input produces empty output', {
  # character(0) gives a length-0 raw_string
  (length(mark(character(0))) %==% 0L)
  # empty string gives an empty raw_string
  (nchar(mark('')) %==% 0L)
  # empty file does not error and writes an empty HTML file
  f = tempfile()
  file.create(f)
  out = mark(f)
  (file_exists(out))
  (file.info(out)[, 'size'] %==% 0)
  unlink(c(f, out))
})

assert('mark() writes to a file when given a file path and returns it invisibly', {
  f = tempfile(fileext = '.html')
  ret = mark('Hello.', output = f)
  (file_exists(f))
  (ret %==% f)
  unlink(f)
})

assert('mark() treats I() input as text, not a file path', {
  out = mark(I('foo.md'), output = NA)
  (has_match(out, 'foo'))
})

assert('mark() supports LaTeX and plain text output formats', {
  tex = mark('Hello _world_!', '.tex')
  (has_match(tex, '\\\\emph'))
  txt = mark('Hello _world_!', 'text')
  (has_match(txt, 'Hello world'))
})

assert('mark() processes YAML metadata and applies title to output', {
  src = c('---', 'title: My Doc', '---', '', '# Hello')
  out = mark(I(src))
  (has_match(out, I('<title>My Doc</title>')))
})

assert('mark() renders inline and display LaTeX math via the C extension', {
  # inline $...$ -> \(...\); only &, <, > are escaped in HTML (not quotes)
  (mark2('a $x < y$ b', 'html') %==% '<p>a \\(x &lt; y\\) b</p>')
  # display $$...$$ is kept verbatim for the JS math engine to render
  (mark2(c('d:', '', '$$a & b$$'), 'html') %==% '<p>d:</p>\n<p>$$a &amp; b$$</p>')
  # LaTeX output keeps math bodies verbatim (no escaping)
  (mark2('a $x < y$ b', 'latex') %==% 'a \\(x < y\\) b')
})

assert('mark() does not treat currency or spaced dollars as math', {
  # $ followed by a digit, or padded with spaces, is not math (matches xfun rules)
  (mark2('price $5 and $6', 'html') %==% '<p>price $5 and $6</p>')
  (mark2('bad $ x $ here', 'html') %==% '<p>bad $ x $ here</p>')
  # math inside inline code is left untouched
  (has_match(mark('code `$x$` stays', 'html'), I('<code>$x$</code>')))
})

assert('mark() protects math bodies from Markdown interpretation (yihui/litedown#33)', {
  # underscores/asterisks/brackets in math must not become emphasis/links
  (mark2('$a_1 * b_2$', 'html') %==% '<p>\\(a_1 * b_2\\)</p>')
  (mark2('$f[x]$', 'html') %==% '<p>\\(f[x]\\)</p>')
})

assert('display math blocks preserve Markdown-like lines and indentation', {
  math = c('$$', 'x', '- y', '+ z', '* w', '    + q', '', '    r', '$$')
  body = paste(math, collapse = '\n')
  (mark2(math, 'html') %==% paste0('<p>', body, '</p>'))
  (mark2(math, 'latex') %==% body)
  (mark2(c('$$x', '- y$$', '', 'After.'), 'html') %==%
     '<p>$$x\n- y$$</p>\n<p>After.</p>')
  (mark2(c('$$x$$ followed by text', '', 'After.'), 'html') %==%
     '<p>$$x$$ followed by text</p>\n<p>After.</p>')
  (mark2(c('$$', '@fig:test', '::: foo', '$$'), 'html') %==%
     '<p>$$\n@fig:test\n::: foo\n$$</p>')
  (mark2(c('$$', '1/2', '$$'), 'html', options = '+smartypants') %==%
     '<p>$$\n1/2\n$$</p>')
  x = c('1/2', '', '$$', '1/2', '$$', '', '```', '1/2', '```')
  out = mark2(x, 'html', options = '+smartypants')
  (has_match(out, I(mark2('1/2', 'html', options = '+smartypants'))))
  (has_match(out, I('<p>$$\n1/2\n$$</p>')))
  (has_match(out, I('<pre><code>1/2\n</code></pre>')))
  (mark2(c('Before', '$$', 'a & b < c', '$$', 'After'), 'html') %==%
     '<p>Before</p>\n<p>$$\na &amp; b &lt; c\n$$</p>\n<p>After</p>')
  (mark2(c('Before', '$$', 'x', '$$', 'After'), 'latex') %==%
     'Before\n\n$$\nx\n$$\n\nAfter')
  (mark2(c('$$', 'x', '', '- y'), 'html') %==%
     '<p>$$\nx\n\n- y\n</p>')
  (has_match(mark2(c('> $$', '> x', '> - y', '> $$'), 'html'),
             I('<p>$$\nx\n- y\n$$</p>')))
  (has_match(mark2(c('- item', '', '  $$', '  x', '  - y', '  $$'), 'html'),
             I('<p>$$\nx\n- y\n$$</p>')))
  (has_match(mark2(c('```', '$$', '- y', '$$', '```'), 'html'),
             I('<pre><code>$$\n- y\n$$\n</code></pre>')))
  (has_match(mark2(math, 'html', options = '-latex_math'), I('<ul>')))
})

assert('mark() renders LaTeX environments verbatim via the C extension', {
  env = c('\\begin{align}', 'a_1 & = b\\\\', 'c & = d', '\\end{align}')
  # HTML: wrapped in <p>, backslashes preserved (incl. \\), only &<> escaped
  h = mark(env, 'html')
  (has_match(h, I('<p>\\begin{align}')))
  (has_match(h, I('a_1 &amp; = b\\\\')))
  (has_match(h, I('\\end{align}</p>')))
  # LaTeX: emitted verbatim, no escaping of backslashes or &
  l = mark(env, 'latex')
  (has_match(l, I('\\begin{align}')))
  (has_match(l, I('a_1 & = b\\\\')))
})

assert('.part headings become \\part in LaTeX, with * if unnumbered', {
  (mark2('# Foundations {.part}\n\n# Basics', 'latex') %==% '\\part{Foundations}\n\n\\section{Basics}')
  (mark2('# Preface {.part .unnumbered}', 'latex') %==% '\\part*{Preface}')
})

assert('mark() disables math when the latex_math option is off', {
  (mark2('a $x$ b', 'html', options = '-latex_math') %==% '<p>a $x$ b</p>')
})

assert('mark() loads a math library only when math is actually rendered', {
  # render a full HTML document (with a template) and check whether KaTeX is
  # loaded; it should be loaded iff real math ends up in the output
  has_katex = function(x, options = NULL) {
    out = mark(I(c('---', 'title: t', '---', '', x)), NA, options = options)
    has_match(out, '(?i)katex')
  }
  # real math -> load
  (has_katex('a $x$ b'))
  (has_katex(c('d:', '', '$$x + y$$')))
  (has_katex(c('$$', 'x', '- y', '    + z', '$$')))
  (has_katex(c('\\begin{align}', 'a &= b', '\\end{align}')))
  # A literal <pre> in raw HTML must not hide math before a code block.
  (has_katex(c(
    '```{=html}', "<script>const tag = '<pre>';</script>", '```', '',
    '$$x + y$$', '', '```', 'code', '```'
  )))
  (has_katex(c(
    '```{=html}',
    "<script>const tag = '<code>$$not math$$</code>';</script>",
    '```', '', '$$x + y$$'
  )))
  (!has_katex('a $x$ b', options = '-js_math'))
  # false positives that must NOT load a math library
  (!has_katex('inline code `$x$` here'))       # $ inside inline code
  (!has_katex('it costs $5 and $6 total'))      # currency
  (!has_katex(c('```', 'f \\(x)', '```')))      # \( inside a code block
  (!has_katex(c('`$x$` $x$!', '', '$$x + y$$'), options = '-latex_math'))  # disabled
  (!has_katex('no math at all'))
})

assert('mark() renders superscript, subscript, and strikethrough via the C extension', {
  # ^x^ -> <sup>, ~x~ -> <sub>, ~~x~~ -> <del>
  (mark2('H~2~O and E=mc^2^', 'html') %==% '<p>H<sub>2</sub>O and E=mc<sup>2</sup></p>')
  (mark2('~~gone~~', 'html') %==% '<p><del>gone</del></p>')
  # content between delimiters is parsed as inline Markdown (nesting works)
  (mark2('a^b*c*^', 'html') %==% '<p>a<sup>b<em>c</em></sup></p>')
  # LaTeX output
  (mark2('H~2~O', 'latex') %==% 'H\\textsubscript{2}O')
  (mark2('E=mc^2^', 'latex') %==% 'E=mc\\textsuperscript{2}')
  (mark2('~~gone~~', 'latex') %==% '\\sout{gone}')
})

assert('mark() keeps [^x] as a footnote reference, not a superscript', {
  out = mark2(c('text[^1]', '', '[^1]: note.'), 'html')
  (has_match(out, I('<sup class="footnote-ref">')))
})

assert('mark() renders LaTeX footnotes inline via the C extension', {
  # the definition body is moved inline to the first reference as \footnote{}
  # (cmark otherwise moves definitions to the end of the document)
  (mark2(c('Hi[^a] there.', '', '[^a]: A _note_.'), 'latex') %==%
     'Hi\\footnote{A \\emph{note}.} there.')
  # two distinct footnotes each render as their own \footnote{}
  (mark2(c('A[^a] B[^b].', '', '[^a]: first.', '', '[^b]: second.'), 'latex') %==%
     'A\\footnote{first.} B\\footnote{second.}.')
  # a repeated reference reuses the number via \footnotemark[N] (N is the
  # footnote index), so LaTeX's footnote counter is not advanced twice
  (mark2(c('A[^a] again[^a].', '', '[^a]: shared.'), 'latex') %==%
     'A\\footnote{shared.} again\\footnotemark[1].')
  # footnotes disabled: no \footnote is emitted (the reference stays literal)
  x = mark2(c('A[^a].', '', '[^a]: x.'), 'latex', options = '-footnotes')
  (has_match(x, !I('\\footnote')))
})

assert('mark() toggles superscript/subscript/strikethrough independently', {
  # each option controls only its own feature, even though ~ drives two of them
  (mark2('~~x~~', 'html', options = '-strikethrough') %==% '<p>~~x~~</p>')
  (mark2('~x~', 'html', options = '-strikethrough') %==% '<p><sub>x</sub></p>')
  (mark2('~x~', 'html', options = '-subscript') %==% '<p>~x~</p>')
  (mark2('~~x~~', 'html', options = '-subscript') %==% '<p><del>x</del></p>')
  (mark2('x^2^', 'html', options = '-superscript') %==% '<p>x^2^</p>')
})

assert('mark() renders raw content blocks via the C extension', {
  raw = function(lang, body) c(sprintf('```{=%s}', lang), body, '```')
  # ```{=html} -> verbatim in HTML output, discarded in LaTeX output
  (mark2(raw('html', '<hr class="x">'), 'html') %==% '<hr class="x">')
  (mark2(raw('html', '<hr>'), 'latex') %==% '')
  # ```{=latex} / ```{=tex} -> verbatim in LaTeX output, discarded in HTML output
  (mark2(raw('latex', '\\textbf{x}'), 'latex') %==% '\\textbf{x}')
  (mark2(raw('tex', '\\foo'), 'latex') %==% '\\foo')
  (mark2(raw('latex', '\\textbf{x}'), 'html') %==% '')
  # an unknown target (e.g. {=markdown}) is discarded in every format
  (mark2(raw('markdown', '*x*'), 'html') %==% '')
  (mark2(raw('markdown', '*x*'), 'latex') %==% '')
  # raw blocks don't escape their body and sit between surrounding prose
  (mark2(c('before', '', raw('html', '<hr>'), '', 'after'), 'html') %==%
     '<p>before</p>\n<hr>\n<p>after</p>')
})

assert('mark() applies {.class #id key=val} attributes in a canonical order', {
  # convert_attrs() (headings/links/divs) and the code block 'attributes'
  # extension share one C implementation, so all of them emit attributes in the
  # order class, id, then the remaining key=value tokens (in source order),
  # regardless of the order the tokens appear in the source
  (mark2('# Hi {.foo .bar #baz style="x"}') %==%
     '<h1 class="foo bar" id="baz" style="x">Hi</h1>')
  # tokens in a scrambled order still come out class, id, rest
  (mark2('# Hi {style="a" .foo k="b" #id}') %==%
     '<h1 class="foo" id="id" style="a" k="b">Hi</h1>')
  # a fenced Div and an inline link use the same ordering
  (mark2(c('::: {#baz .foo}', 'x', ':::')) %==%
     '<div class="foo" id="baz">\n<p>x</p>\n</div>')
  (mark2('[t](u){#baz .foo}') %==% '<p><a href="u" class="foo" id="baz">t</a></p>')
  # a code block goes through the same C core (with the language- class prefix)
  (mark2(c('```{#baz .foo}', 'x', '```')) %==%
     '<pre><code class="language-foo" id="baz">x\n</code></pre>')
})

assert('mark() attaches inline attributes to links, images, and spans in C', {
  # the 'inlineattrs' extension handles {...} after a link/image at the C level
  # image: class first, then remaining key=value tokens; width kept verbatim
  (mark2('![alt](a.png){.round width="400"}') %==%
     '<p><img src="a.png" alt="alt" class="round" width="400" /></p>')
  # an empty link href becomes a <span> carrying the attributes
  (mark2('[t](){.foo}') %==% '<p><span class="foo">t</span></p>')
  # a link with no trailing {...} is untouched
  (mark2('[t](u)') %==% '<p><a href="u">t</a></p>')
  # smart quotes inside the attribute list are normalized back to straight quotes
  (mark2('[t](u){k="v"}') %==% '<p><a href="u" k="v">t</a></p>')

  # LaTeX: image percent width -> \linewidth; other attributes dropped, and no
  # stray brace text is left behind on links/spans
  (mark2('![alt](a.png){width="40%" .foo}', 'latex') %==%
     '\\protect\\includegraphics[width=0.4\\linewidth]{a.png}')
  (mark2('[t](u){.foo}', 'latex') %==% '\\href{u}{t}')
  (mark2('[t](){.foo}', 'latex') %==% '{t}')
})

assert('mark() renders a raw LaTeX math environment as math in HTML too', {
  # documented exception: a raw {=latex}/{=tex} block that is a math environment
  # is wrapped in <p>...</p> for HTML so the JS math library can typeset it
  env = c('```{=latex}', '\\begin{align}', 'a &= b', '\\end{align}', '```')
  (mark2(env, 'html') %==% '<p>\n\\begin{align}\na &amp;= b\n\\end{align}\n</p>')
  # in LaTeX output it is emitted verbatim (no <p> wrapper, no escaping)
  (mark2(env, 'latex') %==% '\\begin{align}\na &= b\n\\end{align}')
  # it loads a math library even when latex_math is disabled, because the raw
  # block is rendered as math regardless of that option
  has_katex = function(x, options = NULL) {
    out = mark(I(c('---', 'title: t', '---', '', x)), NA, options = options)
    has_match(out, '(?i)katex')
  }
  (has_katex(env))
  (has_katex(env, options = '-latex_math'))
  # a raw HTML block or a non-math raw LaTeX block must NOT load a math library
  (!has_katex(c('```{=html}', '<hr>', '```')))
  (!has_katex(c('```{=latex}', '\\textbf{x}', '```')))
})

assert('mark() uses <iframe> instead of <img> for PDF files in HTML output', {
  (mark2('![](a.pdf)') %==%
     '<p><iframe src="a.pdf" title="" loading="lazy"></iframe></p>')
  (mark2('![cap](b.PDF#page=2){.c}') %==%
     '<p><iframe src="b.PDF#page=2" title="cap" class="c" loading="lazy"></iframe></p>')
  (mark2('![x](a.pdfx)') %==% '<p><img src="a.pdfx" alt="x" /></p>')
})

assert('embed_resources() drops ?query/#hash only if the bare path exists', {
  d = tempfile(); dir.create(d); owd = setwd(d); on.exit(setwd(owd))
  # a real PDF, since xfun::mime_type() sniffs the content if 'mime' is absent
  grDevices::pdf('a.pdf'); plot.new(); invisible(dev.off())
  o = list(embed_resources = 'local', embed_cleanup = FALSE)
  b64 = function(x) has_match(embed_resources(x, o), 'data:application/pdf;base64,')
  (b64('<iframe src="a.pdf#page=2"></iframe>'))
  (b64('<iframe src="a.pdf?v=1"></iframe>'))
  # raw HTML tag with extra attributes
  (b64('<iframe src="a.pdf" title="x" height="400"></iframe>'))
  x = embed_resources('<iframe src="a.pdf?v=1#page=2"></iframe>', o)
  (has_match(x, '#page=2"'))
  (has_match(x, !'v=1'))
  (has_warning(embed_resources('<iframe src="b.pdf#page=2"></iframe>', o)))
})

assert('the HTML template uses semantic elements for frontmatter, body, and TOC', {
  x = mark(I(c('---', 'title: T', '---', '', '## A', '', '## B')), '.html', options = 'toc')
  (has_match(x, '<header class="frontmatter">'))
  (has_match(x, '<main>'))
  (has_match(x, '<article class="">'))
  (has_match(x, '<nav id="TOC">'))
})

assert('citations in headings do not leave <a> nested in the TOC', {
  bib = tempfile(fileext = '.bib')
  on.exit(unlink(bib), add = TRUE)
  writeLines('@book{bar, title={Bar}, author={A B}, year=2020, publisher={P}}', bib)
  x = mark(I(c(
    sprintf('---\nbibliography: %s\n---', bib), '', '## foo @bar', '', '## baz [@bar]', '', 'text'
  )), '.html', options = 'toc')
  toc = gsub('(?s).*<nav id="TOC">(.*?)</nav>.*', '\\1', x, perl = TRUE)
  (has_match(toc, '<a href="#sec:foo-bar">foo B'))
  (has_match(toc, !'<a[^>]*><a'))
  (has_match(toc, !'</a>[^<]*</a>'))
})

assert('mark() uses a custom resource_base for math and highlight assets', {
  base = 'https://mirror.example.com/lib'
  h = as.character(mark(
    I(c('---', 'title: T', '---', '', '$x$', '', '```r', '1', '```')), NA,
    options = list(resource_base = base)
  ))
  (has_match(h, I(paste0(base, '/npm/katex/dist/katex.min.js'))))
  (has_match(h, I(paste0(base, '/npm/katex/dist/contrib/auto-render.min.js'))))
  (has_match(h, I(paste0(base, '/npm/@xiee/utils/js/render-katex.min.js'))))
  (has_match(h, I(paste0(base, '/npm/@xiee/utils/js/prism-lite.min.js'))))
  (has_match(h, !I('cdn.jsdelivr.net')))
  (has_match(h, !I('/combine/')))
  # a top-level YAML field works too
  h = as.character(mark(I(c(
    '---', 'title: T', paste0('resource_base: "', base, '"'), '---', '', '$x$'
  ))))
  (has_match(h, I(paste0(base, '/npm/katex/dist/katex.min.js'))))
  (has_match(h, !I('cdn.jsdelivr.net')))
})

assert('mark() embeds resources from a local resource_base', {
  d = basename(tempfile('assets-'))
  dir.create(file.path(d, 'npm/test/fonts'), recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines('console.log(1)', file.path(d, 'npm/test/foo.js'))
  writeLines(
    c('@font-face {', '  font-family: "F";', '  src: url("fonts/f.woff2");', '}'),
    file.path(d, 'npm/test/font.css')
  )
  writeBin(as.raw(1:4), file.path(d, 'npm/test/fonts/f.woff2'))
  src = c('---', 'title: t', '---')
  h = as.character(mark(
    I(src), NA,
    options = list(resource_base = d),
    meta = list(js = '@npm/test/foo.js', css = '@npm/test/font.css')
  ))
  (has_match(h, I('console.log(1)')))
  (has_match(h, 'base64,'))
  (has_match(h, !I('fonts/f.woff2')))
  h = as.character(mark(
    I(src), NA,
    options = list(resource_base = d, embed_resources = FALSE),
    meta = list(js = '@npm/test/foo.js')
  ))
  (has_match(h, I(sprintf('src="%s/npm/test/foo.js"', d))))
  (has_match(h, !I('console.log(1)')))
  # an absolute local base cannot be linked when embedding is disabled
  (has_error(mark(
    I(src), NA,
    options = list(
      resource_base = normalizePath(d), embed_resources = FALSE
    ),
    meta = list(js = '@npm/test/foo.js')
  )))
})

assert('resource_base precedence and scope are restored after mark()', {
  glob = 'https://global.example.com/lib'
  yaml = 'https://yaml.example.com/lib'
  arg = 'https://arg.example.com/lib'
  op = options(litedown.html.options = list(resource_base = glob))
  on.exit(options(op), add = TRUE)
  doc = c('---', 'title: T', paste0('resource_base: "', yaml, '"'), '---', '', '$x$')
  h = as.character(mark(I(doc), NA))
  (has_match(h, I(yaml)))
  (has_match(h, !I(glob)))
  h = as.character(mark(I(doc), NA, options = list(resource_base = arg)))
  (has_match(h, I(arg)))
  (has_match(h, !I(yaml)))
  h = as.character(mark(I(c('---', 'title: T', '---', '', '$x$')), NA))
  (has_match(h, I(glob)))
  # the explicit base does not leak into subsequent asset generation
  x = as.character(vest(css = '@tabsets'))
  (has_match(x, I(glob)))
  (has_match(x, !I(arg)))
})

assert('mark() names resolved assets relative to the output directory', {
  d = tempfile('resbase-')
  out = file.path(d, 'out')
  dir.create(file.path(out, 'assets/npm/test'), recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines('console.log(1)', file.path(out, 'assets/npm/test/foo.js'))
  src = c('---', 'title: T', '---')
  f = file.path(out, 'embed.html')
  mark(I(src), f, options = list(resource_base = './assets'),
       meta = list(js = '@npm/test/foo.js'))
  h = one_string(readLines(f))
  (has_match(h, I('console.log(1)')))
  f = file.path(out, 'link.html')
  mark(I(src), f, options = list(resource_base = './assets', embed_resources = FALSE),
       meta = list(js = '@npm/test/foo.js'))
  h = one_string(readLines(f))
  (has_match(h, I('src="./assets/npm/test/foo.js"')))
})

assert('mark() embeds local MathJax and its fonts', {
  d = tempfile('mathjax-')
  dir.create(file.path(d, 'npm/@xiee/utils/js'), recursive = TRUE)
  dir.create(file.path(d, 'npm/mathjax@3/es5/output/chtml/fonts/woff-v2'), recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines('console.log("config")', file.path(d, 'npm/@xiee/utils/js/mathjax-config.min.js'))
  writeLines(c(
    'var x = {fontURL: foo("output/chtml/fonts/woff-v2")};',
    'var y = "src:\'url("%%URL%%/f.woff")";'
  ), file.path(d, 'npm/mathjax@3/es5/tex-mml-chtml.js'))
  writeBin(as.raw(1:4), file.path(
    d, 'npm/mathjax@3/es5/output/chtml/fonts/woff-v2/f.woff'
  ))
  src = c('---', 'title: T', '---', '', '$x$')
  h = as.character(mark(
    I(src), NA, options = list(resource_base = d, js_math = 'mathjax')
  ))
  (has_match(h, 'base64,'))
  (has_match(h, I('console.log("config")')))
  (has_match(h, !I('%%URL%%')))
  (has_match(h, !I('cdn.jsdelivr.net')))
})

assert('mark() keeps explicit URLs unchanged with a custom resource_base', {
  base = 'https://mirror.example.com/lib'
  url = 'https://cdn.jsdelivr.net/npm/foo/a.js'
  h = as.character(mark(
    I(c('---', 'title: T', '---')), NA,
    options = list(resource_base = base),
    meta = list(js = url, css = '@tabsets')
  ))
  (has_match(h, I(paste0('src="', url, '"'))))
  (has_match(h, !I('cdn.jsdelivr.net/npm/foo@')))
  (has_match(h, I(paste0(base, '/npm/@xiee/utils/css/tabsets.min.css'))))
})
