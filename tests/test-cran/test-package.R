library(testit)

# use the installed litedown package itself as a stable test fixture
pkg = 'litedown'

# test_pkg() installs a minimal build with no help database, so Rd-based
# functions (Rd_aliases(), pkg_manual()) can't run there; gate those tests.
has_rd = !inherits(try(tools::Rd_db(pkg), silent = TRUE), 'try-error')

# NEWS.md is not always installed (e.g., older R versions don't ship it in the
# package's installed dir), so gate NEWS-based tests on its presence.
has_news = file_exists(detect_news(pkg))

assert('header_class() builds the {.unlisted .unnumbered} attribute string', {
  # both off -> both classes (Markdown form)
  (header_class(FALSE, FALSE) %==% ' {.unlisted .unnumbered}')
  # toc on but numbering off -> only .unnumbered
  (header_class(TRUE, FALSE) %==% ' {.unnumbered}')
  # both on -> empty
  (header_class(TRUE, TRUE) %==% '')
  # HTML form uses class="..."
  (header_class(FALSE, FALSE, FALSE) %==% ' class="unlisted unnumbered"')
  (header_class(FALSE, TRUE, FALSE) %==% ' class="unlisted"')
})

assert('github_link() extracts the repo URL from DESCRIPTION BugReports', {
  u = github_link(system.file(package = pkg))
  (has_match(u, '^https://github.com/[^/]+/[^/]+/$'))
  # a directory with no DESCRIPTION errors (read.dcf fails)
  (has_error(suppressWarnings(github_link(tempdir()))))
})

assert('github_file_url() links existing files to GitHub', {
  p = tempfile(); dir.create(p)
  on.exit(unlink(p, recursive = TRUE), add = TRUE)
  write_utf8('a', file.path(p, 'a.Rmd'))
  write_utf8('a', file.path(p, 'a.md'))
  (is.null(github_file_url(p, 'a.Rmd')))  # no DESCRIPTION
  writeLines(c('Package: foo', 'BugReports: https://github.com/u/foo/issues'),
    file.path(p, 'DESCRIPTION'))
  (github_file_url(p, 'a.Rmd', TRUE) %==%
    paste0('https://github.com/u/foo/edit/', gha_branch(), '/a.Rmd'))
  (github_file_url(p, 'a.Rmd') %==% 'https://github.com/u/foo/blob/HEAD/a.Rmd')
  (github_file_url(p, 'a.md') %==% 'https://github.com/u/foo/blob/HEAD/a.md?plain=1')
  # the cache is invalidated when DESCRIPTION is modified
  Sys.sleep(1.1)
  writeLines(c('Package: foo', 'BugReports: https://github.com/v/foo/issues'),
    file.path(p, 'DESCRIPTION'))
  (github_file_url(p, 'a.Rmd') %==% 'https://github.com/v/foo/blob/HEAD/a.Rmd')
  (is.null(github_file_url(p, 'b.Rmd')))  # file does not exist
})

assert('gha_branch() reads the branch from GitHub Actions variables', {
  v = c('GITHUB_HEAD_REF', 'GITHUB_REF_TYPE', 'GITHUB_REF_NAME')
  old = set_envvar(set_names(rep('', 3), v)); on.exit(set_envvar(old), add = TRUE)
  (gha_branch() %==% 'main')
  set_envvar(c(GITHUB_REF_TYPE = 'branch', GITHUB_REF_NAME = 'dev'))
  (gha_branch() %==% 'dev')
  set_envvar(c(GITHUB_HEAD_REF = 'feature'))
  (gha_branch() %==% 'feature')
})

assert('pkg_examples() links sources to GitHub when possible', {
  p = tempfile(); d = file.path(p, 'examples')
  dir.create(d, recursive = TRUE)
  on.exit(unlink(p, recursive = TRUE), add = TRUE)
  write_utf8('x', file.path(d, '001-hi.Rmd'))
  writeLines(c('Package: foo', 'BugReports: https://github.com/u/foo/issues'),
    file.path(p, 'DESCRIPTION'))
  x = in_dir(tempdir(), pkg_examples(p))
  (has_match(x, '(https://github.com/u/foo/blob/HEAD/examples/001-hi.Rmd)'))
})

assert('edit_page_url() finds the source of a site page in the package', {
  p = tempfile(); d = file.path(p, 'site')
  dir.create(file.path(p, 'examples'), recursive = TRUE); dir.create(d)
  on.exit(unlink(p, recursive = TRUE), add = TRUE)
  writeLines(c('Package: foo', 'BugReports: https://github.com/u/foo/issues'),
    file.path(p, 'DESCRIPTION'))
  write_utf8('x', file.path(p, 'examples', 'a.Rmd'))
  # off Linux, the page in the site dir must exist, or normalize_path() can't
  # resolve symlinks/short names the same way as for the root
  if (!xfun::is_linux()) {
    dir.create(file.path(d, 'examples'))
    write_utf8('x', file.path(d, 'examples', 'a.Rmd'))
  }
  vars = set_envvar(c(R_LITEDOWN_PKG = p)); on.exit(set_envvar(vars), add = TRUE)
  (edit_page_url(file.path(d, 'examples/a.Rmd'), d) %==%
    paste0('https://github.com/u/foo/edit/', gha_branch(), '/examples/a.Rmd'))
  (is.null(edit_page_url(file.path(d, 'index.Rmd'), d)))
})

assert('pkg_authors() falls back to the Author field with no Authors@R', {
  (pkg_authors(list(Author = 'Jane Doe')) %==% 'Jane Doe')
})

assert('pkg_authors() formats Authors@R with roles, URLs, and ORCID links', {
  orcid = '0000-0003-0645-5666'
  desc = list('Authors@R' = sprintf(paste0(
    'person("Jane", "Doe", role = c("aut", "cre"), ',
    'comment = c(ORCID = "%s", URL = "https://example.org"))'
  ), orcid))
  a = pkg_authors(desc)
  (has_match(a, 'Jane Doe'))
  (has_match(a, 'https://example.org'))       # name linked to URL
  (has_match(a, paste0('orcid.org/', orcid)))  # ORCID badge
  (has_match(a, '\\[aut, cre\\]'))             # roles shown
  # role filtering: request only 'cre' keeps the person; 'ctb' drops them
  (length(pkg_authors(desc, role = 'cre')) == 1L)
  (length(pkg_authors(desc, role = 'ctb')) == 0L)
  # extra = FALSE drops roles/ORCID
  (has_match(pkg_authors(desc, extra = FALSE), !'orcid'))
})

assert('tweak_citation() fills in a missing year', {
  x = tweak_citation(suppressWarnings(citation(pkg)))
  (!is.null(unclass(x)[[1]]$year))
})

if (has_news) assert('detect_news() finds NEWS.md via the package path or installed package', {
  # installed package: falls back to system.file()
  p = detect_news(pkg)
  (is.character(p))
  (basename(p) %==% 'NEWS.md')
})

if (has_rd) assert('Rd_aliases() extracts \\alias entries from an Rd object', {
  db = tools::Rd_db(pkg)
  nm = names(db)[1]
  al = Rd_aliases(db[[nm]])
  (is.character(al))
  (length(al) >= 1L)
})

assert('pkg_desc() renders package metadata as an HTML table or definition list', {
  tab = pkg_desc(pkg, 'table')
  (has_match(tab, I('<table class="desc-table"')))
  (has_match(tab, 'Version'))
  # single quotes in Title/Description are stripped (sans_sq)
  dl = pkg_desc(pkg, 'dl')
  (has_match(dl, '<dl'))
  (has_match(dl, I('<dt>Version</dt>')))
})

assert('pkg_desc(type = "dl") hides non-author contributors in <details>', {
  d = tempfile(); dir_create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ctb = sprintf('person("C%d", "X", role = "ctb")', 1:6)
  writeLines(c('Package: foo', 'Version: 1.0', 'Title: T', 'Description: D.',
    sprintf('Authors@R: c(person("A", "B", role = "aut"), %s)', paste(ctb, collapse = ', '))
  ), file.path(d, 'DESCRIPTION'))
  res = pkg_desc(structure('foo', path = d), 'dl')
  (has_match(res, '<details><summary>Other contributors</summary>C1 X'))
  (has_match(res, 'C6 X'))
  # authors are not repeated in the details
  (length(gregexpr('A B', paste(res, collapse = ''))[[1]]) %==% 1L)
})

assert('pkg_desc(type = "dl") generates a compact sidebar', {
  dl = pkg_desc(pkg, 'dl')
  (has_match(dl, !I('<dt>Description</dt>')))
  (has_match(dl, !'<dt>(URL|BugReports|Suggests)</dt>'))
  (has_match(dl, I('<dt>Links</dt>')))
  (has_match(dl, I('>Report a bug</a>')))
  # wrapped in a sidebar Div
  (dl[1] %==% '::: {.side .side-right}')
  (':::' %in% dl)
})

assert('side_links() labels URLs by host and appends the bug tracker', {
  (side_links(NA, NA) %==% NULL)
  x = side_links(
    'https://github.com/a/b, https://example.org/pkg/', 'https://github.com/a/b/issues'
  )
  (side_links('https://dev.azure.com/o/p/_git/r', NA) %==%
    '[Browse source code](https://dev.azure.com/o/p/_git/r)')
  (x %==% paste0(
    '[Browse source code](https://github.com/a/b)\\\n',
    '[example.org](https://example.org/pkg/)\\\n',
    '[Report a bug](https://github.com/a/b/issues)'
  ))
})

assert('pkg_citation() returns text and BibTeX citations', {
  ci = suppressWarnings(pkg_citation(pkg))
  (length(ci) > 0L)
  # a fenced ``` latex block holds the BibTeX entry
  (has_match(ci, I('``` latex')))
  (has_match(ci, '@Manual|@Misc|@Article'))
})

if (has_news) assert('pkg_news() returns news entries with lowered heading levels', {
  n = suppressWarnings(pkg_news(pkg, recent = 1))
  (length(n) > 0L)
  # NEWS.md top-level '# ' headings are lowered to '## '
  (has_match(n, '(?m)^## '))
})

assert('pkg_news() links issues and users right after a parenthesis', {
  d = tempfile(); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  writeLines(
    'BugReports: https://github.com/a/b/issues', file.path(d, 'DESCRIPTION')
  )
  writeLines(
    c('# CHANGES IN x VERSION 1.0', '', '- Fix (#1, #2) by (@u).'),
    file.path(d, 'NEWS.md')
  )
  n = unclass(pkg_news('x', file.path(d, 'NEWS.md')))[3]
  (n %==% paste0(
    '- Fix ([#1](https://github.com/a/b/issues/1), ',
    '[#2](https://github.com/a/b/issues/2)) by ([@u](https://github.com/u)).'
  ))
})

if (has_rd) assert('pkg_manual() renders all man pages with section ids and a TOC', {
  m = pkg_manual(pkg, toc = TRUE, number_sections = FALSE, examples = FALSE)
  (length(m) > 0L)
  # each man page heading carries an id of the form sec:man-<topic>
  (has_match(m, 'id="sec:man-'))
  # the alias TOC links back to those sections
  (has_match(m, 'href="#sec:man-'))
  # the default index is also in a callout
  (has_match(m, I('{.callout-tip data-legend="Index"}')))
  # Links within the manual retain underscores, matching the section IDs.
  (has_match(m, I('id="sec:man-markdown_options"')))
  pg = grep('^<h2 id="sec:man-mark"', m, value = TRUE)
  (has_match(pg, I('href="#sec:man-markdown_options"')))
  (has_match(m, !I('href="#sec:man-markdown-options"')))
  # all tables get the class desc-table (once)
  (has_match(one_string(m), '<table[^>]* class="desc-table[ "]'))
  (has_match(one_string(m), !'<table(?![^>]*desc-table)'))
})

assert('group_items() assigns items to groups with wildcards and an Other group', {
  keys = list(c('a_x', 'a'), c('q', 'b'), 'b_z', 'misc')
  groups = list(
    list(title = 'A', desc = 'd', contents = 'a_*'),
    list(title = 'Z', contents = 'nothing'),
    list(title = 'B', contents = c('b_z', 'b'))
  )
  # contents that match no item are an error
  (has_error(group_items(keys, groups), 'nothing'))
  groups[[2]] = NULL
  g = group_items(keys, groups)
  (sapply(g, `[[`, 'title') %==% c('A', 'B', 'Other'))
  (g[[1]]$i %==% 1L)
  (g[[2]]$i %==% c(2L, 3L))  # matches B via the second key
  (g[[3]]$i %==% 4L)
  # skipped items are included only when matched by a group
  g = group_items(keys, groups, skip = c(FALSE, FALSE, TRUE, TRUE))
  (g[[2]]$i %==% c(2L, 3L))
  (length(g) %==% 2L)  # item 4 is skipped, so no Other group
})

if (has_rd) assert('pkg_manual() groups help pages when groups are given', {
  m = pkg_manual(
    pkg, examples = FALSE,
    groups = list(list(title = 'First', desc = 'My desc', contents = 'pkg_*'))
  )
  (has_match(m, '<h3 class="unnumbered unlisted">First</h3>'))
  (has_match(m, '<h3 class="unnumbered unlisted">Other</h3>'))
  (has_match(m, !'<kbd>'))
  (has_match(m, '<p>My desc</p>'))
  (has_match(m, I('::: {.callout-tip data-legend="Index"}')))
  (has_match(m, 'callout[.](min[.])?css'))
  # the help pages must still follow the index
  (has_match(m, '<h2 id="sec:man-'))
})

if (has_rd) assert('pkg_manual() builds the index or a single page of a topic', {
  idx = pkg_manual(pkg, examples = FALSE, full = FALSE)
  # the index links to the pages and has no help page content
  # one bullet per help page, listing all of its aliases (taken from the Rd files)
  db = tools::Rd_db(pkg)
  al = lapply(db, Rd_aliases)
  b = grep('^- \\[', idx, value = TRUE)
  tg = sub('^- \\[.*\\]\\((manual/[^)]*)\\).*$', '\\1', b)
  (!anyDuplicated(tg))
  (all(vapply(names(al), function(f) {
    x = b[tg == paste0('manual/', manual_file(f), '.html')]
    length(x) == 0 || all(vapply(al[[f]], function(a) {
      has_match(x, I(paste0('`', a)))
    }, TRUE))
  }, TRUE)))
  # group headings of the index are normal sections
  ig = pkg_manual(pkg, examples = FALSE, full = FALSE, groups = list(
    list(title = 'First', contents = 'mark')
  ))
  (has_match(ig, I('<h2>First</h2>')))
  (has_match(ig, !I('unlisted')))
  (has_match(idx, !'<h2'))
  pg = pkg_manual(pkg, examples = FALSE, topic = 'mark')
  # the Rd title becomes the page title, and h3 sections are raised to h2
  (has_match(pg, !I('sec:man-mark')))
  (has_match(pg, I('<h2 class="unnumbered">Description</h2>')))
  # HTML in the Rd title is kept (as is) in the page title
  gc = pkg_manual(pkg, examples = FALSE, full = FALSE, topic = 'get_context')
  (has_match(attr(gc, 'title'), I('<code>fuse()</code>')))
  (has_match(pg, !I('<h3')))
  (has_match(pg, !I('All help pages')))
  (has_match(idx, !I('callout-tip')))
  # links to other pages are in the same dir
  (has_match(pg, I('href="markdown-options.html"')))
  (has_error(pkg_manual(pkg, examples = FALSE, topic = 'nonexistent'), 'nonexistent'))
  # a single page by default outside pkg_site(); inside, a site can opt out
  (manual_full())
  v = set_envvar(c(R_LITEDOWN_PKG = tempdir()))
  on.exit(set_envvar(v), add = TRUE)
  (!manual_full())
  # one md file per page, in manual/
  d = tempfile(); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  fs = in_dir(d, write_manual(pkg, examples = FALSE, groups = NULL))
  (file_exists(file.path(d, 'manual/mark.md')))
  (file.path('manual', 'mark.md') %in% fs)
  # the title is the \\title{} of the Rd file
  tt = unlist(lapply(tools::Rd_db(pkg)[['mark.Rd']], function(e) {
    if (identical(attr(e, 'Rd_tag'), '\\title')) as.character(e)
  }))
  (grep('^title: ', read_utf8(file.path(d, 'manual/mark.md')), value = TRUE) %==%
    paste0('title: "', tt, '"'))
})

if (has_rd) assert('write_function_index() maps function names to help page URLs', {
  d = tempfile(); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  idx = function() in_dir(d, write_function_index(pkg, groups = NULL))
  idx()
  (has_match(read_utf8(file.path(d, function_index)), I(sprintf('"package": "%s"', pkg))))
  (has_match(read_utf8(file.path(d, function_index)), I('"mark": "manual.html#sec:man-mark"')))
  v = set_envvar(c(R_LITEDOWN_PKG = tempdir()))
  on.exit(set_envvar(v), add = TRUE)
  idx()
  (has_match(read_utf8(file.path(d, function_index)), I('"mark": "manual/mark.html"')))
})

if (has_rd) assert('pkg_manual() retains dots in help topics until URL normalization', {
  pg = pkg_manual('utils', examples = FALSE, topic = 'read.table')
  (has_match(pg, I('href="write-table.html"')))
  (has_match(pg, !I('href="write.html"')))
})

vp = Find(function(p) nzchar(system.file(package = p)), c('knitr', 'rmarkdown'))
if (!is.null(vp) && nrow(tools::getVignetteInfo(vp)))
  assert('pkg_articles() lists vignettes, optionally in groups', {
    d = tempfile(); dir.create(d)
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    x = in_dir(d, pkg_articles(vp))
    (has_match(x, '(?m)^- \\['))
    x = in_dir(d, pkg_articles(vp, groups = list(list(title = 'G', desc = 'dd', contents = '*'))))
    (x[1] %==% '## G\n')
    (x[2] %==% 'dd')
    (has_match(x, !'## Other'))
  })

assert('articles are found in vignettes/, vignettes/articles/, and articles/', {
  d = tempfile(); on.exit(unlink(d, recursive = TRUE), add = TRUE)
  for (i in c('vignettes/articles', 'articles'))
    dir.create(file.path(d, i), recursive = TRUE)
  w = function(f, ...) writeLines(c(...), file.path(d, f))
  w('vignettes/a.Rmd', '%\\VignetteEngine{litedown::vignette}')
  w('vignettes/b.Rmd', '%\\VignetteEngine{knitr::rmarkdown}')
  w('vignettes/articles/c.Rmd', '---', 'title: Article C', '---')
  w('vignettes/articles/a.Rmd', 'dup')
  w('articles/d.md', 'D'); w('articles/README.md', 'x')
  w('articles/_child.Rmd', 'child'); w('articles/img.png', 'img')
  fs = article_sources(d)
  (sort(fs) %==% c('articles/d.md', 'vignettes/a.Rmd', 'vignettes/articles/c.Rmd'))
  d2 = tempfile(); dir.create(d2); on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  in_dir(d2, {
    copy_articles(d, fs)
    # every article source is copied, and the README is not
    (file.exists(file.path('articles', basename(fs))))
    (!file.exists('articles/README.md'))
    x = pkg_articles(structure('base', path = d), groups = NULL)
    (has_match(x, I('[Article C](articles/c.html)')))
    (has_match(x, I('[d](articles/d.html)')))
    unlink('articles', recursive = TRUE)
  })
})

assert('pkg_articles() reports packages without vignettes', {
  (pkg_articles('base') %==% 'This package has no vignettes.')
})

assert('site_groups() reads groups from the site field of _litedown.yml', {
  d = tempfile(); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines(c(
    'site:', '  manual:', '    A: [x, "y*"]', '    B:', '      desc: dd',
    '      contents: [z]'
  ), file.path(d, '_litedown.yml'))
  g = in_dir(d, site_groups('manual'))
  (g[[1]] %==% list(title = 'A', contents = c('x', 'y*')))
  (g[[2]] %==% list(title = 'B', desc = 'dd', contents = 'z'))
  (is.null(in_dir(d, site_groups('articles'))))
  (is.null(in_dir(tempdir(), site_groups('manual'))))
})

assert('side_links() drops the URL of the package site', {
  u = 'https://a.github.io/pkg/, https://github.com/a/pkg'
  x = side_links(u, 'https://github.com/a/pkg/issues', 'pkg')
  (has_match(x, !'github.io'))
  (has_match(x, 'Browse source code'))
  # the site URL can be set in _litedown.yml
  d = tempfile(); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines(c('site:', '  url: https://pkg.example.org/'), file.path(d, '_litedown.yml'))
  x = in_dir(d, side_links('https://pkg.example.org, https://github.com/a/pkg', NA, 'pkg'))
  (has_match(x, !'example.org'))
  (has_match(x, 'Browse source code'))
})

assert('site_cleanup() removes the template sources but not assets or your files', {
  d = tempfile(); p = tempfile()
  dir_create(file.path(p, 'vignettes'))
  writeLines('Package: foo', file.path(p, 'DESCRIPTION'))
  on.exit(unlink(c(d, p), recursive = TRUE), add = TRUE)
  dir_create(d)
  write_utf8('custom', file.path(d, 'index.Rmd'))
  copied = site_skeleton(d, p)
  (!('index.Rmd' %in% copied))  # it was not copied from the template
  (all(c('manual.Rmd', '_litedown.yml', 'playground/index.html') %in% copied))
  site_cleanup(d, copied)
  fs = list.files(d, recursive = TRUE)
  (!any(c('manual.Rmd', '_litedown.yml', '_footer.md') %in% fs))
  ('index.Rmd' %in% fs)  # your own file stays
  ('playground/index.html' %in% fs)  # assets stay
})

assert('site_exclude() reads the pages to exclude from _litedown.yml', {
  d = tempfile(); p = tempfile()
  dir_create(file.path(p, 'vignettes'))
  writeLines('Package: foo', file.path(p, 'DESCRIPTION'))
  on.exit(unlink(c(d, p), recursive = TRUE), add = TRUE)
  dir_create(d)
  (site_exclude(d) %==% 'code.Rmd')  # default
  cfg = file.path(d, '_litedown.yml')
  writeLines(c('site:', '  exclude: [code.Rmd, index.Rmd]'), cfg)
  (site_exclude(d) %==% c('code.Rmd', 'index.Rmd'))
  site_skeleton(d, p)
  (!any(c('code.Rmd', 'index.Rmd') %in% list.files(d)))
  (file_exists(file.path(d, 'manual.Rmd')))
  # NA means to exclude nothing
  writeLines(c('site:', '  exclude: NA'), cfg)
  (length(site_exclude(d)) %==% 0L)
  site_skeleton(d, p)
  (file_exists(file.path(d, 'code.Rmd')))
})

assert('pkg_examples() lists examples from the package root, not the working dir', {
  p = tempfile(); d = file.path(p, 'examples')
  dir.create(d, recursive = TRUE)
  on.exit(unlink(p, recursive = TRUE), add = TRUE)
  write_utf8(c('---', 'title: Hello', '---'), file.path(d, '001-hi.Rmd'))
  x = in_dir(tempdir(), pkg_examples(p))
  (length(x) > 0L)
  (has_match(x, I('001\\. [Hello](')))
  (has_match(x, I('.box')))
  (has_match(x, I('001-hi.html)')))
  # the boxes are in a container
  (has_match(x, I('{.boxes}')))
  x = pkg_examples(p, 'nope')
  (has_match(x, I("'nope/'")))
})

assert('pkg_examples() puts examples in groups', {
  p = tempfile(); d = file.path(p, 'examples')
  dir.create(d, recursive = TRUE)
  on.exit(unlink(p, recursive = TRUE), add = TRUE)
  write_utf8(c('---', 'title: Hello', '---'), file.path(d, '001-hi.Rmd'))
  write_utf8(c('---', 'title: Plots', '---'), file.path(d, '002-plot.Rmd'))
  write_utf8(c('---', 'title: Misc', '---'), file.path(d, '003-misc.Rmd'))
  groups = list(
    list(title = 'First', desc = 'My desc', contents = '001*'),
    list(title = 'Graphics', contents = 'Plots')  # matches the title
  )
  x = in_dir(tempdir(), pkg_examples(p, groups = groups))
  i = grep('^## ', x)
  (x[i] %==% c('## First\n', '## Graphics\n', '## Other\n'))
  (any(x == 'My desc'))
  # each group has its own container
  (sum(grepl('{.boxes}', x, fixed = TRUE)) %==% 3L)
  # each example is in its group, in the order of the groups
  (grep('001-hi.html)', x, fixed = TRUE) < i[2])
  (all(grep('002-plot.html)', x, fixed = TRUE) %in% (i[2]:(i[3] - 1))))
  (all(grep('003-misc.html)', x, fixed = TRUE) > i[3]))
  (has_error(pkg_examples(p, groups = list(list(title = 'X', contents = 'nope*')))))
})

assert('pkg_site() requires the package to be installed', {
  (has_error(pkg_site('an-uninstalled-package')))
})

if (has_rd && system.file('site', package = pkg) != '')
  assert('pkg_site() embeds the full manual in its book', {
    d = tempfile()
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    dir_create(file.path(d, 'book'))
    dir_create(s <- file.path(d, 'site'))
    file.copy(system.file('DESCRIPTION', package = pkg), d)
    write_utf8(c(
      'site:', '  full_manual: true',
      '  exclude: [index.Rmd, manual.Rmd, code.Rmd, news.Rmd, articles.Rmd, examples.Rmd]'
    ), file.path(s, '_litedown.yml'))
    write_utf8('# Site', file.path(s, 'index.md'))
    write_utf8(c(
      'book:', '  chapter_after: ""',  # the `book` field marks a project
      'output:', '  html:', '    options:', '      embed_resources: false'
    ), file.path(d, 'book/_litedown.yml'))
    write_utf8(c(
      '# Book', '', '```{r, echo=FALSE}',
      'litedown::pkg_manual("litedown", examples = FALSE, groups = list(',
      '  list(title = "Context", contents = "get_context")))', '```'
    ), file.path(d, 'book/index.Rmd'))
    pkg_site(structure(pkg, path = d), output = s)
    h = read_utf8(file.path(s, 'book/index.html'))
    (has_match(h, I('id="sec:man-get_context"')))
    (has_match(h, !I('href="manual/get-context.html"')))
  })

if (has_rd && system.file('site', package = pkg) != '')
  assert('pkg_site() run from the package root builds a book under site/', {
    d = tempfile()
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    dir_create(s <- file.path(d, 'site', 'book'))
    s = dirname(s)
    file.copy(system.file('DESCRIPTION', package = pkg), d)
    write_utf8(c(
      'site:', '  exclude: [manual.Rmd, code.Rmd, news.Rmd, articles.Rmd, examples.Rmd]'
    ), file.path(s, '_litedown.yml'))
    # a page whose code runs in the dir of the page
    write_utf8(c('# Site', '', '```{r}', 'file.exists("index.Rmd")', '```'), file.path(s, 'index.Rmd'))
    write_utf8(c(
      'book:', '  chapter_after: "Source: `$input$`"'
    ), file.path(s, 'book/_litedown.yml'))
    # YAML makes the book a full HTML page
    write_utf8(c('---', 'title: Book', '---', '', '# Book'), file.path(s, 'book/index.md'))
    res = in_dir(d, pkg_site(structure(pkg, path = d), output = 'site'))
    (has_match(read_utf8(file.path(s, 'index.html')), I('[1] TRUE')))
    (has_match(read_utf8(file.path(s, 'book/index.html')), I('<code>site/book/index.md</code>')))
    (file_exists(file.path(d, res)))
    # the book links function calls via the index of the parent site
    (file_exists(file.path(s, 'function-index.json')))
    (has_match(read_utf8(file.path(s, 'book/index.html')), I(
      '<meta name="function-index" content="../function-index.json">'
    )))
  })

# the site template is under inst/, which may not be installed for tests
if (system.file('site', package = pkg) != '')
  assert('site_skeleton() copies the site template and deletes pages that do not apply', {
    d = tempfile(); p = tempfile()
    dir_create(file.path(p, 'vignettes'))
    writeLines('Package: foo', file.path(p, 'DESCRIPTION'))
    site_skeleton(d, p)
    fs = list.files(d)
    ('index.Rmd' %in% fs)
    # vignettes/ exists, so articles.Rmd is kept
    ('articles.Rmd' %in% fs)
    # no NEWS.md/inst/NEWS.Rd and no examples/ -> the pages are deleted
    (!('news.Rmd' %in% fs))
    (!('examples.Rmd' %in% fs))
    # files that already exist in the site dir are not overwritten
    write_utf8('custom', f <- file.path(d, 'index.Rmd'))
    site_skeleton(d, p)
    (read_utf8(f) %==% 'custom')
    (!file_exists(file.path(d, 'code.Rmd')))
    unlink(c(d, p), recursive = TRUE)
  })

assert('site_footer() substitutes authors and version', {
  d = tempfile(); dir_create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines(c('Package: foo', 'Authors@R: person("A", "B", role = "aut")'), file.path(d, 'DESCRIPTION'))
  write_utf8('$authors$ v$version$ $edit$', file.path(d, '_footer.md'))
  f = file.path(d, '_footer.md')
  site_footer(f, d)
  (has_match(read_utf8(f), '^A B v[0-9.]+ [$]edit[$]$'))
})

assert('github_link() uses the env var set by pkg_site() for the site package', {
  d = tempfile(); dir_create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  vars = xfun::set_envvar(c(R_LITEDOWN_PKG = d, R_LITEDOWN_GITHUB = 'https://github.com/a/b/'))
  on.exit(xfun::set_envvar(vars), add = TRUE)
  (github_link(d) %==% 'https://github.com/a/b/')  # no DESCRIPTION needed
})

assert('run_examples() renders output of external record_print() methods', {
  # a class like lt::lt(), whose print() only has side effects (e.g., a viewer)
  genv = globalenv()
  # methods must live outside litedown (testit evaluates code in its namespace)
  def = function(name, f) assign(name, `environment<-`(f, genv), genv)
  def('record_print.ext_tbl', function(x, ...)
    xfun::new_record('<b>hi</b>', 'asis'))
  def('print.ext_tbl', function(x, ...) invisible(x))
  on.exit(rm(
    list = c('record_print.ext_tbl', 'print.ext_tbl'), envir = genv
  ), add = TRUE)
  html = paste0(
    '<h3>Examples</h3><pre><code>x = structure(1, class = "ext_tbl")\n',
    'print(x)\nprint(1:2)\nx</code></pre>'
  )
  res = run_examples(html, list(print = example_print, dev.path = 'tmp/'), 'a')
  # explicit print() and auto-print both give HTML, unescaped
  (length(gregexpr('<b>hi</b>', res, fixed = TRUE)[[1]]) %==% 2L)
  # other values are still printed as text
  (has_match(res, I('#> [1] 1 2')))
  # only methods from packages other than xfun and litedown count
  (has_ext_print(structure(1, class = 'ext_tbl')))
  (!has_ext_print(data.frame()))
})
