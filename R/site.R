#' Fuse R Markdown documents individually under a directory
#'
#' Run [fuse()] on R Markdown documents individually to generate a website.
#'
#' If a directory contains a config file `_litedown.yml`, which has a YAML field
#' `site`, the directory will be recognized as a site root directory. The YAML
#' field `output` will be applied to all R Markdown files (an individual R
#' Markdown file can provide its own `output` field in YAML to override the
#' global config). For example:
#'
#' ```yaml
#' ---
#' site:
#'   rebuild: "outdated"
#'   pattern: "[.]R?md$"
#' output:
#'   html:
#'     meta:
#'       css: ["@default"]
#'       include_before: "[Home](/) [About](/about.html)"
#'       include_after: "&copy; 2024 | [Edit]($input$)"
#' ---
#' ```
#'
#' The option `rebuild` determines whether to rebuild `.Rmd` files. Possible
#' values are:
#'
#' - `newfile`: Build an input file if it does not have a `.html` output file.
#'
#' - `outdated`: Rebuild an input file if the modification time of its `.html`
#' output file is older than the input or the config file `_litedown.yml`.
#'
#' A subdirectory that has its own `_litedown.yml` with a `site` or `book` field
#' is a project on its own: it is built in a new R session via [fuse_site()] or
#' [fuse_book()] (following the same `rebuild` rule, based on the newest input
#' file of the project), instead of its files being built as pages of the
#' parent site.
#'
#' If the project root contains an `.Rprofile`, it is sourced in the new R
#' session before rendering each `.Rmd` file. Relative paths in the profile
#' are resolved from the project root. R may also source a profile at session
#' startup, so the project profile can be run more than once.
#' @param input The root directory of the site, or a vector of input file paths.
#' @param quiet Whether to show the progress bar or skipped input files.
#' @return Output file paths (invisibly).
#' @examples
#' # create a minimal book example in the temp dir
#' d = tempfile()
#' litedown:::proj_skeleton(d, "site")
#' fuse_site(d)
#' if (interactive()) browseURL(file.path(d, "index.html"))
#' # clean up
#' if (xfun::is_R_CMD_check()) unlink(d, recursive = TRUE)
#' @export
fuse_site = function(input = '.', quiet = FALSE) {
  info = NULL; preview = FALSE
  inputs = if (length(input) == 1 && dir.exists(input)) {
    info = proj_info('', input)
    find_input(input, TRUE, info$yaml[['site']][['pattern']])
  } else {
    info = proj_info(input[1])
    preview = is_roaming() && length(input) == 1
    input
  }
  root = info$root
  prof_root = proj_root(input, root)
  output = input_output(inputs)
  cfg = merge_list(list(rebuild = 'outdated'), info$yaml[['site']])
  b = cfg[['rebuild']]
  if (b == 'outdated') b = 0
  # a config change affects all pages
  deps = if (!is.na(root)) file.path(root, '_litedown.yml')
  i = if (is.numeric(b)) filter_outdated(inputs, output, b, deps) else {
    if (b == 'newfile') !file_exists(output) else TRUE
  }
  # build projects first so that their index.html can be in the nav menu
  d = dir.exists(inputs)
  if (!quiet) {
    p = progress_bar(inputs)
    on.exit(p$clear(), add = TRUE)
  }
  skipped = which(!i)
  projects = which(i & d)
  files = which(i & !d)
  if (!quiet) for (j in skipped) p$skip(inputs[j])
  for (j in seq_along(projects)) {
    x = inputs[projects[j]]
    if (!quiet) p$update(length(skipped) + j, length(inputs), x)
    build_proj(x, root)
    if (!quiet) p$clear()
  }
  i = i & !d
  opts = yaml_field(info$yaml, 'html', c('meta', 'options'))
  opts[['meta']] = merge_meta(list(
    css = c(site_css, '@site'), js = c(site_js, '@nav-highlight'),
    include_before = nav_menu(info), include_after = format(Sys.Date(), '&copy; %Y')
  ), opts[['meta']])
  opts[['options']] = merge_list(
    list(embed_resources = FALSE, toc = TRUE), opts[['options']]
  )
  standalone = cfg[['standalone']]
  out = lapply(seq_along(files), function(j) {
    x = inputs[files[j]]
    if (!quiet) {
      p$update(length(skipped) + length(projects) + j, length(inputs), x)
      on.exit(p$clear(), add = TRUE)
    }
    paths = c(basename(x), if (!is.na(root)) relative_path(x, root))
    alone = length(standalone) && any(vapply(
      standalone, function(p) any(grepl(glob2rx(p), paths)), logical(1)
    ))
    res = if (grepl('[.]md$', x)) {
      if (!alone) {
        opts = set_site_options(opts, x, root, giscus = cfg[['giscus']])
        on.exit(options(opts), add = TRUE)
      }
      mark(x, full_output)
    } else {
      Rscript_call(
        function(x, opts, set, root, flag, output, giscus, prof_root, f) {
          if (!is.null(opts)) set(
            opts, x, root, list(litedown.roaming = flag), giscus
          )
          f(x, output, globalenv(), prof_root)
        },
        list(x, if (!alone) opts, set_site_options,
          root, is_roaming(), full_output, cfg[['giscus']], prof_root, fuse_proj),
        fail = paste('Failed to run litedown::fuse() on', x)
      )
    }
    # resolve / to relative paths
    if (!is.na(info$root)) {
      up = relative_path(info$root, dirname(x))
      if (up == '.') up = ''
      res = match_replace(res, ' (href|src)(=")/', function(z) {
        gsub('/$', up, z)
      })
    }
    if (preview) res else write_utf8(res, with_ext(x, '.html'))
  })
  if (preview) {
    if (i) out[[1]] else xfun::file_string(output)
  } else invisible(output)
}

# build a project (book or site) in a subdir in a new R session, which should
# behave as a standalone project (e.g., not as part of a package site)
build_proj = function(x, root) {
  type = proj_info('', x)$type
  fl = if (!is.na(root)) function_links(root, sub('^[.]/?$', '', relative_path(root, x)))
  Rscript_call(function(x, type, fl, p) {
    Sys.unsetenv('R_LITEDOWN_PKG')
    # link function calls in code to help pages if the parent site has them
    if (!is.null(fl)) options(litedown.html.meta = list(
      header_includes = fl$meta, js = set_names(fl$js, p)
    ))
    f = asNamespace('litedown')[[paste0('fuse_', type)]]
    f(x, envir = globalenv())
  }, list(x, type, fl, lib_priority + 10),
  fail = paste0('Failed to run litedown::fuse_', type, '() on ', x))
}

# common css/js for sites/books
site_css = c('@default', '@article', '@copy-button', '@heading-anchor', '@pages')
site_js = c('@sidenotes', '@toc-highlight', '@copy-button', '@heading-anchor', '@pages')

# set global options litedown.html.[meta|options] read from _litedown.yml
set_site_options = function(opts, input, root, extra = NULL, giscus = NULL) {
  m = opts[['meta']]
  edit = edit_page_url(input, root) %||% ''
  for (i in c('include_before', 'include_after')) {
    if (!is.character(m[[i]])) next
    nav = i == 'include_before'
    tag = if (nav) 'nav' else 'footer'
    x = mark(I(one_string(m[[i]], test = c(dirname(input), root))))
    # the class lets CSS tell the site menu from other <nav>s such as the TOC
    x = sprintf('<%s%s>%s</%s>', tag, if (nav) ' class="site-nav"' else '', x, tag)
    m[[i]] = sub_vars(x, list(input = I(input), edit = I(edit)))
    # drop the edit link if the page has no source file on GitHub
    if (edit == '') m[[i]] = gsub(
      '(<p>)?<a href="" title="Edit this page">.*?</a>(?(1)</p>\n?)', '',
      m[[i]],
      perl = TRUE
    )
    # comments go before the footer, not inside it
    if (!nav) m[[i]] = paste0(giscus_html(giscus), m[[i]])
  }
  # root-relative css/js (e.g., /style.css) become relative to the page
  if (!is.na(root)) {
    up = relative_path(root, dirname(input))
    if (up == '.') up = ''
    for (i in c('css', 'js')) if (length(m[[i]])) {
      m[[i]] = sub('^/(?!/)', up, as_priority(m[[i]]), perl = TRUE)
    }
    # the script goes after the js of the highlighter (lib_priority)
    if (!is.null(fl <- function_links(root, up))) m = merge_meta(
      m, list(header_includes = fl$meta, js = set_names(fl$js, lib_priority + 10))
    )
  }
  opts[['meta']] = m
  options(c(set_names(opts, paste0('litedown.html.', names(opts))), extra))
}

# The <meta> (where the function-to-page map is, relative to a page that is
# `up` away from the site root) and the script that links function calls in code
# to their help pages; NULL if the site has no such map.
function_links = function(root, up) {
  if (!file_exists(file.path(root, function_index))) return()
  list(
    meta = sprintf('<meta name="function-index" content="%s%s">', up, function_index),
    js = '@link-functions'
  )
}

# giscus settings that differ from giscus's own defaults (documented in the book)
giscus_defaults = list(
  strict = 1, theme = 'preferred_color_scheme', loading = 'lazy'
)

# giscus comment section from `site: giscus` in _litedown.yml
giscus_html = function(cfg) {
  if (!is.list(cfg) || !length(cfg)) return()
  cfg = merge_list(giscus_defaults, cfg)
  attrs = sprintf(
    ' data-%s="%s"', names(dash_names(cfg)), html_escape(unlist(cfg), TRUE)
  )
  sprintf(paste0(
    '<section class="comments">\n',
    '<script src="https://giscus.app/client.js"%s crossorigin="anonymous" ',
    'async></script>\n</section>\n'
  ), paste(attrs, collapse = ''))
}

# GitHub URL for editing a page, if the page source also exists (at the same
# relative path) in the package of the site, e.g., an example under `examples/`
edit_page_url = function(input, root) {
  if (is.na(root) || is.null(pkg <- in_dir(root, detect_pkg(error = FALSE))))
    return()
  f = relative_path(input, root)
  # articles/ in the site may come from vignettes/, vignettes/articles/, etc.
  if (dirname(f) == 'articles') f = Find(
    function(a) basename(a) == basename(f), article_sources(attr(pkg, 'path')),
    nomatch = f
  )
  github_file_url(attr(pkg, 'path'), f, TRUE)
}

# `deps` are extra files that make all outputs outdated when they are modified
filter_outdated = function(x, x2, n, deps = NULL) {
  m1 = input_mtime(x); m2 = file.mtime(x2)
  if (length(deps)) m1 = pmax(m1, max(file.mtime(deps)), na.rm = TRUE)
  is.na(m2) | m1 - m2 > n
}

# build a nav menu from filenames under root directory; the fields `nav` and
# `nav_hide` under `site` customize the order, text, and visibility of items
nav_menu = function(info) {
  if (is.na(info$root)) return('[Home](/index.html)')
  root = sub('/+$', '', info$root)  # strip any trailing slash for reliable dirname() comparison
  site = info$yaml[['site']]
  # list all pages, since `inputs` may be a single file when previewing
  b = basename(find_input(root, FALSE, site[['pattern']]))
  # add subdirs with an index, except `doc/` (the R package vignette index)
  sub_dirs = list.dirs(root, recursive = FALSE)
  sub_dirs = unique(dirname(list.files(
    sub_dirs, '^index[.](html|Rmd)$', full.names = TRUE
  )))
  dnames = setdiff(basename(sub_dirs), 'doc')
  key = c(sans_ext(b), dnames)
  urls = c(
    if (is_roaming()) paste0(b, '?preview=2') else with_ext(b, '.html'),
    paste0(dnames, '/')
  )
  nav_link = function(text, i) sprintf('[%s](/%s)', text, urls[i])
  text = menu_name(c(ifelse(is_index(b), 'home', sans_ext(b)), dnames))
  links = nav_link(text, seq_along(key))
  # the package name and version replace the Home link of a package site
  if (!is.null(brand <- nav_brand(root))) {
    i = which(key == 'index')
    links[i] = sprintf(brand, paste0('/', urls[i]))
  }
  links = nav_arrange(links, key, nav_link, site[['nav']], site[['nav_hide']])
  c(links, nav_icons(root))
}

# reorder menu items by the names in `nav` (unlisted items follow in their
# default order), replace the text of an item if `nav` gives one, and drop items
# matching the patterns in `hide`
nav_arrange = function(links, key, link, nav, hide) {
  if (!length(nav) && !length(hide)) return(links)
  # a plain list of names only sets the order
  nms = if (is.null(names(nav))) as.character(unlist(nav)) else names(nav)
  text = if (is.null(names(nav))) rep('', length(nms)) else
    vapply(nav, function(x) paste(x, collapse = ''), '')
  pats = as.character(unlist(hide))
  hit = lapply(pats, function(p) grepl(glob2rx(p), key))
  bad = c(setdiff(nms, key), pats[lengths(lapply(hit, which)) == 0])
  if (length(bad)) stop(
    'No match for the following items in the nav menu: ',
    paste0('"', bad, '"', collapse = ', '), call. = FALSE
  )
  hidden = Reduce(`|`, hit, rep(FALSE, length(key)))
  if (any(i <- nms %in% key[hidden])) stop(
    'Items cannot be both in `nav` and `nav_hide`: ',
    paste0('"', nms[i], '"', collapse = ', '), call. = FALSE
  )
  i = match(nms, key)
  j = text != ''
  links[i[j]] = link(text[j], i[j])
  i = c(i, setdiff(seq_along(key), i))
  links[i[!hidden[i]]]
}

# link of the package name and version (`%s` is the URL), NULL if not a package
nav_brand = function(root = '.') {
  if (is.null(pkg <- in_dir(root, detect_pkg(error = FALSE)))) return()
  v = read_desc(pkg, 'Version')[[1]]
  sprintf('[%s](%%s){.brand} <small class="version">v%s</small>', pkg, v)
}

# Tools and icons at the right end of the menu: buttons supplied by optional
# scripts, an edit link (`$edit$` is set per page), and a GitHub icon if the site
# `root` belongs to a package with a repo.
nav_icons = function(root = '.') {
  c(
    '<span class="site-tools">',
    '<a href="$edit$" title="Edit this page"><svg width="24" height="24" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linejoin="round"><path d="m3 21 4-1L21 6l-3-3L4 17zM14 7l3 3"/></svg></a>',
    nav_github(root),
    '</span>'
  )
}

nav_github = function(root = '.') {
  if (is.null(pkg <- in_dir(root, detect_pkg(error = FALSE)))) return()
  if (!length(repo <- github_link(attr(pkg, 'path')))) return()
  paste0(
    '<a href="', repo,
    '" title="GitHub repository"><svg width="24" height="24" viewBox="0 0 16 16" fill="currentColor"><path d="M8 0a8 8 0 0 0-2.5 15.6v-2c-1.7.4-2.1-.6-2.1-.6-.3-.6-.7-.8-.7-.8-.5-.4 0-.4 0-.4.6 0 .9.6.9.6.5.8 1.3.6 1.9.4.1-.4.3-.7.4-.8C4.5 11.8 3 11.3 3 8.8c0-.7.3-1.3.7-1.8-.1-.2-.3-.9.1-1.8 0 0 .6-.2 1.8.7a6 6 0 0 1 4.8 0c1.2-.9 1.8-.7 1.8-.7.4.9.2 1.6.1 1.8.4.5.7 1.1.7 1.8 0 2.5-1.5 3-2.9 3.2.3.2.5.7.5 1.3v2.3A8 8 0 0 0 8 0"/></svg></a>'
  )
}

menu_name = function(x) {
  tools::toTitleCase(gsub('[-_]', ' ', x))
}

#' Fuse multiple R Markdown documents to a single output file
#'
#' This is a helper function to [fuse()] `.Rmd` files and convert all their
#' Markdown output to a single output file, which is similar to
#' `bookdown::render_book()`, but one major differences is that all HTML output
#' is written to one file, instead of one HTML file per chapter.
#'
#' If the output format needs to be customized, the settings should be written
#' in the config file `_litedown.yml`, e.g.,
#'
#' ```yaml
#' ---
#' output:
#'   html:
#'     options:
#'       toc:
#'         depth: 4
#'   latex:
#'     meta:
#'       documentclass: "book"
#' ```
#'
#' In addition, you can configure the book via the `book` field, e.g.,
#'
#' ```yaml
#' ---
#' book:
#'   new_session: true
#'   subdir: false
#'   pattern: "[.]R?md$"
#'   chapter_before: "Information before a chapter."
#'   chapter_after: "This chapter was generated from `$input$`."
#' ---
#' ```
#'
#' The option `new_session` specifies whether to render each input file in the
#' current R session or a separate new R session; `chapter_before` and
#' `chapter_after` specify text to be added to the beginning and end of each
#' file, respectively, which accepts some variables (e.g., `$input$` is the
#' current input file path).
#'
#' If the project root contains an `.Rprofile`, it is sourced before rendering
#' each `.Rmd` file, in `envir` or the new session's global environment when
#' `new_session` is true. Relative paths in the profile are resolved from the
#' project root. R may also source a profile at session startup, so the project
#' profile can be run more than once.
#' @inheritParams fuse
#' @param quiet Whether to show file-level progress.
#' @param input A directory or a vector of file paths. By default, all
#'   `.Rmd`/`.md` files under the current working directory are used as the
#'   input, except for filenames that start with `.` or `_` (e.g., `_foo.Rmd`),
#'   or `.md` files with the same base names as `.Rmd` files (e.g., `bar.md`
#'   will not be used if `bar.Rmd` exists). For a directory `input`, the file
#'   search will be recursive if `input` ends with a slash (i.e.,
#'   sub-directories will also be searched). If a file named `index.Rmd` or
#'   `index.md` exists, it will always be treated as the first input file. Input
#'   files can also be specified in the config file `_litedown.yml` (in the
#'   `input` field under `book`).
#' @return An output file path or the output content, depending on the `output`
#'   argument.
#' @examples
#' # create a minimal book example in the temp dir
#' d = tempfile()
#' litedown:::proj_skeleton(d, "book")
#' fuse_book(d)
#' if (interactive()) browseURL(file.path(d, "index.html"))
#' # clean up
#' if (xfun::is_R_CMD_check()) unlink(d, recursive = TRUE)
#' @export
fuse_book = function(
  input = '.', output = NULL, envir = parent.frame(), quiet = FALSE
) {
  # when input is c(dir, file1, file2, ...), we find book files under dir, but
  # only preview file1, file2, ...
  if (dir.exists(input[1])) {
    preview = input[-1]; input = input[1]
  } else preview = NULL

  root = proj_root(input)
  yaml = NULL
  # search for book files or read from config if input is a dir
  if (length(input) == 1 && dir.exists(input)) {
    yaml = yml_config(input)
    cfg = yaml[['book']]
    input = file.path(input, cfg[['input']]) %|%
      find_input(input, cfg[['subdir']] %||% grepl('/$', input), cfg[['pattern']])
  } else {
    # if input files are provided directly, read config from the dir of first file
    cfg = if (length(input)) {
      yaml = yml_config(dirname(input[1]))
      yaml[['book']]
    }
  }
  input = input[!dir.exists(input)]  # nested projects are not chapters
  if (length(input) == 0) stop('No input was provided or found.')
  input = sub('^[.]/+', '', input)  # clean up the leading ./ in paths

  full = is_output_full(output)
  format = detect_format(output, yaml)
  output = auto_output(input[1], output, format)
  cfg = merge_list(list(
    new_session = FALSE, chapter_before = '', chapter_after = "Source: `$input$`"
  ), cfg)

  # provide a simpler way to configure timing in YAML; only env vars are
  # inherited in new R sessions, so we attach the timing path to R_LITEDOWN_TIME
  if (is.character(p <- cfg$time)) {
    # treat relative path as a path relative to the first input's cache dir
    if (is_rel_path(p))
      p = file.path(paste0(sans_ext(normalize_path(input[1])), '__cache'), p)
    vars = set_envvar(c(R_LITEDOWN_TIME = p))
    on.exit(set_envvar(vars), add = TRUE)
    if (file_exists(p)) {
      # filter out data from input files that do not belong to the book
      d = readRDS(p)
      if (!all(i <- d$source %in% input)) {
        d = d[i, ]; saveRDS(d, p)
      }
    } else dir_create(dirname(p))
  }

  files = preview %|% input
  if (!quiet) {
    p = progress_bar(files)
    on.exit(p$clear(), add = TRUE)
  }
  res = lapply(seq_along(files), function(i) {
    x = files[i]
    if (!quiet) {
      p$update(i, length(files), x)
      on.exit(p$clear(), add = TRUE)
    }
    out = if (grepl('[.]md$', x)) read_utf8(x) else {
      fmt = paste0('markdown:', format)  # generate intermediate markdown output
      if (cfg$new_session) {
        Rscript_call(fuse_proj, list(x, fmt, globalenv(), root))
      } else {
        fuse_proj(x, fmt, envir, root)
      }
    }
    # remove YAML in the preview mode or for non-index chapters since we only need the body
    if (length(preview) || isFALSE(.env$current_index) || x != input[1])
      out = sans_yaml(out)

    if (format != 'html') return(out)
    # add input filenames to the end for HTML output and wrap each file in a div
    info = function(cls) c(
      sprintf('::: {.chapter-%s .side .side-right}', cls),
      sub_vars(cfg[[sprintf('chapter_%s', cls)]], list(input = I(x))), ':::'
    )
    # for the first input, the fenced Divs should be inserted after YAML
    h = if (length(preview) == 0 && x == input[1]) {
      out = split_lines(out)
      if (length(i <- xfun:::locate_yaml(out)) >= 2) {
        i = seq_len(i[2]); h = out[i]; out = out[-i]
        h
      }
    }
    c(
      h, sprintf('<article class="chapter" data-source="%s">', x), '',
      info('before'), '', out, '', info('after'), '', '</article>'
    )
  })
  tweak_options(format, yaml, list(
    body_tag = 'div', css = c(site_css, '@book'), js = site_js
  ), toc = length(preview) == 0)
  fuse_output(input[1], output, unlist(res), full)
}

proj_root = function(input, root = NULL) {
  d = if (length(input) == 1 && dir.exists(input)) input else dirname(input[1])
  if (is.null(root)) root = proj_info('', d)$root
  if (is.na(root)) d else root
}

fuse_proj = function(input, output, envir, root) {
  prof = file.path(root, '.Rprofile')
  if (file_exists(prof)) sys.source(prof, envir = envir, chdir = TRUE)
  fuse(input, output, envir = envir)
}

# read the config file _litedown.yml
yml_config = function(d) {
  if (file_exists(cfg <- file.path(d, '_litedown.yml'))) {
    yaml = xfun::taml_file(cfg)
    if (!is.null(yaml2 <- normalize_yaml(yaml))) yaml = yaml2
    yaml
  }
}

proj_skeleton = function(path, type = 'book') {
  dir_create(path)
  file.copy(list.files(pkg_file('rstudio', type), full.names = TRUE), path)
  invisible(path)
}

site_pattern = '[.][Rq]?md$'

# find input files under a directory
find_input = function(d, deep = grepl('/$', d), pattern = NULL) {
  if (!is.character(pattern)) pattern = site_pattern
  x = list.files(d, pattern, full.names = TRUE, recursive = deep)
  # exclude .* and _* files/dirs (test paths relative to d, so ancestor dirs
  # like GHA's `_temp` don't accidentally match)
  rel = if (deep) substr(x, nchar(d) + 2, nchar(x)) else basename(x)
  i = !grepl('(^|/)[_.]', rel)
  # files under a subdir that has its own _litedown.yml belong to that project,
  # which is returned as a dir instead (if it is a book or site)
  ps = if (deep) nested_projs(d)
  for (p in ps) i = i & !startsWith(rel, paste0(p, '/'))
  x = c(x[i], file.path(d, ps[vapply(ps, function(p) {
    !grepl('(^|/)[_.]', p) &&
      proj_info('', file.path(d, p))$type %in% c('book', 'site')
  }, logical(1))]))
  # exclude readme
  x = x[tolower(basename(sans_ext(x))) != 'readme']
  # for .md files, don't include them if they have .Rmd/.qmd files
  b = sans_ext(x); i = file_ext(x) == 'md'
  x = x[!i | !(b %in% sub('[.][Rq]md$', '', x))]
  x = reorder_input(x)
  x = sub('^[.]/+', '', x)
  x
}

# the outermost subdirs of d that contain _litedown.yml (relative paths)
nested_projs = function(d) {
  ds = dirname(list.files(d, '^_litedown[.]yml$', recursive = TRUE))
  ds = ds[ds != '.']
  ds[!vapply(ds, function(p) any(startsWith(p, paste0(setdiff(ds, p), '/'))), logical(1))]
}

# input files of a project dir (a book or site)
proj_files = function(d) {
  info = proj_info('', d)
  cfg = info$yaml[[info$type]]
  if (info$type == 'book') {
    file.path(d, cfg[['input']]) %|%
      find_input(d, cfg[['subdir']] %||% FALSE, cfg[['pattern']])
  } else find_input(d, TRUE, cfg[['pattern']])
}

# output files of inputs, which can be files or project dirs (whose output is
# that of the first input file)
input_output = function(x) {
  o = with_ext(x, '.html')
  for (j in which(dir.exists(x)))
    o[j] = with_ext(c(proj_files(x[j]), file.path(x[j], 'index'))[1], '.html')
  o
}

# modification time of input files; for a project dir, the newest one among its
# input files and config
input_mtime = function(x) {
  m = file.mtime(x)
  for (j in which(dir.exists(x))) m[j] = max(
    file.mtime(c(proj_files(x[j]), file.path(x[j], '_litedown.yml'))), na.rm = TRUE
  )
  m
}

# move index.[Rq]md to the first
reorder_input = function(x) {
  i = is_index(x)
  index = x[i][which.min(nchar(x[i]))]  # take the shortest path
  c(index, setdiff(x, index))
}

is_index = function(x) sans_ext(basename(x)) == 'index'

# temporarily set global metadata and options (inheriting from index.Rmd)
tweak_options = function(format, yaml, meta = NULL, toc = TRUE, options = NULL) {
  nms = paste0('litedown.', format, c('.meta', '.options'))
  defaults = list(
    merge_meta(
      .Options[[nms[1]]], meta, yaml_field(yaml, format, 'meta')
    ),
    merge_list(
      .Options[[nms[2]]], options,
      list(toc = toc, number_sections = TRUE, embed_resources = FALSE),
      yaml_field(yaml, format, 'options')
    )
  )
  names(defaults) = nms
  opts = options(defaults)
  exit_call(function() options(opts))
}
