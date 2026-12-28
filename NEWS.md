# litedown 1.2

- Setting `js_math: false` now prevents HTML documents containing math from loading KaTeX or MathJax JavaScript and CSS assets (thanks, @chuxinyuan, #207).

- [Markdown options](https://pkg.yihui.org/litedown/book/#sec:resource-base) gain `resource_base` to set the base address for `@` resources (default: `https://cdn.jsdelivr.net`), e.g., an intranet mirror or a local directory for offline rendering.

# litedown 1.1

- Level-one headings with the `.part` attribute (e.g., `# Foundations {.part}`) now start a [part](https://pkg.yihui.org/litedown/book/#sec:parts) that groups the chapters after it, with Roman-numeral numbering in HTML and `\part{}` in LaTeX output.

- [YAML settings](https://pkg.yihui.org/litedown/book/#sec:yaml-metadata) like `css`, `toc`, and `number_sections` can now be written as top-level fields, not only nested under `output`. The nested form still works and takes precedence.

- `pkg_site()` and `fuse_site()` can add a [comment section](https://pkg.yihui.org/litedown/book/#sec:site-giscus) powered by [giscus](https://giscus.app) to every page.

- The Home link in the navigation bar of a package site now shows the package name and version.

- The [`toc` option](https://pkg.yihui.org/litedown/book/#sec:toc) gains a `class` sub-option to set the TOC's class names. The TOC floats on the right with the [`@pkgdown-like` CSS asset](https://pkg.yihui.org/litedown/book/#sec:pkg-site-pkgdown) without setting it.

- `pkg_site()` now shows the examples output of packages whose objects have a `record_print()` method that emits HTML (e.g., **lt** tables), even if they are printed explicitly via `print()`.

- `pkg_articles()` now also lists articles under `vignettes/articles/` and `articles/`, and `pkg_site()` renders them, along with vignettes that use the `litedown::vignette` engine, as [site pages](https://pkg.yihui.org/litedown/book/#sec:pkg-site-fun) with the menu and footer.

- `fuse_site()` now builds subdirectories that are books or sites (i.e., contain `_litedown.yml` with a `book` or `site` field) as projects on their own, so a book can live under a site directory, e.g., `site/book/`.

- In `pkg_site()` and `fuse_site()`, a root-relative [`css` or `js` path](https://pkg.yihui.org/litedown/book/#sec:yaml-metadata) like `/style.css` now refers to the site root, so pages in subdirectories find it.

- `pkg_site()` shows the package logo (e.g., a hex sticker at `man/figures/logo.png`) at the top right of the home page.

- `pkg_site()` now builds [each help page as a separate page](https://pkg.yihui.org/litedown/book/#sec:pkg-site-individual-manual) under `manual/`, with `manual.html` as the index. To keep all help pages on a single page, set `full_manual: true` under `site` in `_litedown.yml`. `pkg_manual()` gains an argument `full` for this (it defaults to `TRUE` outside `pkg_site()`).

- `pkg_site()` now turns function calls like `mark()` in code on every page into [links to their help pages](https://pkg.yihui.org/litedown/book/#sec:pkg-site-man-links).

- The fields `nav` and `nav_hide` under `site` in `_litedown.yml` set the order and text of items in the automatic [navigation menu](https://pkg.yihui.org/litedown/book/#sec:site-nav) of a site, and hide items from it (thanks, @erikcs, #113).

- The meta variables `css`, `js`, and `header_includes` now accumulate across [site and page settings](https://pkg.yihui.org/litedown/book/#sec:site-defaults) instead of overriding each other. A value like `-@copy-button` removes a default one, and numeric priorities set the order of files, e.g., to load a script after the syntax highlighter. This replaces the undocumented `css2`/`js2` variables.

- HTML output now uses `<iframe>` instead of `<embed>` for PDF files included via `![](foo.pdf)`, which has a `title` (the alt text), no border (by the default stylesheet), and is lazy loaded (`pages.js` loads lazy images and iframes before paginating or printing).

- Code blocks are now syntax highlighted by the lightweight `prism-lite.js`, which needs no language files. Support for Prism.js and highlight.js has been removed from the `js_highlight` option, which now only turns highlighting on or off. To use either library, set `js_highlight: false` and load it via the `css` and `js` variables, as shown in [Using Prism.js or highlight.js](https://pkg.yihui.org/litedown/book/#sec:other-highlighters).

- Mermaid and Pele chunks now support `echo = TRUE` without making the echoed source render as a second diagram.

- Multiline [display math](https://pkg.yihui.org/litedown/book/#sec:math) can use `$$` on separate lines and contain indented lines or lines starting with list markers.

- In the `litedown::roam()` preview of a [book](https://pkg.yihui.org/litedown/book/#sec:live-preview), the `Run` button of `index.Rmd` in the file listing now previews `index.Rmd` alone, and a new "run to end" button next to it (as well as the Run button in the top toolbar) previews the whole book.

- `fuse_site()` and `fuse_book()` source the project root's `.Rprofile` before rendering each R Markdown file.

- `fuse_book()` and `fuse_site()` show file-level progress; use `quiet = TRUE` to hide it. `fuse_site()` also reports skipped inputs.

- Added support for [a `compute` chunk option](https://pkg.yihui.org/litedown/book/#sec:option-compute) to route chunk evaluation to a registered executor, e.g., in another R process, or on another machine (thanks, @shikokuchuo, #173).

# litedown 1.0

- The Markdown backend has been changed from the **commonmark** package to a copy of 'cmark-gfm' bundled with **litedown**, with our own patches and extensions. Features that used to be emulated with fragile text processing in R (LaTeX math, superscript/subscript/strikethrough, raw content blocks, and inline attributes on links and images) are now handled directly by the Markdown parser, which is faster and more reliable, especially for large documents and documents with multibyte (e.g., CJK) characters. This also fixes several long-standing rendering bugs (#33, #135, #139). The **commonmark** package is no longer a dependency (#141, #142, #143). Rendering output is essentially unchanged, with one minor exception: superscript, subscript, and strikethrough now require the delimiters to "hug" their content (e.g., `a^b^` works, but `a ^ b ^` no longer produces a superscript), consistent with how `*emphasis*` works.

- Improved the `litedown::roam()` interface ([details](https://pkg.yihui.org/litedown/book/#sec:live-preview)): the toolbar is sticky and its buttons are real, labeled buttons; results of rendering to disk appear as dismissible toasts (with a link to the output) instead of blocking dialogs; the page shows a banner and reconnects automatically when the server stops; the scroll position is kept when the page auto-reloads, and polling pauses in background tabs; errors are shown on the page with a traceback of your code (linking to the failing line of a code chunk) and a link to go back, instead of as plain text; wrapped lines of code blocks align to the right of the line numbers; the file listing shows relative modification times, dims files starting with `_` or `.`, and has a filter box and sorting menu; the new-file dialog validates the filename, offers presets (blank, article, slides, book), and previews the YAML.

- Added a new function `pkg_site()`, which builds a website for an R package from a template bundled with **litedown** (under `system.file('site', package = 'litedown')`). The template contains pages for the package description, news, manual, vignettes, examples, and source code, and can be customized page by page (a file that already exists in the site directory will not be overwritten by the template). Previously this template only lived in the GitHub Action <https://github.com/yihui/actions/tree/main/litedown-site>, which means a package site could not be built locally, and the template could get out of sync with the installed version of **litedown**.

- `pkg_desc(type = "dl")` now generates a compact description in a sidebar (a fenced Div with the classes `side` and `side-right`): the `Description` and `Suggests` fields are omitted, and `URL` and `BugReports` are merged into a `Links` field with short text links (e.g., `Browse source code` and `Report a bug`) instead of long bare URLs. The site template of `pkg_site()` uses it to put the description in a sidebar on the home page when the package has a `README.md`.

- `pkg_desc(type = "dl")` shows only the authors (role `aut`) by default when the author list is long, and the full list is hidden behind `<details>`. The site template's footer is now a plain `_footer.md` (instead of `_footer.Rmd`), in which `$authors$` and `$version$` are substituted by `pkg_site()`.

- Added a new `pele` engine to draw diagrams with [Pele](https://pele.run), a lightweight renderer for the Mermaid syntax. It takes the same input as the `mermaid` engine (and shares its implementation), and the required JS is added to the HTML output automatically. The diagrams in the **litedown** documentation (<https://pkg.yihui.org/litedown/book/>) now use it.

- Added a function `pkg_articles()` to list package vignettes (it was previously inlined in the `articles.Rmd` template of `pkg_site()`). `pkg_manual()`, `pkg_articles()`, and `pkg_examples()` gain an argument `groups` to group help pages, vignettes, or examples, which defaults to the subfield `manual`, `articles`, or `examples` of `site` in `_litedown.yml` (similar to `_pkgdown.yml`), e.g., `site: {manual: {Sites: [pkg_site, "roam*"]}}` (group titles are the keys). Items not in any group are listed under `Other`, and a name that matches nothing is an error. Help pages with the keyword `internal` (e.g., re-exports) are listed only if a group names them. Without groups, the default listing is unchanged.

- Moved the vignette `slides` to the example `examples/045-snap-slides.Rmd`, which is rendered on the package site: https://pkg.yihui.org/litedown/examples/045-snap-slides.html

- `fuse_site()` with `rebuild: "outdated"` (the default) now also rebuilds pages when `_litedown.yml` is newer than their output files, instead of only comparing each page with its own source file.

- On the home page of `pkg_site()`, the `Links` in the sidebar no longer include the URL of the package site itself (i.e., `https://USER.github.io/PKG/`, or the field `url` under `site` in `_litedown.yml`), and badges in `README.md` (between `<!-- badges: start -->` and `<!-- badges: end -->`) are placed in the right sidebar.

- The navigation menu of a package site gets a GitHub icon on the right if the `BugReports` field points to a GitHub repo.

- The local cache of the latest version of the jsDelivr assets is now invalidated when **litedown** is upgraded, and actually expires after a week (the age was previously compared in the wrong time units).

- Fixed a bug that the navigation menu of a website only contained the page being previewed (instead of all pages) when previewing a single file via `roam()`.

- Fixed a bug that `fuse()` (and `mark()`) failed to compile a `.tex` file to PDF when the output was in a different directory, because `latexmk` was not run in the output directory and could not find relative paths in the `.tex` file such as plot files (thanks, @reedacartwright, #168).

- Fixed an infinite recursion (node stack overflow) in `fuse()` when a code chunk's source contained a `` `<...>` `` sequence that matched no chunk label (e.g., a JavaScript template literal such as `` `<${x}>` ``). Such a sequence is now left unchanged, while a real `` `<label>` `` include still expands to that chunk's source.

- Fixed a bug that backtick text containing a brace object (e.g., a JavaScript object literal with nested braces such as `` `{ cols: { cyl: { type: "select" } } }` ``) was mistakenly treated as an inline code expression. The `` `{lang} source` `` form now requires an engine name immediately after the opening `{`.

- The chunk option `echo` can now take a numeric vector of line numbers to select which lines of the source code to display, e.g., `echo = -1` hides the first line, and `echo = 2:3` shows only the second and third lines (thanks, @jangorecki, #93).

- The navigation menu of a site no longer includes `doc/index.html` (the vignette index of an R package).

- Added a new function `pkg_examples()` to list the examples under the `examples/` directory of a package, so the `examples.Rmd` page of the `pkg_site()` template no longer assumes that the site is built in the package root directory.

- `pkg_news()` now links issue numbers (and `@username`s) that immediately follow an opening parenthesis, e.g., `#1` in `(#1, #2)`.

- The default stylesheet no longer sets `font-size: .9em` on `body`, so body text is slightly larger (about 11%); the relative sizes of elements such as `code`, footnotes, and captions are unchanged.

- HTML output now uses `<embed>` instead of `<img>` for PDF files included via `![](foo.pdf)`, and the PDF is base64 encoded when resources are embedded (a `?query` or `#hash` in the path is ignored when locating the file, and the `#hash`, e.g., `#page=2`, is kept).

- The default HTML template now uses semantic elements: the frontmatter is wrapped in `<header class="frontmatter">`, the body in `<main><article>`, and the TOC is a `<nav id="TOC">` instead of a `<div>`. The class `body` is no longer used (use the selector `main article` in custom CSS instead), the metadata variable `body-class` now sets the class of `<article>` (the default is empty), and a new variable `body-tag` can change the tag. Each chapter of a book is an `<article class="chapter">` (instead of `<div class="chapter body">`). This makes the HTML structure semantically correct. The site menu now has the class `site-nav`. Also see the new [examples of custom styles](https://pkg.yihui.org/litedown/examples.html#sec:custom-styles), including an interactive page for tweaking the major CSS settings and pages that use stylesheets from the web, and the new book section [Custom CSS/JS](https://pkg.yihui.org/litedown/book/#sec:custom-assets) (thanks, @eijoac @eddelbuettel, #76).

- The JavaScript and CSS for paged HTML (`pages.js` and `pages.css`) have been improved: lists, block quotes, and other elements can be broken across pages at any level (not only a few tags), keeping their indentation and numbering; widows, orphans, and headings alone at the bottom of a page are avoided; the content is taken from `<main>` (or `<article>`, or `<body>`) and the frontmatter from `<header>`, which can be changed via the attributes `data-pages-root` and `data-pages-front` of `<body>`; the pagination waits for diagrams to settle and shows its progress, can be triggered by the event `pagesjs:paginate` (e.g., via the argument `wait` of `xfun::browser_print()` to print a page to PDF), and is faster. See the rewritten section [Paged HTML](https://pkg.yihui.org/litedown/book/#sec:pages) for details.

- Added a JS asset `nav-highlight.js` to highlight the current page in `<nav>`, which is enabled for sites by default ([details](https://pkg.yihui.org/litedown/book/#sec:nav-highlight)).

- The appearance of the default CSS and several other CSS assets can now be customized via CSS variables such as `--accent` and `--muted-bg`, without writing selectors ([details](https://pkg.yihui.org/litedown/book/#sec:css-variables)). The [CSS playground](https://pkg.yihui.org/litedown/examples/028-style-playground.html) generates these variables, too.

- The `@appendix` JS asset is no longer loaded by the `article` feature of `vest()` or by sites and books. A heading with the attribute `.appendix` is no longer wrapped in a `div.appendix` container; it only has the class `appendix`.

# litedown 0.11

- The `bibliography` field can now point to an R file containing `bibentry()` calls (e.g., `inst/REFERENCES.R`) in addition to `.bib` files, and both types can be mixed (thanks, @marberts, #136).

- Fixed a bug in `mark()` that a trailing newline was appended to the wrong lines when a closing HTML tag was followed by a code block (thanks, @ben-schwen, #135).

# litedown 0.10

- Added minimal book and website project templates that can be discovered by RStudio from `File` > `New Project` > `New Directory` > `Project using litedown`. You can also create them programmatically with `litedown:::proj_skeleton(path, type)`, where `type` is `"book"` or `"site"` (thanks, @jangorecki, #97).

- Added `fuse_exit()`, which can be called inside a code chunk to exit `fuse()` early and discard the rest of the document. It takes an optional `append` argument to add text after the current chunk (thanks, @TimTaylor, #117).

- Added support for optimizing PNG plot files via the global option `litedown.tinypng`. When set to `TRUE` and the **tinyimg** package is installed, PNG images generated from code chunks will be optimized by `tinyimg::tinypng()` to reduce file size. For other PNG files (e.g., images manually included in the document), users can call `tinyimg::tinypng('.')` to optimize all PNG files under the current directory (thanks, @bastistician, #116).

- Added new engines `exec`, `sh`, `bash`, `zsh`, and `powershell` to run arbitrary commands via `system2()` and capture the output. The `exec` engine requires the chunk option `command`; the `sh`/`bash`/`zsh`/`powershell` engines use the engine name as the command.

- When the `output` argument of `mark()` is a `.pdf` file, Markdown will be converted to a full `.tex` file instead of a LaTeX fragment before it is compiled to PDF.

- Fixed a bug that sections in the appendix could not be cross-referenced.

- Added a meta variable `lang` for HTML output, which is the language of the document (e.g., `en-US` for US English). This variable is used in the `<html lang="...">` tag of the HTML output file. By default, the language is detected from the system locale, but you can also set it via the `lang` field under `meta` in YAML metadata, e.g., `lang: en-GB` for British English (thanks, @TimTaylor, #121).

- Fixed a bug when embedding JS resources: previously `</` was escaped to `<\/` to avoid `</script>` from being present in the JS source, but the escaping was too general (e.g., `</` may appear in a regex `/</g`). Now we only escape `</script>` to `<\/script>`.

- For `fuse_site()`, the generated site menu now automatically includes landing pages for one-level subdirectories containing `index.html` (e.g., `playground/index.html`), so subdirectory index pages appear in the navigation.

- Fixed a re-entrancy bug that chunk options `fig.path` and `cache.path` in nested `fuse()` calls caused overridden figure/cache files (thanks, @nanxstats, #127).

- Fixed a bug that `detect_pkg()` doesn't work when `R CMD check` checks package vignettes.

# litedown 0.9

- Provided [a new chunk option `filter`](https://pkg.yihui.org/litedown/book/#sec:option-filter) to filter the output elements via a custom function. This makes it possible to re-order output elements. As a result, text output and plots from a `for`-loop can be interleaved (thanks, @reedacartwright, #106).

- The chunk option `attr.source` will default to `.lang` (where `lang` is the engine name) only when it is not provided, i.e., `NULL`. Previously the value `.lang` would still be used when `attr.source` has been provided. Now it's possible to completely override it, e.g., `attr.source = 'language-r'` as in #107 (thanks, @ThomasSoeiro).

- The chunk option `collapse = TRUE` also applies to message blocks, including warnings, messages, and errors (thanks, @ThomasSoeiro, #108).

- `pkg_desc()` gained a new argument `type` and the package description can be generated to either a table or a definition list now.

- The `embed_resources` option was buggy for deferred JS resources. Previously they were moved to `<head>`, but deferred scripts should be executed after the full DOM is ready, so they are moved before `</body>` instead if they are to be embedded.

- Fixed a bug in `pkg_manual()` that may lead to omission of certain items when building TOC.

# litedown 0.8

- Added a new chunk option `fig.keep` to select plots to be kept in a code chunk (thanks, @Gabrielforest, #99). See https://pkg.yihui.org/litedown/book/#sec:option-fig for documentation.

- Improved support for LaTeX footnotes. The footnote identifier no longer has to be a number, and the footnote can include arbitrary elements (not necessarily a single paragraph).

- The chunk option `results = 'hide'` will imply `collapse = TRUE`, i.e., when text output is hidden, the source blocks will be merged (thanks, @jangorecki, #87). 

- `fuse(text = '# text')` will be treated as Markdown input instead of R code input (thanks, @chuxinyuan, #102).

- Fixed the bug that the chunk option `fig.path` does not work when it does not contain `/` (thanks, @J-Moravec, #88).

- `get_context('full_input')` gives the full path to the input file of `fuse()` (thanks, @rikivillalba, #104).

# litedown 0.7

- `pkg_manual()` will exclude help pages with the keyword `internal` (thanks, @TimTaylor, #78).

- `pkg_news()` will add links to Github users and issue numbers if the package is hosted on Github.

- Allow `,` and `.` in superscripts and subscripts (thanks, @janlisec, #81).

- Special characters in bibliography entries such as `{\"u}` can be correctly read now (thanks, @bastistician).

- Fixed a bug that inline code expressions (`` `{lang} expr` ``) cannot be correctly located when the line has leading spaces that are not meaningful.

- Deleted vignettes `markdown-examples` and `markdown-output`. They are rendered on the package site now: https://pkg.yihui.org/litedown/examples/test-options.html

# litedown 0.6

- Added a Markdown rendering option `offline` to download web resources when this option is set to true, so that the HTML output can be viewed offline (thanks, @TimTaylor, #73). See https://pkg.yihui.org/litedown/book/#sec:offline for more info.

- Added a function `get_context()` to query the `fuse()` context such as the input file path or the output format (thanks, @MichaelChirico #67, @vincentarelbundock #70).

- Added a function `raw_text()` to output raw text content in a code chunk (thanks, @vincentarelbundock, #69).

- Dropped the chunk option `ref.label` and added a new chunk option `fill`, which is more general (`ref.label = "LABEL"` can be achieved by `` `<LABEL>` `` inside a chunk). See https://pkg.yihui.org/litedown/book/#sec:option-fill for more information.

- Fixed a bug that `fuse()` fails to print the error location when the whole input document consists of a single chunk that throws an error (thanks, @kevinushey, yihui/knitr#2387).

- `fuse_book()` will ignore YAML headers in book chapters except for the index chapter.

# litedown 0.5

- Added a wizard in `roam()` to create new `.Rmd`/`.md`/`.R` files with selected HTML features.

- Added a new engine `embed` to embed text files via a code chunk.

- Changed the meaning of the chunk option `order`: previously, higher values indicate earlier execution; now higher values indicate later execution. This is a breaking change, but the new meaning should feel more natural. For example, `order = i` means to execute the chunk in the i-th step, and `order = i - 1.5` means to move the chunk back 1.5 step in the queue so it will be executed earlier than its previous chunk. See https://pkg.yihui.org/litedown/book/#sec:option-order for details.

- Shortened the output format names `litedown::html_format` to `html`, and `litedown::latex_format` to `latex`. The names `litedown::*` can still be used if you like.

- Added options `dollar`, `signif`, and `power` to format numbers from inline code. See https://pkg.yihui.org/litedown/book/#sec:inline-code for details.

- When embedding SVG images in HTML output, embed their raw XML content instead of base64 encoding them.

- Empty table headers are removed in HTML output (they may be generated from data frames or matrices without column names).

- Added support for the chunk option `collapse = TRUE` (thanks, @J-Moravec, #40).

- Added support for the chunk option `fig.dim`, which is a shortcut for `fig.width` and `fig.height`.

- Added a new function `vest()` as another way to add CSS/JS assets to HTML output.

- Provided templates and a Github action `yihui/litedown/site` to build package websites. See https://pkg.yihui.org/litedown/book/#sec:pkg-site for details.

- Added an argument `examples` to `pkg_manual()` to run examples and show their output (thanks, @TimTaylor, #54).

- Fixed a bug that the default CSS wouldn't be added when a math expression exists on the page (thanks, @calvinw, #61).

- Fixed a bug that cross-references to other chapters of a book could not be resolved when previewing a single chapter.

- Fixed a bug that the file navigation by line numbers on code blocks stopped working in `litedown::roam()` due to yihui/lite.js@5e06d19.

- Fixed a bug that `R` code blocks could not be embedded when using prism.js for syntax highlighting (thanks, @TimTaylor, #53).

- `pkg_manual()` will point out the name of the problematic Rd file when the Rd file fails to convert to HTML (thanks, @BSchamberger).

- Dropped **knitr** and **rmarkdown** from the `Suggests` field in `DESCRIPTION`. Previously, **litedown** allowed `rmarkdown::render()` to use the output formats `litedown::html_format` and `litedown::latex_format`. Now `rmarkdown::render()` is no longer supported, and `litedown::fuse()` must be used instead.

# litedown 0.4

- Provided an option `options(litedown.roam.cleanup = TRUE)` to clean up the `*__files/` directory after previewing `.Rmd` or `.R` files via `litedown::roam()` (thanks, @TimTaylor, #36).

- Added the keyboard shortcut `Ctrl + K` (or `Command + K` on macOS) for rendering a file to disk in the `litedown::roam()` preview.

- Cross-references also work for LaTeX output now.

- Fixed an error in the internal function `detect_pkg()` during `R CMD check` on CRAN.

- Set `options(bitmapType = 'cairo')` on macOS only when `xquartz` is available. Previously only `capabilities('cairo')` was checked, which was not enough. This option can also be manually set via `options(bitmapType)` in a code chunk if the automatic switch to `cairo` is not desired.

- Fixed the bug that indented or quoted code blocks are not correctly indented or quoted when a code expression contains multiple lines.

- Fixed the bug that the span syntax `[text](){...}` doesn't work when `text` contains markup (e.g., bold or italic).

# litedown 0.3

- Added a new engine `md` to output Markdown text both verbatim and as-is, which can be useful for showing Markdown examples, e.g.,

  ````md
  ```{md}
  You can see both the _source_ and _output_ of
  this `md` chunk.
  ```
  
  You can also use `{md} the engine **inline**`.
  ````

- Added a new engine `mermaid` to generate Mermaid diagrams, e.g.,

  ````md
  ```{mermaid, fig.cap='A nice flowchart.'}
  graph TD;
      A-->B;
      A-->C;
      B-->D;
      C-->D;
  ```
  ````

- Added helper functions `pkg_desc()`, `pkg_news()`, `pkg_citation()`, `pkg_code()`, and `pkg_manual()` to get various package information for building the full package documentation as a single-file book (thanks, @jangorecki @llrs #24, @TimTaylor #22).

- LaTeX math environments such as equations can be numbered and cross-referenced now (thanks, @hturner, #32).

- Section headings containing the class name "unlisted" will be excluded in the table of contents.

- Provided a way to write `<span>` with attributes based on empty links, i.e., `[text](){.class #id ...}`. The empty URL here tells `mark()` to treat the link as a `<span>` instead of `<a>`.

- Added back/forward/refresh/print buttons to the toolbar in the `litedown::roam()` preview interface.

- Changed the behavior of `.Rmd` and `.R` file links in the `litedown::roam()` interface: previously, clicking on an `.Rmd` or `.R` filename will execute them; now it will only show their content, because fully executing the code may be expensive or even dangerous (especially when the files were not authored by you). A new "Run" button has been provided in the interface, on which you can click on to run a file in memory and preview it (i.e., the old behavior of clicking on filenames). You should use this button only if you trust the file.

- Added the JS asset [`@mathjax-config`](https://github.com/yihui/lite.js/blob/main/js/mathjax-config.js) to enable equation numbering by default when the JS math library is set to MathJax (thanks, @hturner, #32).

- Set `options(bitmapType = 'cairo')` in `fuse()` if `capabilities('cairo')` is TRUE, which will generate smaller bitmap plot files (e.g., `.png`) than using `quartz` or `Xlib`, and is also a safer option for `fuse()` to be executed in parallel (rstudio/rmarkdown#2561).

- Added a new vignette engine `litedown::book` to make it possible to build multiple vignettes into a book. To use this engine, declare `\VignetteEngine{litedown::book}` only in the book index file (e.g., `index.Rmd`) but not in other book chapter files.

- Added support for an array of multiple authors in the YAML metadata (thanks, @AlbertLei, #28). If the `author` field in YAML is an array of length > 1, each author will be written to a separate `<h2>` in HTML output, or concatenated by `\and` in LaTeX output. Note that you can also write multiple authors in a single string (e.g., `author: "Jane X and John Y"`) instead of using an array (`author: ["Jane X", "John Y"]`), in which case the string will be treated as a single author (they will be put inside a single `<h2>` in HTML output).

- Fixed the bug that the leading `-`, `+`, or `*` in a LaTeX math expression was recognized as the bullet list marker, which would invalidate the math expression (thanks, @hturner, #33).

- Changed the first `-` to `:` in automatically generated element IDs, including section, figure, and table IDs, e.g., the ID `sec-intro-methods` is changed to `sec:intro-methods`, and `fig-nice-plot` is changed to `fig:nice-plot`. You can still use `-` when manually assigning IDs to elements, e.g., `# Intro Methods {#sec-intro-methods}`. For backward compatibility, cross-references using `-` will be resolved if the `:` version of the ID can be found, e.g., `@sec-intro-methods` will be resolved to `@sec:intro-methods` if the former cannot be found but the latter can.

- Fixed a bug that when LaTeX math environments are written in raw LaTeX blocks (i.e., ```` ```{=latex}````), `mark()` will not load the math JS library such as MathJax or KaTeX unless `$ $` or `$$ $$` expressions are present in the document.

- As-is output accepts attributes via the chunk option `attr.asis` now. If provided, as-is output will be wrapped in a fenced Div with these attributes.

- Numeric output from inline code will no longer be formatted if the value is wrapped in `I()`.

- The prefix for the automatic IDs of `h1` headings has been changed from `sec:` to `chp:`. For other levels of headings, the prefix is still `sec:`.

- Provided a new option `embed_cleanup` to clean up plot files that have been embedded in HTML output (thanks, @TimTaylor, #16).

- `fuse()` supports the output format `litedown::markdown_format` now, which generates the intermediate Markdown from R Markdown without further rendering Markdown to other formats. Using this output format is equivalent to `fuse(..., output = '.md')` or `fuse(..., output = 'markdown')` (thanks, @mikmart, #35).

# litedown 0.2

- A data frame (or matrix/tibble) wrapped in `I()` is fully printed to a table now by default. Without `I()`, data objects are truncated to 10 rows by default when printing to tables.

- When `options(litedown.fig.alt = TRUE)` and the chunk option `fig.alt` is unset, `fuse()` will emit reminders about the missing alt text for code chunks containing plots (thanks, @TimTaylor, #23). Providing alt text can improve the accessibility of images in HTML output. To avoid omitting the alt text inadvertently, you can set the option `litedown.fig.alt` in your `.Rprofile`.

- Added the meta variable `plain-title` for HTML output, which is the plain version of the document title (i.e., without HTML tags), and used in the `<title>` tag.

- Check boxes from `- [ ] ...` are no longer disabled in HTML output.

- The implicit latest version of jsdelivr resources will be resolved to an explicit version, e.g., `https://cdn.jsdelivr.net/npm/@xiee/utils/css/default.css` will be resolved to `https://cdn.jsdelivr.net/npm/@xiee/utils@X.Y.Z/css/default.css`, where `X.Y.Z` is the current latest version. This will make sure the HTML output containing jsdelivr resources is stable.

# litedown 0.1

- Initial CRAN release.
