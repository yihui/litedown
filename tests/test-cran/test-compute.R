library(testit)

fuse_md = function(text, ...) {
  as.character(fuse(text = text, output = 'markdown', quiet = TRUE, ...))
}

# a mock executor that records its arguments, then delegates to do.call()
new_recorder = function() {
  calls = list()
  ex = function(fun, ..., profile) {
    args = list(...)
    calls[[length(calls) + 1L]] <<- list(fun = fun, args = args, profile = profile)
    fun(...)
  }
  list(ex = ex, calls = function() calls)
}

assert('compute: true forwards TRUE; compute: gpu forwards the profile name', {
  rec = new_recorder()
  options(compute.executor = rec$ex)
  fuse_md("```{r}\n#| compute: true\n1 + 1\n```\n")
  fuse_md("```{r}\n#| compute: gpu\n1 + 1\n```\n")
  options(compute.executor = NULL)
  calls = rec$calls()
  (length(calls) %==% 2L)
  (isTRUE(calls[[1L]]$profile))
  (calls[[2L]]$profile %==% 'gpu')
})

assert('untagged chunks do not reach the executor', {
  rec = new_recorder()
  options(compute.executor = rec$ex)
  out = fuse_md("```{r}\n1 + 1\n```\n")
  options(compute.executor = NULL)
  (length(rec$calls()) %==% 0L)
  (has_match(out, I('#> [1] 2')))
})

if (xfun::loadable('codetools')) {
  assert('cache: true on a routed chunk actually caches', {
    rec = new_recorder()
    options(compute.executor = rec$ex)
    # count evaluations via an environment variable: xfun::record() hashes the
    # values of globals referenced by the chunk, so a variable counter changes
    # its own cache hash
    Sys.setenv(LD_CACHE_COUNTER = '0')
    src = paste(
      "```{r}", "#| compute: true", "#| cache: true", "#| cache.path: 'ld-test-cache/'",
      "Sys.setenv(LD_CACHE_COUNTER = as.integer(Sys.getenv('LD_CACHE_COUNTER')) + 1L)",
      "```", sep = "\n"
    )
    invisible(fuse_md(src))
    invisible(fuse_md(src))
    n = as.integer(Sys.getenv('LD_CACHE_COUNTER'))
    Sys.unsetenv('LD_CACHE_COUNTER')
    options(compute.executor = NULL)
    unlink('ld-test-cache', recursive = TRUE)
    # evaluated only once: the second render used the cache
    (n %==% 1L)
  })

  assert('a cache hit restores routed chunk variables on the worker', {
    options(compute.executor = function(fun, ..., profile) fun(...))
    unlink('ld-test-cache', recursive = TRUE)
    src = paste(
      "```{r}", "#| compute: true", "#| cache: true",
      "#| cache.path: 'ld-test-cache/'",
      "ld_cached_value = 41L", "```",
      "```{r}", "#| compute: true", "ld_cached_value + 1L", "```",
      sep = "\n"
    )
    invisible(fuse_md(src))
    rm(ld_cached_value, envir = .GlobalEnv)
    out = fuse_md(src)
    options(compute.executor = NULL)
    unlink('ld-test-cache', recursive = TRUE)
    (has_match(out, I('#> [1] 42')))
  })

  assert('a routed chunk with both a plot and cache renders twice', {
    options(compute.executor = function(fun, ..., profile) fun(...))
    unlink('ld-test-cache', recursive = TRUE)
    unlink(Sys.glob('ld-test-fig-*.png'))
    src = paste(
      "```{r}", "#| compute: true", "#| cache: true", "#| cache.path: 'ld-test-cache/'",
      "#| fig.path: 'ld-test-fig-'", "plot(1:10)", "```", sep = "\n"
    )
    invisible(fuse_md(src))
    unlink(Sys.glob('ld-test-fig-*.png'))
    # cached plot files are retransferred even if the host-side copies are gone
    out = fuse_md(src)
    figs = Sys.glob('ld-test-fig-*.png')
    options(compute.executor = NULL)
    unlink('ld-test-cache', recursive = TRUE)
    unlink(figs)
    (length(figs) > 0L)
    (has_match(out, 'ld-test-fig-chunk-1-[0-9]+[.]'))
  })
}

assert('non-NULL compute values reach the executor unchanged', {
  rec = new_recorder()
  options(compute.executor = rec$ex)
  fuse_md("```{r}\n#| compute: false\n1 + 1\n```\n")
  fuse_md("```{r}\n#| compute: 123\n1 + 1\n```\n")
  options(compute.executor = NULL)
  calls = rec$calls()
  (length(calls) %==% 2L)
  (calls[[1L]]$profile %==% FALSE)
  (calls[[2L]]$profile %==% 123L)
})

assert('a tagged chunk with no registered executor errors informatively', {
  options(compute.executor = NULL)
  e = tryCatch(fuse_md("```{r}\n#| compute: true\n1 + 1\n```\n"), error = identity)
  (inherits(e, 'error'))
  (has_match(e$message, I('requires a registered executor')))
})

assert('an executor that raises propagates as the chunk error', {
  options(compute.executor = function(fun, ..., profile) stop('backend exploded'))
  e = tryCatch(fuse_md("```{r}\n#| compute: true\n1 + 1\n```\n"), error = identity)
  options(compute.executor = NULL)
  (inherits(e, 'error'))
  (has_match(e$message, I('backend exploded')))
})
