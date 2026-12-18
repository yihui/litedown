library(testit)

# end-to-end contract test against a real mirai backend; sync daemons evaluate
# in-process (mirai >= 2.5.1), so no daemon processes, ports or sleeps
if (xfun::loadable('mirai')) {

  # a mirai-backed executor. Per the executor contract it raises on error
  # rather than returning error-classed objects
  ex = function(fun, ..., profile) {
    compute = if (!isTRUE(profile)) profile
    res = mirai::mirai(fun(...), .args = environment(), .compute = compute)[]
    if (mirai::is_mirai_error(res)) stop(res)
    res
  }
  mirai::daemons(sync = TRUE)
  options(compute.executor = ex)

  assert('a tagged chunk evaluates via the mirai executor', {
    out = fuse(text = "```{r}\n#| compute: true\n1 + 1\n```\n", output = 'markdown', quiet = TRUE)
    (has_match(out, I('#> [1] 2')))
  })

  assert('a figure from a routed chunk lands in fig.path', {
    src = "```{r}\n#| compute: true\n#| fig.path: 'ld-fig-'\nplot(1:10)\n```\n"
    out = fuse(text = src, output = 'markdown', quiet = TRUE)
    files = Sys.glob('ld-fig-chunk-1-*.png')
    unlink(files)
    (length(files) > 0L)
  })

  assert('untagged chunks still evaluate host-side in fuse_env()', {
    e = new.env()
    e$host_var = 42L
    out = fuse(text = "```{r}\nhost_var\n```\n", output = 'markdown', quiet = TRUE, envir = e)
    (has_match(out, I('#> [1] 42')))
  })

  options(compute.executor = NULL)
  mirai::daemons(0)

}
