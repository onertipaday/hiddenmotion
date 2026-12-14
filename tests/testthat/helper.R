withr_local_dir <- function(env = parent.frame()) {
  d <- tempfile("hm_test_")
  dir.create(d)
  do.call(on.exit, list(substitute(unlink(d, recursive = TRUE), list(d = d)), add = TRUE), envir = env)
  d
}
