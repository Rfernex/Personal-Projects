# ======= Chunked solver ===========================================================
# Solving the full sample (1.6 million rows) in parallel at once runs out of memory
# on a 16GB machine. This splits the rows into nbatch batches solved one after the
# other, each one in parallel. Rows are independent, so the result is identical.
# ==============================================================================
solve_inner_chunked <- function(theta, dat, ext, pre = NULL, nbatch = 10,
                                 ncores = getOption("solver_ncores", 4)) {
  if (is.null(pre)) pre <- precompute_inner(dat, ext)
  n <- nrow(dat)
  if (n < 4000 || nbatch <= 1)
    return(solve_inner_par(theta, dat, ext, pre = pre, ncores = ncores))
  idx <- split(seq_len(n), cut(seq_len(n), nbatch, labels = FALSE))
  outs <- vector("list", length(idx))
  for (b in seq_along(idx)) {
    ii <- idx[[b]]
    res <- solve_inner_par(theta, dat[ii, , drop = FALSE], ext,
                           pre = subset_pre(pre, ii), ncores = ncores)
    outs[[b]] <- res$out
    rm(res); invisible(gc(FALSE))
  }
  list(out = do.call(rbind, outs))   # batches are bound in order, so row order is kept
}
