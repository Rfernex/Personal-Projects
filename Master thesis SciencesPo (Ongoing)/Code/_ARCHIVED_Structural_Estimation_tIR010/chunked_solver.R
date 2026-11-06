# =============================================================================
# chunked_solver.R  -- memory-bounded wrapper around solve_inner_par.
# The full-sample fork-parallel solve deadlocks on 16GB because 4 workers each
# materialise a ~400k-row working set at once. This processes the rows in nbatch
# SEQUENTIAL batches; within each batch solve_inner_par forks over the (small)
# batch, so peak memory is one batch's working set, not the whole sample. gc()
# between batches frees the previous one. Output is identical to solve_inner_par
# (the solver is independent across rows; we only change the order/grouping of work).
# =============================================================================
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
  list(out = do.call(rbind, outs))   # rbind in batch order preserves row order
}
