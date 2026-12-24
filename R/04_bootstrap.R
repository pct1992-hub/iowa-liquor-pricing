# 04_bootstrap.R
# Fit both model versions for each spirit group and bootstrap the intervals.
# Usage: Rscript R/04_bootstrap.R [refits, default 1000] [add]
# "add" keeps the refits already saved and runs only the missing ones.
# Run after 03_model_data.R. Uses most of the processor cores.

library(parallel)
source("R/model_functions.R")
n_boot <- if (length(commandArgs(TRUE))) as.integer(commandArgs(TRUE)[1]) else 1000L

panel <- readRDS("data/processed/panel.rds")
data  <- lapply(setNames(GROUPS, GROUPS), function(g) prepare(panel, g))

fits <- list()
for (g in GROUPS) for (v in names(FORMULAS)) fits[[paste(g, v)]] <- fit_mixed(data[[g]], v)
saveRDS(fits, "data/processed/fits.rds")

jobs <- CJ(rep = seq_len(n_boot), group = GROUPS, version = names(FORMULAS),
           method = c("items", "months"), sorted = FALSE)
# Supplier resampling is for the published model only
jobs <- rbind(jobs, CJ(rep = seq_len(n_boot), group = GROUPS, version = "planned",
                       method = "suppliers", sorted = FALSE))

old <- list()
if ("add" %in% commandArgs(TRUE)) {
  saved <- readRDS("data/processed/bootstrap.rds")
  stopifnot(isTRUE(all.equal(saved$jobs, jobs[seq_len(nrow(saved$jobs))])))
  old <- saved$draws
}
todo <- setdiff(seq_len(nrow(jobs)), seq_along(old))

one_refit <- function(k) {
  set.seed(20261223 + k)      # same draws every run, whichever core does the work
  j <- jobs[k]
  d <- data[[j$group]]
  out <- tryCatch({
    b   <- switch(j$method, items = resample_items(d), months = resample_months(d),
                  suppliers = resample_suppliers(d))
    fit <- fit_mixed(b, j$version)
    # The optimizer must report success and the answer must be a finite number
    ok  <- isTRUE(fit@optinfo$conv$opt == 0) && is.finite(fixef(fit)[["x"]])
    list(k = k, ok = ok, group = group_result(b, fit),
         # Every product is present in a month resample, so each gets a draw
         items = if (j$method == "months") item_elasticities(fit))
  }, error = function(e) list(k = k, ok = FALSE, message = conditionMessage(e)))
  out
}

cl <- makeCluster(max(1, detectCores() - 4))
clusterExport(cl, c("jobs", "data"))
invisible(clusterEvalQ(cl, {
  suppressMessages(source("R/model_functions.R")); setDTthreads(1) }))
started <- Sys.time()
draws <- c(old, parLapplyLB(cl, todo, one_refit, chunk.size = 8))
stopCluster(cl)
cat("minutes:", round(as.numeric(Sys.time() - started, units = "mins"), 1), "\n")

saveRDS(list(jobs = jobs, draws = draws), "data/processed/bootstrap.rds")
ok <- vapply(draws, `[[`, logical(1), "ok")
print(cbind(jobs, ok)[, .(refits = .N, succeeded = sum(ok)),
                      by = .(group, version, method)])
