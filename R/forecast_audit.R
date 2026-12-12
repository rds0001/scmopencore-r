# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.d_holdout <- function(fit, series, cutoff, h) {
  .scm_require(length(series) >= cutoff+h, "ERR_INCOMPLETE_HOLDOUT")
  actual <- tryCatch(.d_series(series[cutoff+seq_len(h)], nonnegative=FALSE),
                     error=function(e) NULL)
  .scm_require(!is.null(actual), "ERR_INVALID_HOLDOUT")
  err <- vapply(fit$forecast, .scm_num, 0) - actual
  .scm_require(all(is.finite(err)), "ERR_INVALID_HOLDOUT")
  scale <- max(abs(err))
  fit$holdout <- list(actual=.d_real(actual), errors=.d_real(err), mae=mean(abs(err)),
                      rmse=if (scale==0) 0 else scale*sqrt(mean((err/scale)^2)))
  fit
}

.d_arima_sample <- function(y, reg, deterministic, d, seasonal_d, period) {
  n <- length(y)
  design <- if (is.null(reg)) matrix(numeric(),nrow=n,ncol=0L) else reg
  cols <- if (deterministic=="none") character() else deterministic
  cols <- c(cols, if (ncol(design)>length(cols)) paste0("x",seq_len(ncol(design)-length(cols))))
  trans <- cbind(y,design)
  for (lag in c(rep.int(1L,d),rep.int(period,seasonal_d))) {
    .scm_require(nrow(trans)>lag,"ERR_DIFFERENCING_SAMPLE")
    trans <- trans[(lag+1L):nrow(trans),,drop=FALSE] - trans[seq_len(nrow(trans)-lag),,drop=FALSE]
  }
  .scm_require(all(is.finite(trans)),"ERR_DIFFERENCING_SAMPLE")
  rows <- function(mat) lapply(seq_len(nrow(mat)),function(i) .d_real(mat[i,,drop=TRUE]))
  list(training_cutoff=n,ordinary_d=d,seasonal_D=seasonal_d,seasonal_period=period,
       levels=.d_real(y),design_columns=as.list(cols),design=rows(design),
       differenced_target=.d_real(trans[,1L]),differenced_design=rows(trans[,-1L,drop=FALSE]),
       effective_indices=as.list(seq.int(n-nrow(trans),n-1L)))
}
