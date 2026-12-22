###########################################################################
## Summarize JM1 simulation results: convergence, bias, MSE, 95% CP
## Same approach as original JM2rcpcpn program; includes cp1 and cp2
###########################################################################
setwd("/Users/Shared/Windows/UCHealth/RA/Project/EPIC-CF/Analysis_Jiayuan/EPIC_Sim_Results/JM2rcpcpn_rs_122126")

###########################################################################
# 1. Read csv files
###########################################################################
files <- list.files(pattern = "^result_2rcpcpn_rs1\\.[0-9]+\\.csv$")
file_id <- as.integer(sub("^result_2rcpcpn_rs1\\.([0-9]+)\\.csv$", "\\1", files))
files <- files[order(file_id)]
file_id <- sort(file_id)
stopifnot(length(files) > 0)
data_frames <- lapply(files, read.csv, check.names = FALSE)
I <- length(data_frames)
print(I)

###########################################################################
# 2. True values: align ga with the ACTUAL generating code
###########################################################################
truth <- c(
  B1 = -0.15, B2 = 0.15, B3 = 0.35,
  cp1 = 5,
  cp2 = 5 + (3/5) * (21.45 - 5),
  c0 = -2, c1 = 0.1, c2 = 0.15, c3 = 0.1, c4 = -0.1,
  u.tau.inv = 0.3^2,
  u.tau1.inv = 0.2^2, u.tau2.inv = 0.2^2, u.tau3.inv = 0.2^2,
  b0 = -2, b1 = 0.2, a = 1.8,
  ga = 0.20,        
  ga1 = -0.05, ga2 = -0.02,
  ga3 = 0.10, ga4 = 0.15, ga5 = -0.10,
  assoc.s1 = (0.10 - 0.15)/2,
  assoc.s2 = (0.15 - (-0.10))/2,
  assoc.s3 = (0.10 + (-0.10))/2,
  w.tau.inv = 0.2^2,
  cp1.mu = 5, cp1.tau.inv = 1,
  u = 0, u1 = 0, u2 = 0, u3 = 0, w = 0
)
# Note: v=exp(log frailty) has no universal truth of 1; omitted.

###########################################################################
# 3. Parameter row names (not hard-coded row numbers)
###########################################################################
row_map <- list(
  B1 = "B1", B2 = "B2", B3 = "B3",
  cp1 = "cp1", cp2 = "cp2",
  c0 = "c0", c1 = "c[1]", c2 = "c[2]", c3 = "c[3]", c4 = "c[4]",
  u.tau.inv = "u.tau.inv", u.tau1.inv = "u.tau1.inv",
  u.tau2.inv = "u.tau2.inv", u.tau3.inv = "u.tau3.inv",
  b0 = "b0", b1 = "b", a = "a",
  ga = "ga", ga1 = "ga1", ga2 = "ga2", ga3 = "ga3", ga4 = "ga4", ga5 = "ga5",
  assoc.s1 = "assoc.s1", assoc.s2 = "assoc.s2", assoc.s3 = "assoc.s3",
  w.tau.inv = "w.tau.inv", cp1.mu = "cp1.mu", cp1.tau.inv = "cp1.tau.inv",
  u = "u", u1 = "u1", u2 = "u2", u3 = "u3", w = "w"
)

###########################################################################
# 4. Extract function: preserves your original averaging for arrays
# CSV: col 2 lower CI, col 4 upper CI, col 5 mean, col 12 Rhat
###########################################################################
extract_param <- function(df, p) {
  target <- row_map[[p]]
  names_in_csv <- as.character(df[[1]])
  if (p %in% c("cp1", "cp2", "u", "u1", "u2", "u3", "w")) {
    rows <- grep(paste0("^", target, "\\[[0-9]+\\]$"), names_in_csv)
  } else if (p == "b1") {
    rows <- which(names_in_csv %in% c("b", "b[1]"))
  } else {
    rows <- which(names_in_csv == target)
  }
  if (length(rows) == 0) return(c(mean=NA_real_, lb=NA_real_, ub=NA_real_))
  c(mean = mean(as.numeric(df[rows, 5]), na.rm = TRUE),
    lb   = mean(as.numeric(df[rows, 2]), na.rm = TRUE),
    ub   = mean(as.numeric(df[rows, 4]), na.rm = TRUE))
}

###########################################################################
# 5. Build matrices and convergence flag
###########################################################################
param_names <- names(row_map)
mean_mat <- matrix(NA_real_, I, length(param_names), dimnames=list(NULL,param_names))
lb_mat   <- mean_mat
ub_mat   <- mean_mat
Flag <- rep(NA_integer_, I)

for (i in seq_len(I)) {
  df <- data_frames[[i]]
  rhats <- suppressWarnings(as.numeric(df[[12]]))
  Flag[i] <- if (any(is.finite(rhats))) {
    as.integer(max(rhats, na.rm=TRUE) < 1.5)
  } else NA_integer_
  for (p in param_names) {
    tmp <- extract_param(df, p)
    mean_mat[i,p] <- tmp["mean"]
    lb_mat[i,p] <- tmp["lb"]
    ub_mat[i,p] <- tmp["ub"]
  }
}

###########################################################################
# 6. Metric function
###########################################################################
calc_metrics <- function(est, lb, ub, true) {
  true <- unname(true)
  valid <- is.finite(est) & is.finite(lb) & is.finite(ub)
  if (!any(valid)) return(c(N=0, Mean=NA, Truth=true, Bias=NA, MSE=NA, CP95=NA))
  c(N=sum(valid), Mean=mean(est[valid]), Truth=true,
    Bias=mean(est[valid]-true), MSE=mean((est[valid]-true)^2),
    CP95=mean(lb[valid]<=true & ub[valid]>=true))
}

###########################################################################
# 7. Summary tables (same all-runs vs converged structure)
###########################################################################
params <- intersect(names(truth), colnames(mean_mat))
make_summary <- function(idx) {
  ans <- do.call(rbind, lapply(params, function(p) {
    calc_metrics(mean_mat[idx,p], lb_mat[idx,p], ub_mat[idx,p], truth[p])
  }))
  data.frame(Parameter=params, ans, row.names=NULL, check.names=FALSE)
}
summary_all <- make_summary(rep(TRUE,I))
summary_conv <- make_summary(!is.na(Flag) & Flag==1)

cat("\n================ ALL RUNS ================\n")
print(summary_all, row.names=FALSE, digits=4)
cat("\n=========== FLAG = 1 ONLY ================\n")
print(summary_conv, row.names=FALSE, digits=4)
cat("\n=========== FLAG TABLE ================\n")
print(table(Flag, useNA="ifany"))

###########################################################################
# 7b. Save parameter summaries and convergence flags
###########################################################################
write.csv(summary_all, "summary_all_2rcpcpn_rs.csv", row.names=FALSE)
write.csv(summary_conv, "summary_conv_2rcpcpn_rs.csv", row.names=FALSE)

flag_df <- data.frame(sim_index=file_id, Flag=Flag)
write.csv(flag_df, "convergence_flags_2rcpcpn_rs.csv", row.names=FALSE)


###########################################################################
# 8. DIC and WAIC
###########################################################################
dic_files <- list.files(pattern="^dicwaic_2rcpcpn_rs\\.[0-9]+\\.csv$")
dic_ids <- as.integer(sub("^dicwaic_2rcpcpn_rs\\.([0-9]+)\\.csv$", "\\1", dic_files))
dic_files <- dic_files[order(dic_ids)]
if (length(dic_files)) {
  dicwaic_all <- do.call(rbind, lapply(dic_files, read.csv))
  metrics <- c("DIC_a", "WAIC_a", "DIC_e", "WAIC_e", "DIC_total", "WAIC_total")
  dicwaic_summary <- data.frame(
    Metric=metrics,
    N=sapply(metrics, function(x) sum(is.finite(dicwaic_all[[x]]))),
    Mean=sapply(metrics, function(x) mean(dicwaic_all[[x]],na.rm=TRUE)),
    SD=sapply(metrics, function(x) sd(dicwaic_all[[x]],na.rm=TRUE)),
    row.names=NULL
  )
  cat("\n=========== DIC / WAIC ================\n")
  print(dicwaic_summary, row.names=FALSE, digits=5)
  write.csv(dicwaic_summary, "dicwaic_summary_2rcpcpn_rs.csv", row.names=FALSE)
  dicwaic_all$sim_index <- dic_ids
  write.csv(dicwaic_all, "dicwaic_all_2rcpcpn_rs.csv", row.names=FALSE)
}

# IMPORTANT: For cp1 and cp2, averaging individual CI endpoints follows
# the old script but is NOT a valid population-mean 95% credible interval.
# Thus CP95 for cp1/cp2 is only the old descriptive proxy.
# Proper population-mean CP95 requires averaging cp[i] over subjects
# within EACH posterior draw, then taking posterior quantiles.

###########################################################################
# 9. Save all summary objects for later analysis
###########################################################################
save(summary_all, summary_conv, Flag, file_id,
     mean_mat, lb_mat, ub_mat, truth,
     file="JM1_2rcpcpn_rs_summary.RData")

cat("\nSaved JM1 simulation summaries and convergence results.\n")

###########################################################################
# Save simulation results to CSV files
###########################################################################

write.csv(summary_all,
          "summary_all_2rcpcpn_rs.csv",
          row.names = FALSE)

write.csv(summary_conv,
          "summary_conv_2rcpcpn_rs.csv",
          row.names = FALSE)

write.csv(data.frame(
  Replicate = file_id,
  Flag = Flag
), "convergence_flags_2rcpcpn_rs.csv",
row.names = FALSE)

write.csv(dicwaic_all,
          "dicwaic_all_2rcpcpn_rs.csv",
          row.names = FALSE)

write.csv(dicwaic_summary,
          "dicwaic_summary_2rcpcpn_rs.csv",
          row.names = FALSE)
