############################################################################
## Select the same 200 simulation datasets for ALL FOUR model fits
############################################################################

## 1. Correct fit: mixture data fitted with mixture model
mix_dir <- paste0(
  "/Users/Shared/Windows/UCHealth/RA/Project/EPIC-CF/",
  "Analysis_Jiayuan/EPIC_Sim_Results/mixnewJM9_101726"
)

## 2. Correct fit: non-mixture data fitted with non-mixture model
nonmix_dir <- paste0(
  "/Users/Shared/Windows/UCHealth/RA/Project/EPIC-CF/",
  "Analysis_Jiayuan/EPIC_Sim_Results/nonmixnewJM12_101726"
)

## 3. Misspecified fit:
## non-mixture data fitted with mixture model
mix_mis_dir <- paste0(
  "/Users/Shared/Windows/UCHealth/RA/Project/EPIC-CF/",
  "Analysis_Jiayuan/EPIC_Sim_Results/mixnewJM9mis_102526"
)

## 4. Misspecified fit:
## mixture data fitted with non-mixture model
nonmix_mis_dir <- paste0(
  "/Users/Shared/Windows/UCHealth/RA/Project/EPIC-CF/",
  "Analysis_Jiayuan/EPIC_Sim_Results/nonmixnewJM12mis_102526"
)


############################################################################
## Available result files
############################################################################

## Mixture data -> mixture model
mix_files_all <- list.files(
  mix_dir,
  pattern = "^mixJM\\.newresult9\\.[0-9]+\\.csv$"
)

mix_id_all <- as.numeric(
  sub(
    "^mixJM\\.newresult9\\.([0-9]+)\\.csv$",
    "\\1",
    mix_files_all
  )
)


## Non-mixture data -> non-mixture model
nonmix_files_all <- list.files(
  nonmix_dir,
  pattern = "^nonmixJM\\.newresult12\\.[0-9]+\\.csv$"
)

nonmix_id_all <- as.numeric(
  sub(
    "^nonmixJM\\.newresult12\\.([0-9]+)\\.csv$",
    "\\1",
    nonmix_files_all
  )
)


## Non-mixture data -> mixture model (misspecified)
mix_mis_files_all <- list.files(
  mix_mis_dir,
  pattern = "^mixJM\\.newresult9_misspec\\.[0-9]+\\.csv$"
)

mix_mis_id_all <- as.numeric(
  sub(
    "^mixJM\\.newresult9_misspec\\.([0-9]+)\\.csv$",
    "\\1",
    mix_mis_files_all
  )
)


## Mixture data -> non-mixture model (misspecified)
nonmix_mis_files_all <- list.files(
  nonmix_mis_dir,
  pattern = "^nonmixJM\\.newresult12_misspec\\.[0-9]+\\.csv$"
)

nonmix_mis_id_all <- as.numeric(
  sub(
    "^nonmixJM\\.newresult12_misspec\\.([0-9]+)\\.csv$",
    "\\1",
    nonmix_mis_files_all
  )
)


############################################################################
## Simulation IDs available in ALL FOUR model fits
############################################################################

common_id <- Reduce(
  intersect,
  list(
    mix_id_all,
    nonmix_id_all,
    mix_mis_id_all,
    nonmix_mis_id_all
  )
)

common_id <- sort(common_id)


############################################################################
## Use the first 200 simulation IDs common to all four fits
############################################################################

common_id <- head(common_id, 200)

if (length(common_id) < 200) {
  warning(
    "Only ", length(common_id),
    " simulation IDs are available for all four model fits."
  )
}

cat("Number of common simulations:", length(common_id), "\n")

if (length(common_id) > 0) {
  cat(
    "Common simulation ID range:",
    min(common_id), "-", max(common_id), "\n"
  )
}

print(common_id)


############################################################################
## Optional: report how many results are available in each folder
############################################################################

cat("\nNumber available in each fit:\n")
cat("Mixture data -> mixture model:       ", length(mix_id_all), "\n")
cat("Non-mixture data -> non-mixture model:", length(nonmix_id_all), "\n")
cat("Non-mixture data -> mixture model:    ", length(mix_mis_id_all), "\n")
cat("Mixture data -> non-mixture model:    ", length(nonmix_mis_id_all), "\n")
cat("Common to all four:                   ", length(common_id), "\n")




###########################################################################
## Simulation: First 200 Datasets
## Metrics: Mean, Truth, Bias, MSE, CP95, DIC, WAIC, LOOIC
########################################################################### 
setwd(mix_dir)

## Use the same common simulation IDs
file_id <- common_id

files <- paste0(
  "mixJM.newresult9.",
  file_id,
  ".csv"
)

if (!all(file.exists(files))) {
  stop("Some mixture-model result files are missing.")
}

data_frames <- lapply(
  files,
  read.csv,
  check.names = FALSE
)

I <- length(data_frames)

cat("Number of simulations:", I, "\n")
cat("Simulation ID range:",
    min(file_id), "-", max(file_id), "\n")

## 2. True values
truth <- c(
  B1=-0.3, B2=0.3, B3=0.9,
  c10=-3.3, c20=-2.6, c1=0.3, c2=0.3, c3=0.3, c4=-0.05,
  pi1=0.4, pi2=0.6, pi1r=0.4, pi2r=0.6,
  u1.tau.inv=0.25, u2.tau.inv=0.25,
  cp1.mu=9, cp1.tau=1, cp2.mu=15,
  b10=-3.5, b20=-1, b1=0.2, b2=0.3,
  a1=2.5, a2=0.5, ga10=0.5, ga20=-0.1,
  ga11=-0.2, ga12=0.1,
  w1.tau.inv=0.04, w2.tau.inv=0.04
)

## 3. Row indices
row_map <- c(
  B1=1, B2=2, B3=3, c10=4, c20=5,
  c1=6, c2=7, c3=8, c4=9,
  pi1=610, pi2=611, pi1r=612, pi2r=613,
  u1.tau.inv=614, u2.tau.inv=615,
  cp1.mu=616, cp1.tau=617, cp2.mu=NA,
  b10=618, b20=619, b1=620, b2=621,
  a1=622, a2=623, ga10=624, ga20=625,
  ga11=626, ga12=627,
  w1.tau.inv=628, w2.tau.inv=629
)

## 4. Identify posterior summary columns
cn <- colnames(data_frames[[1]])
find_col <- function(pattern) {
  ind <- grep(pattern,cn,ignore.case=TRUE,perl=TRUE)
  if (length(ind)!=1) stop(paste("Cannot identify column:",pattern))
  ind
}
mean_col <- 5
lb_col <- find_col("2\\.5%|lower|l95|q2\\.5")
ub_col <- find_col("97\\.5%|upper|u95|q97\\.5")
rhat_col <- 12
cat("Mean:",cn[mean_col]," Lower:",cn[lb_col],
    " Upper:",cn[ub_col]," Rhat:",cn[rhat_col],"\n")

## 5. Extract posterior summaries and convergence flags
params <- names(row_map)
mean_mat <- matrix(NA_real_,I,length(params),dimnames=list(NULL,params))
lb_mat <- ub_mat <- mean_mat
Flag <- rep(0L,I)

for (i in seq_len(I)) {
  df <- data_frames[[i]]
  rhat <- suppressWarnings(as.numeric(df[[rhat_col]]))
  Flag[i] <- as.integer(any(is.finite(rhat)) &&
                          max(rhat,na.rm=TRUE)<1.3)
  for (p in params) {
    if (p=="cp2.mu") {
      ## Derived population mean: E(cp2) = (E(cp1)+21)/2
      mean_mat[i,p] <- (as.numeric(df[616,mean_col])+21)/2
      lb_mat[i,p] <- (as.numeric(df[616,lb_col])+21)/2
      ub_mat[i,p] <- (as.numeric(df[616,ub_col])+21)/2
    } else {
      r <- row_map[p]
      mean_mat[i,p] <- as.numeric(df[r,mean_col])
      lb_mat[i,p] <- as.numeric(df[r,lb_col])
      ub_mat[i,p] <- as.numeric(df[r,ub_col])
    }
  }
}

## 6. Calculate Mean, Bias, MSE and CP95
calc_metrics <- function(est,lb,ub,true) {
  valid_est <- is.finite(est)
  valid_ci <- is.finite(lb) & is.finite(ub) & lb<=ub
  c(
    Mean=if(any(valid_est)) mean(est[valid_est]) else NA_real_,
    Truth=unname(true),
    Bias=if(any(valid_est)) mean(est[valid_est]-true) else NA_real_,
    MSE=if(any(valid_est)) mean((est[valid_est]-true)^2) else NA_real_,
    CP95=if(any(valid_ci)) mean(lb[valid_ci]<=true &
                                  ub[valid_ci]>=true) else NA_real_
  )
}

## 7. Summarize all and converged simulations
make_summary <- function(idx) {
  result <- do.call(rbind,lapply(params,function(p)
    calc_metrics(mean_mat[idx,p],lb_mat[idx,p],
                 ub_mat[idx,p],truth[p])))
  data.frame(Parameter=params,round(result,3),
             row.names=NULL,check.names=FALSE)
}
summary_all <- make_summary(rep(TRUE,I))
summary_conv <- make_summary(Flag==1)

## 8. Print parameter metrics
cat("\n========== ALL 200 SIMULATIONS ==========\n")
print(summary_all,row.names=FALSE)
cat("\n========== CONVERGED SIMULATIONS ==========\n")
print(summary_conv,row.names=FALSE)
cat("\n========== CONVERGENCE ==========\n")
print(table(factor(Flag,levels=0:1)))
cat("Convergence rate:",round(mean(Flag==1)*100,2),"%\n")

## 9. Export parameter metrics
write.csv(summary_all,"JM9_metrics_first200_all.csv",row.names=FALSE)
write.csv(summary_conv,"JM9_metrics_first200_converged.csv",row.names=FALSE)
write.csv(data.frame(Simulation=file_id,Flag=Flag),
          "JM9_convergence_first200.csv",row.names=FALSE)

###########################################################################
## DIC, WAIC, LOOIC: Same 200 Simulations
###########################################################################
## 10. Read model selection files
criterion_files <- paste0("dicwaic_mixJM9.",file_id,".csv")
missing_files <- criterion_files[!file.exists(criterion_files)]
if (length(missing_files)>0)
  stop("Missing criteria files: ",paste(missing_files,collapse=", "))
dicwaic_list <- lapply(criterion_files,read.csv,check.names=FALSE)
dicwaic_all <- dplyr::bind_rows(dicwaic_list)
if (nrow(dicwaic_all)!=I)
  stop("Expected one criteria row per simulation.")

## 11. Calculate mean DIC, WAIC and LOOIC
metrics <- c("DIC_PA","WAIC_PA","LOOIC_PA",
             "DIC_PE","WAIC_PE","LOOIC_PE",
             "DIC_Total","WAIC_Total","LOOIC_Total")
missing_cols <- setdiff(metrics,names(dicwaic_all))
if (length(missing_cols)>0)
  stop("Missing columns: ",paste(missing_cols,collapse=", "))
mean_results <- sapply(dicwaic_all[metrics],mean,na.rm=TRUE)

## 12. Model selection summary
summary_dicwaic <- data.frame(
  Criterion=c("DIC","WAIC","LOOIC"),
  PA=round(mean_results[c("DIC_PA","WAIC_PA","LOOIC_PA")],3),
  PE=round(mean_results[c("DIC_PE","WAIC_PE","LOOIC_PE")],3),
  Total=round(mean_results[c("DIC_Total","WAIC_Total","LOOIC_Total")],3),
  row.names=NULL
)
cat("\n========== MODEL SELECTION: ALL 200 ==========\n")
print(summary_dicwaic,row.names=FALSE)
cat("\nNumber of valid values per criterion:\n")
print(colSums(is.finite(as.matrix(dicwaic_all[metrics]))))

## 13. Export model selection results
write.csv(summary_dicwaic,"mixJM9_DIC_WAIC_LOOIC_first200.csv",
          row.names=FALSE)




###########################################################################
## Non-Mixture JM12: First 200 Simulations
## Metrics: Mean, Truth, Bias, MSE, CP95
###########################################################################
setwd(nonmix_dir)

## Use EXACTLY the same simulation IDs as the mixture model
file_id <- common_id

files <- paste0(
  "nonmixJM.newresult12.",
  file_id,
  ".csv"
)

if (!all(file.exists(files))) {
  stop("Some non-mixture-model result files are missing.")
}

data_frames <- lapply(
  files,
  read.csv,
  check.names = FALSE
)

I <- length(data_frames)

cat("Number of simulations:", I, "\n")
cat("Simulation ID range:",
    min(file_id), "-", max(file_id), "\n")

## 2. True values
truth <- c(
  B1=-0.3, B2=0.3, B3=0.9,
  c0=-3.3, c1=0.3, c2=0.3, c3=0.3, c4=-0.05,
  u.tau.inv=0.25, cp1.mu=9, cp1.tau=1, cp2.mu=15,
  b0=-3.5, b=0.2, a=2.5,
  ga10=0.5, ga11=-0.2, ga12=0.1,
  w.tau.inv=0.04
)

## 3. Row indices from original JM12 extraction
row_map <- c(
  B1=1, B2=2, B3=3, c0=4,
  c1=5, c2=6, c3=7, c4=8,
  u.tau.inv=1809, cp1.mu=1810, cp1.tau=1811,
  cp2.mu=NA,
  b0=1812, b=1813, a=1814,
  ga10=1815, ga11=1816, ga12=1817,
  w.tau.inv=1818
)

## 4. Identify posterior summary columns
cn <- colnames(data_frames[[1]])
find_col <- function(pattern) {
  ind <- grep(pattern,cn,ignore.case=TRUE,perl=TRUE)
  if (length(ind)!=1) stop(paste("Cannot identify column:",pattern))
  ind
}
mean_col <- 5
lb_col <- find_col("2\\.5%|lower|l95|q2\\.5")
ub_col <- find_col("97\\.5%|upper|u95|q97\\.5")
rhat_col <- 12
cat("Mean:",cn[mean_col]," Lower:",cn[lb_col],
    " Upper:",cn[ub_col]," Rhat:",cn[rhat_col],"\n")

## 5. Extract posterior estimates and convergence flags
params <- names(row_map)
mean_mat <- matrix(NA_real_,I,length(params),dimnames=list(NULL,params))
lb_mat <- ub_mat <- mean_mat
Flag <- rep(0L,I)

for (i in seq_len(I)) {
  df <- data_frames[[i]]
  rhat <- suppressWarnings(as.numeric(df[[rhat_col]]))
  Flag[i] <- as.integer(any(is.finite(rhat)) &&
                          max(rhat,na.rm=TRUE)<1.3)
  for (p in params) {
    if (p=="cp2.mu") {
      ## Derived marginal population mean of second change point
      mean_mat[i,p] <- (as.numeric(df[1810,mean_col])+21)/2
      lb_mat[i,p] <- (as.numeric(df[1810,lb_col])+21)/2
      ub_mat[i,p] <- (as.numeric(df[1810,ub_col])+21)/2
    } else {
      r <- row_map[p]
      mean_mat[i,p] <- as.numeric(df[r,mean_col])
      lb_mat[i,p] <- as.numeric(df[r,lb_col])
      ub_mat[i,p] <- as.numeric(df[r,ub_col])
    }
  }
}

## 6. Calculate simulation metrics
calc_metrics <- function(est,lb,ub,true) {
  valid_est <- is.finite(est)
  valid_ci <- is.finite(lb) & is.finite(ub) & lb<=ub
  c(
    Mean=if(any(valid_est)) mean(est[valid_est]) else NA_real_,
    Truth=unname(true),
    Bias=if(any(valid_est)) mean(est[valid_est]-true) else NA_real_,
    MSE=if(any(valid_est)) mean((est[valid_est]-true)^2) else NA_real_,
    CP95=if(any(valid_ci)) mean(lb[valid_ci]<=true &
                                  ub[valid_ci]>=true) else NA_real_
  )
}

## 7. Summarize all and converged simulations
make_summary <- function(idx) {
  result <- do.call(rbind,lapply(params,function(p)
    calc_metrics(mean_mat[idx,p],lb_mat[idx,p],
                 ub_mat[idx,p],truth[p])))
  data.frame(Parameter=params,round(result,3),
             row.names=NULL,check.names=FALSE)
}
summary_all <- make_summary(rep(TRUE,I))
summary_conv <- make_summary(Flag==1)

## 8. Print parameter results
cat("\n========== ALL 200 SIMULATIONS ==========\n")
print(summary_all,row.names=FALSE)
cat("\n========== CONVERGED SIMULATIONS ==========\n")
print(summary_conv,row.names=FALSE)
cat("\n========== CONVERGENCE ==========\n")
print(table(factor(Flag,levels=0:1)))
cat("Convergence rate:",round(mean(Flag==1)*100,2),"%\n")

## 9. Export parameter metrics
write.csv(summary_all,"nonmixJM12_metrics_first200_all.csv",row.names=FALSE)
write.csv(summary_conv,"nonmixJM12_metrics_first200_converged.csv",row.names=FALSE)
write.csv(data.frame(Simulation=file_id,Flag=Flag),
          "nonmixJM12_convergence_first200.csv",row.names=FALSE)

###########################################################################
## DIC, WAIC, LOOIC: Same 200 Simulations
###########################################################################
## 10. Read model selection files
criterion_files <- paste0("dicwaic_nonmixJM12.",file_id,".csv")
missing_files <- criterion_files[!file.exists(criterion_files)]
if (length(missing_files)>0)
  stop("Missing criteria files: ",paste(missing_files,collapse=", "))
dicwaic_list <- lapply(criterion_files,read.csv,check.names=FALSE)
dicwaic_all <- dplyr::bind_rows(dicwaic_list)
if (nrow(dicwaic_all)!=I)
  stop("Expected one criteria row per simulation.")

## 11. Calculate mean DIC, WAIC and LOOIC
metrics <- c("DIC_PA","WAIC_PA","LOOIC_PA",
             "DIC_PE","WAIC_PE","LOOIC_PE",
             "DIC_Total","WAIC_Total","LOOIC_Total")
missing_cols <- setdiff(metrics,names(dicwaic_all))
if (length(missing_cols)>0)
  stop("Missing columns: ",paste(missing_cols,collapse=", "))
mean_results <- sapply(dicwaic_all[metrics],mean,na.rm=TRUE)

## 12. Model selection summary
summary_dicwaic <- data.frame(
  Criterion=c("DIC","WAIC","LOOIC"),
  PA=round(mean_results[c("DIC_PA","WAIC_PA","LOOIC_PA")],3),
  PE=round(mean_results[c("DIC_PE","WAIC_PE","LOOIC_PE")],3),
  Total=round(mean_results[c("DIC_Total","WAIC_Total","LOOIC_Total")],3),
  row.names=NULL
)
cat("\n========== MODEL SELECTION: ALL 200 ==========\n")
print(summary_dicwaic,row.names=FALSE)
cat("\nNumber of valid values per criterion:\n")
print(colSums(is.finite(as.matrix(dicwaic_all[metrics]))))

## 13. Export model selection results
write.csv(summary_dicwaic,"nonmixJM12_DIC_WAIC_LOOIC_first200.csv",
          row.names=FALSE)




############################################################################
## Helper function for misspecification metrics
############################################################################
calc_metrics_mis <- function(est, lb, ub, true) {
  valid_est <- is.finite(est)
  valid_ci <- is.finite(lb) & is.finite(ub) & lb <= ub
  
  if (!is.finite(true)) {
    return(c(
      Mean=if(any(valid_est)) mean(est[valid_est]) else NA_real_,
      Truth=NA_real_, Bias=NA_real_, MSE=NA_real_, CP95=NA_real_
    ))
  }
  
  c(
    Mean=if(any(valid_est)) mean(est[valid_est]) else NA_real_,
    Truth=unname(true),
    Bias=if(any(valid_est)) mean(est[valid_est]-true) else NA_real_,
    MSE=if(any(valid_est)) mean((est[valid_est]-true)^2) else NA_real_,
    CP95=if(any(valid_ci)) mean(lb[valid_ci] <= true &
                                  ub[valid_ci] >= true) else NA_real_
  )
}

############################################################################
## 1. NON-MIXTURE DATA -> MIXTURE MODEL
## mixJM.newresult9_misspec.<ID>.csv
############################################################################
setwd(mix_mis_dir)

file_id <- common_id
files <- paste0("mixJM.newresult9_misspec.", file_id, ".csv")

if (!all(file.exists(files))) {
  stop("Some mixture-model misspecification result files are missing.")
}

data_frames <- lapply(files, read.csv, check.names=FALSE)
I <- length(data_frames)

cat("\n========== NON-MIXTURE DATA -> MIXTURE MODEL ==========\n")
cat("Number of simulations:", I, "\n")
cat("Simulation ID range:", min(file_id), "-", max(file_id), "\n")

## Truth under non-mixture DGM
truth <- c(
  B1=-0.3, B2=0.3, B3=0.9,
  c10=-3.3, c20=NA,
  c1=0.3, c2=0.3, c3=0.3, c4=-0.05,
  pi1=1, pi2=0, pi1r=1, pi2r=0,
  u1.tau.inv=0.25, u2.tau.inv=NA,
  cp1.mu=9, cp1.tau=1, cp2.mu=15,
  b10=-3.5, b20=NA,
  b1=0.2, b2=NA,
  a1=2.5, a2=NA,
  ga10=0.5, ga20=NA,
  ga11=-0.2, ga12=0.1,
  w1.tau.inv=0.04, w2.tau.inv=NA
)

## Same row map as mixture JM9
row_map <- c(
  B1=1, B2=2, B3=3, c10=4, c20=5,
  c1=6, c2=7, c3=8, c4=9,
  pi1=610, pi2=611, pi1r=612, pi2r=613,
  u1.tau.inv=614, u2.tau.inv=615,
  cp1.mu=616, cp1.tau=617, cp2.mu=NA,
  b10=618, b20=619, b1=620, b2=621,
  a1=622, a2=623, ga10=624, ga20=625,
  ga11=626, ga12=627,
  w1.tau.inv=628, w2.tau.inv=629
)

cn <- colnames(data_frames[[1]])

find_col <- function(pattern) {
  ind <- grep(pattern, cn, ignore.case=TRUE, perl=TRUE)
  if (length(ind) != 1) stop(paste("Cannot identify column:", pattern))
  ind
}

mean_col <- 5
lb_col <- find_col("2\\.5%|lower|l95|q2\\.5")
ub_col <- find_col("97\\.5%|upper|u95|q97\\.5")
rhat_col <- 12

params <- names(row_map)
mean_mat <- matrix(NA_real_, I, length(params), dimnames=list(NULL, params))
lb_mat <- ub_mat <- mean_mat
Flag <- rep(0L, I)

for (i in seq_len(I)) {
  df <- data_frames[[i]]
  rhat <- suppressWarnings(as.numeric(df[[rhat_col]]))
  Flag[i] <- as.integer(any(is.finite(rhat)) &&
                          max(rhat, na.rm=TRUE) < 1.3)
  
  for (p in params) {
    if (p == "cp2.mu") {
      mean_mat[i,p] <- (as.numeric(df[616,mean_col]) + 21) / 2
      lb_mat[i,p]   <- (as.numeric(df[616,lb_col]) + 21) / 2
      ub_mat[i,p]   <- (as.numeric(df[616,ub_col]) + 21) / 2
    } else {
      r <- row_map[p]
      mean_mat[i,p] <- as.numeric(df[r,mean_col])
      lb_mat[i,p]   <- as.numeric(df[r,lb_col])
      ub_mat[i,p]   <- as.numeric(df[r,ub_col])
    }
  }
}

make_summary_mis <- function(idx) {
  result <- do.call(rbind, lapply(params, function(p)
    calc_metrics_mis(
      mean_mat[idx,p],
      lb_mat[idx,p],
      ub_mat[idx,p],
      truth[p]
    )
  ))
  
  data.frame(
    Parameter=params,
    round(result,3),
    row.names=NULL,
    check.names=FALSE
  )
}

summary_all_mixmis <- make_summary_mis(rep(TRUE,I))
summary_conv_mixmis <- make_summary_mis(Flag==1)

cat("\n========== ALL 200 SIMULATIONS ==========\n")
print(summary_all_mixmis, row.names=FALSE)

cat("\n========== CONVERGED SIMULATIONS ==========\n")
print(summary_conv_mixmis, row.names=FALSE)

cat("\n========== CONVERGENCE ==========\n")
print(table(factor(Flag, levels=0:1)))
cat("Convergence rate:", round(mean(Flag==1)*100,2), "%\n")

write.csv(
  summary_all_mixmis,
  "mixJM9_misspec_metrics_first200_all.csv",
  row.names=FALSE
)

write.csv(
  summary_conv_mixmis,
  "mixJM9_misspec_metrics_first200_converged.csv",
  row.names=FALSE
)

write.csv(
  data.frame(Simulation=file_id, Flag=Flag),
  "mixJM9_misspec_convergence_first200.csv",
  row.names=FALSE
)

############################################################################
## 2. MIXTURE DATA -> NON-MIXTURE MODEL
## nonmixJM.newresult12_misspec.<ID>.csv
############################################################################
setwd(nonmix_mis_dir)

file_id <- common_id
files <- paste0("nonmixJM.newresult12_misspec.", file_id, ".csv")

if (!all(file.exists(files))) {
  stop("Some non-mixture-model misspecification result files are missing.")
}

data_frames <- lapply(files, read.csv, check.names=FALSE)
I <- length(data_frames)

cat("\n========== MIXTURE DATA -> NON-MIXTURE MODEL ==========\n")
cat("Number of simulations:", I, "\n")
cat("Simulation ID range:", min(file_id), "-", max(file_id), "\n")

## Truth under mixture DGM
## Parameters with no single corresponding truth are set to NA.
truth <- c(
  B1=-0.3, B2=0.3, B3=0.9,
  c0=NA,
  c1=0.3, c2=0.3, c3=0.3, c4=-0.05,
  u.tau.inv=0.25,
  cp1.mu=9, cp1.tau=1, cp2.mu=15,
  b0=NA, b=NA, a=NA,
  ga10=NA,
  ga11=-0.2, ga12=0.1,
  w.tau.inv=0.04
)

## Same row map as non-mixture JM12
row_map <- c(
  B1=1, B2=2, B3=3, c0=4,
  c1=5, c2=6, c3=7, c4=8,
  u.tau.inv=1809,
  cp1.mu=1810, cp1.tau=1811, cp2.mu=NA,
  b0=1812, b=1813, a=1814,
  ga10=1815, ga11=1816, ga12=1817,
  w.tau.inv=1818
)

cn <- colnames(data_frames[[1]])

find_col <- function(pattern) {
  ind <- grep(pattern, cn, ignore.case=TRUE, perl=TRUE)
  if (length(ind) != 1) stop(paste("Cannot identify column:", pattern))
  ind
}

mean_col <- 5
lb_col <- find_col("2\\.5%|lower|l95|q2\\.5")
ub_col <- find_col("97\\.5%|upper|u95|q97\\.5")
rhat_col <- 12

params <- names(row_map)
mean_mat <- matrix(NA_real_, I, length(params), dimnames=list(NULL, params))
lb_mat <- ub_mat <- mean_mat
Flag <- rep(0L, I)

for (i in seq_len(I)) {
  df <- data_frames[[i]]
  rhat <- suppressWarnings(as.numeric(df[[rhat_col]]))
  Flag[i] <- as.integer(any(is.finite(rhat)) &&
                          max(rhat, na.rm=TRUE) < 1.3)
  
  for (p in params) {
    if (p == "cp2.mu") {
      mean_mat[i,p] <- (as.numeric(df[1810,mean_col]) + 21) / 2
      lb_mat[i,p]   <- (as.numeric(df[1810,lb_col]) + 21) / 2
      ub_mat[i,p]   <- (as.numeric(df[1810,ub_col]) + 21) / 2
    } else {
      r <- row_map[p]
      mean_mat[i,p] <- as.numeric(df[r,mean_col])
      lb_mat[i,p]   <- as.numeric(df[r,lb_col])
      ub_mat[i,p]   <- as.numeric(df[r,ub_col])
    }
  }
}

make_summary_mis <- function(idx) {
  result <- do.call(rbind, lapply(params, function(p)
    calc_metrics_mis(
      mean_mat[idx,p],
      lb_mat[idx,p],
      ub_mat[idx,p],
      truth[p]
    )
  ))
  
  data.frame(
    Parameter=params,
    round(result,3),
    row.names=NULL,
    check.names=FALSE
  )
}

summary_all_nonmixmis <- make_summary_mis(rep(TRUE,I))
summary_conv_nonmixmis <- make_summary_mis(Flag==1)

cat("\n========== ALL 200 SIMULATIONS ==========\n")
print(summary_all_nonmixmis, row.names=FALSE)

cat("\n========== CONVERGED SIMULATIONS ==========\n")
print(summary_conv_nonmixmis, row.names=FALSE)

cat("\n========== CONVERGENCE ==========\n")
print(table(factor(Flag, levels=0:1)))
cat("Convergence rate:", round(mean(Flag==1)*100,2), "%\n")

write.csv(
  summary_all_nonmixmis,
  "nonmixJM12_misspec_metrics_first200_all.csv",
  row.names=FALSE
)

write.csv(
  summary_conv_nonmixmis,
  "nonmixJM12_misspec_metrics_first200_converged.csv",
  row.names=FALSE
)

write.csv(
  data.frame(Simulation=file_id, Flag=Flag),
  "nonmixJM12_misspec_convergence_first200.csv",
  row.names=FALSE
)