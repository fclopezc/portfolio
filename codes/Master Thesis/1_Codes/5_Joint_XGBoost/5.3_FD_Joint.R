#########################################################################+
# XGBoost: FD ###########################################################+
#########################################################################+

# CLEANING CONSOLE ####
cat("/014")
rm(list=ls())
gc()

# 0. General ####

## 0.1 LOADING LIBRARIES ####
source("c_code/0_Libraries.R")
future::plan("multisession", workers = availableCores() - 1)


## 0.2 LOADING DATASET WITH VARIABLES ####

df <- readRDS("a_microdata/temp/Sample_4.rds")
plm::is.pbalanced(df) # check the datastill balance

treatments_int <- c("delta_ROA","delta_Leverage","delta_Market_to_Book",
                    "delta_ROA.Leverage","delta_ROA.Market_to_Book","delta_Leverage.Market_to_Book")

treatments <- treatments_int[1:3]

xvars <- setdiff(names(df), 
                 c("gvkey", "fyear", "delta_RD_to_Assets",treatments_int))


## 0.3 XGBoost function ####

run_dml <- function(ntrees) {
  cat("Running DML with tuning of depth and eta\n")
  
  # Define parameter grid
  param_grid = list(
    "ml_l" = ps(
      max_depth = p_int(lower = 1, upper = 4, trafo = function(x) c(1, 2, 3, 5)[x]),
      eta = p_int(lower = 1, upper = 5, trafo = function(x) c(0.01, 0.05, 0.1, 0.15, 0.2)[x])
    ),
    "ml_m" = ps(
      max_depth = p_int(lower = 1, upper = 4, trafo = function(x) c(1, 2, 3, 5)[x]),
      eta = p_int(lower = 1, upper = 5, trafo = function(x) c(0.01, 0.05, 0.1, 0.15, 0.2)[x])
    )
  )
  
  # Base learner with fixed parameters
  #learner <- lrn("regr.xgboost",nrounds = ntrees,lambda = 1,alpha = 0)
  
  learner <- lrn("regr.xgboost",
                 nrounds = ntrees,
                 early_stopping_rounds = 10,
                 validate = 0.1,
                 lambda = 1,
                 alpha = 0)
  
  # Clone for ml_l and ml_m
  ml_l <- learner$clone()
  ml_m <- learner$clone()
  
  # Create DML object
  dml_plr <- dml_approx_plr$new(dml_data,
                                ml_l = ml_l, ml_m = ml_m, n_folds = 10)
  
  # Tune depth and eta
  set.seed(123)
  dml_plr$tune(
    param_set = param_grid,
    tune_settings = list(
      terminator = trm("evals", n_evals = 10),
      algorithm = tnr("random_search"),
      rsmp_tune = rsmp("cv", folds = 10),
      measure = list("ml_l" = msr("regr.mse"), "ml_m" = msr("regr.mse"))
    ),
    tune_on_folds = FALSE
  )
  
  dml_plr$fit(store_predictions = TRUE)
  
  # Get standard summary
  result_summary <- dml_plr$summary()
  
  # Get tuned parameters
  params_l <- dml_plr$params$ml_l[[dml_plr$data$d_cols]]
  params_m <- dml_plr$params$ml_m[[dml_plr$data$d_cols]]
  
  # Calculate RMSE for nuisance functions
  preds_l <- dml_plr$predictions$ml_l
  preds_m <- dml_plr$predictions$ml_m
  y <- dml_plr$data$data[[dml_plr$data$y_col]]
  d <- dml_plr$data$data[[dml_plr$data$d_cols]]
  
  # RMSE for ml_l (E[Y|X])
  ##rmse_l <- sqrt(mean((y - preds_l)^2))
  rmse_l <- RMSE(preds_l,y)
  # RMSE for ml_m (E[D|X])
  ##rmse_m <- sqrt(mean((d - preds_m)^2))
  rmse_m <- RMSE(preds_m,d)
  
  rmse_model <- as.matrix(dml_plr$model_rmse)
  
  # Create enhanced summary
  enhanced_summary <- data.frame(
    Estimate = result_summary[1, 1],
    Std.Error = result_summary[1, 2],
    t.value = result_summary[1, 3],
    p.value = result_summary[1, 4],
    depth_l = params_l$max_depth,
    eta_l = params_l$eta,
    rmse_l = rmse_l,
    depth_m = params_m$max_depth,
    eta_m = params_m$eta,
    rmse_m = rmse_m,
    rmse_model = rmse_model
  )
  
  print(enhanced_summary)
  beepr::beep(sound = 2)
  gc()
  
  #return(list(model = dml_plr, summary = enhanced_summary))
  return(summary = enhanced_summary)
}


##############################################################################+
# 1. NO INTERACTIONS: 100 #####################################################

## 1.0 Common #####

n_trees = 100

## 1.1 ROA #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments[1],
                                            cluster_cols = "gvkey")

set.seed(123)
result_1 <- run_dml(ntrees=n_trees)
rownames(result_1) <-  c("ROA_100")

## 1.2 Leverage #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments[2],
                                            cluster_cols = "gvkey")

set.seed(123)
result_2 <- run_dml(ntrees=n_trees)
rownames(result_2) <-  c("Leverage_100")

## 1.3 Market-to-Book #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments[3],
                                            cluster_cols = "gvkey")

set.seed(123)
result_3 <- run_dml(ntrees=n_trees)
rownames(result_3) <-  c("MtB_100")

## 1.A Bind variables #####

NoInt_100 <- rbind(result_1,result_2,result_3)

##############################################################################+
# 2. INTERACTIONS: 100 ########################################################

## 2.1 ROA #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[1],
                                            cluster_cols = "gvkey")

set.seed(123)
result_1 <- run_dml(ntrees=n_trees)
rownames(result_1) <-  c("ROA_100")

## 2.2 Leverage #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[2],
                                            cluster_cols = "gvkey")

set.seed(123)
result_2 <- run_dml(ntrees=n_trees)
rownames(result_2) <-  c("Leverage_100")

## 2.3 Market-to-Book #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[3],
                                            cluster_cols = "gvkey")

set.seed(123)
result_3 <- run_dml(ntrees=n_trees)
rownames(result_3) <-  c("MtB_100")

## 2.4 ROA #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[4],
                                            cluster_cols = "gvkey")

set.seed(123)
result_4 <- run_dml(ntrees=n_trees)
rownames(result_4) <-  c("ROA*Leverage_100")

## 2.5 Leverage #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[5],
                                            cluster_cols = "gvkey")

set.seed(123)
result_5 <- run_dml(ntrees=n_trees)
rownames(result_5) <-  c("ROA*MtB_100")

## 2.6 Market-to-Book #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[6],
                                            cluster_cols = "gvkey")

set.seed(123)
result_6 <- run_dml(ntrees=n_trees)
rownames(result_6) <-  c("Leverage*MtB_100")

## 2.A Bind variables #####

Int_100 <- rbind(result_1,result_2,result_3,
                  result_4,result_5,result_6)

##############################################################################+
# 3. NO INTERACTIONS: 300 #####################################################

## 3.0 Common #####

n_trees = 300

## 3.1 ROA #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments[1],
                                            cluster_cols = "gvkey")

set.seed(123)
result_1 <- run_dml(ntrees=n_trees)
rownames(result_1) <-  c("ROA_300")

## 3.2 Leverage #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments[2],
                                            cluster_cols = "gvkey")

set.seed(123)
result_2 <- run_dml(ntrees=n_trees)
rownames(result_2) <-  c("Leverage_300")

## 3.3 Market-to-Book #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments[3],
                                            cluster_cols = "gvkey")

set.seed(123)
result_3 <- run_dml(ntrees=n_trees)
rownames(result_3) <-  c("MtB_300")

## 3.A Bind variables #####

NoInt_300 <- rbind(result_1,result_2,result_3)

##############################################################################+
# 4. INTERACTIONS: 300 ########################################################

## 4.1 ROA #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[1],
                                            cluster_cols = "gvkey")

set.seed(123)
result_1 <- run_dml(ntrees=n_trees)
rownames(result_1) <-  c("ROA_300")

## 4.2 Leverage #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[2],
                                            cluster_cols = "gvkey")

set.seed(123)
result_2 <- run_dml(ntrees=n_trees)
rownames(result_2) <-  c("Leverage_300")

## 4.3 Market-to-Book #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[3],
                                            cluster_cols = "gvkey")

set.seed(123)
result_3 <- run_dml(ntrees=n_trees)
rownames(result_3) <-  c("MtB_300")

## 4.4 ROA #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[4],
                                            cluster_cols = "gvkey")

set.seed(123)
result_4 <- run_dml(ntrees=n_trees)
rownames(result_4) <-  c("ROA*Leverage_300")

## 4.5 Leverage #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[5],
                                            cluster_cols = "gvkey")

set.seed(123)
result_5 <- run_dml(ntrees=n_trees)
rownames(result_5) <-  c("ROA*MtB_300")

## 4.6 Market-to-Book #####

dml_data <- dml_approx_data_from_data_frame(data.table::as.data.table(df),
                                            x_cols = xvars,
                                            y_col = "delta_RD_to_Assets",
                                            d_cols = treatments_int[6],
                                            cluster_cols = "gvkey")

set.seed(123)
result_6 <- run_dml(ntrees=n_trees)
rownames(result_6) <-  c("Leverage*MtB_300")

## 4.A Bind variables #####

Int_300 <- rbind(result_1,result_2,result_3,
                 result_4,result_5,result_6)

# A MERGE RESULTS ######

results <- rbind(NoInt_100,NoInt_300,Int_100,Int_300)



write.csv(results, "e_drafts/results/XGB/7_FD_Joint.csv")
