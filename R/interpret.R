#' Interpret model output
#'
#' Provides simple interpretations of regression coefficients, Cronbach's
#' alpha, and Bayesian Markov Chain Monte Carlo diagnostics from assess, alpha, and
#' Bayes function classes. The interpretations describe coefficients and significance
#' values as well as modifying item scales. The interpretations are text comments associated
#' with specific parameters of the various analyses.
#'
#' @param object alpha, assess, and Bayes class objects: alpha, ITS, DID, linear (ols) or logistic models, npv,
#' and Dx and target (Bayes diagnostics and target setting).
#' @param digits a non-null value for digits specifies the minimum number of significant digits
#' to be printed in values. The default, NULL, uses 3. Non-integer values will be rounded down,
#' and only values greater than or equal to 1 and no greater than 22 are accepted.
#'
#' @return a list with interpretations of Cronbach's alpha scales, regression model results, or MCMC diagnostics.
#' @export
#'
#' @seealso [print.interpret()], [itsEffect()] for formatted interpret print classes such as
#' Interrupted Time Series effects calculated for 'Summary 1', 'Summary 2', etc.
#'
#' @examples
#' # Interpret Cronbach's alpha
#' interpret(alpha(items=c("i1","i2","i3","i4","i5"), data=cas))
#'
#' # interpret a standard linear (OLS) regression
#' hos1 <- assess(formula=survey ~ program + month, data=hosprog, regression= "ols")
#' interpret(hos1)$model
#'
#' # interpret a differences-in-differences model
#' hos2 <- assess(formula=survey ~ ., data=hosprog, intervention = "program",
#' int.time="month", treatment = 5, did="two", newdata=TRUE)
#' interpret(hos2)$did  #interpret(hos2) also runs, returns ITS results if present
#'
#' # interpret an interrupted time series model
#' hos3 <- assess(formula=survey ~ ., data=hosprog, intervention = "program",
#' int.time="month", its="two", interrupt = 5)
#' interpret(hos3)$its
#'
#' # interpret Bayesian MCMC diagnostics
#' blos1 <- Bayes(losmcmc, y="Dx", parameter="muOfY")
#' interpret(blos1$Diagnostics, digits=5)
#'
#' # interpret NPV results
#' project1 <- npv(rate=0.15, invest=1000000, future=c(750000, 500000, 250000, 200000, 100000),
#' maxrate = 0.40, step = 0.01)
#' print(interpret(project1))
#'

interpret <- function(object, digits=NULL) {

  if(any(class(object) %in% c("alpha","assess", "Dx", "target", "npv")) == FALSE) {stop("Error: Expecting 'alpha', 'assess', 'Dx', or 'target' class object.")}
  # Sets "assess" return objects to NULL for model, DID, ITS
  model <- NULL; did <- NULL; its <- NULL
  #Set default digits == 3
  if(is.null(digits)) {
    digits <- 3
  }

  #alpha objects
  if("alpha" %in% class(object) ) {
    #Alpha cutoff levels
    if (object$Scale.Statistics$alpha < 0.6) alpha_rank <- "'non-acceptable'"
    if (object$Scale.Statistics$alpha >= 0.6) alpha_rank <- "'acceptable'"
    if (object$Scale.Statistics$alpha >= 0.7) alpha_rank <- "'good'"
    if (object$Scale.Statistics$alpha >= 0.8) alpha_rank <- "'very good'"
    if (object$Scale.Statistics$alpha >= 0.9) alpha_rank <- "'excellent'"
    #Items that are deleted
    num_del_items <- length(names(which(object$Item.Deleted$alpha.item.deleted > object$Scale.Statistics$alpha)))
    if (num_del_items == 0) {
      delete_items <- "No item removal"
    } else {
      delete_items <- names(which(object$Item.Deleted$alpha.item.deleted > object$Scale.Statistics$alpha))
    }
    #Interpretations
    alpha_overall <- paste0("Your ", object$Scale.Statistics$Items, " item scale has a Cronbach\'s alpha of ",
                            signif(object$Scale.Statistics$alpha, digits), ". ", "This is \ngenerally considered as being in the ",
                            alpha_rank, " range.")
    descriptives <- paste0("The scale mean is ", signif(object$Scale.Statistics$Overall.Mean, digits),
                           " and has a standard deviation of ", signif(object$Scale.Statistics$Overall.SD, digits),
                           ".")
    deleted <- paste0("Removing one of these item(s): ", paste(delete_items,collapse=", "),
                      ", can improve the Cronbach\'s \nalpha in a new scale to a higher level than the current alpha \nbased on all items.")
    excluded <- paste0(object$Sample.N$Excluded," row(s) of data excluded from the analysis because of missing \ndata.")
  }
  #Determine which objects are returned
  if(any(class(object) %in% c("alpha"))) interpret_type <- "alpha"
  if(any(class(object) %in% c("assess"))) interpret_type <- "assess"
  if(any(class(object) %in% c("Dx"))) interpret_type <- "Dx"
  if(any(class(object) %in% c("target"))) interpret_type <- "target"
  if(any(class(object) %in% c("npv"))) interpret_type <- "npv"

  # OLS model #
  if("assess" %in% class(object) ) {
    if(object$analysis_type$regression_type == "ols") {
      Y_var_ols <- all.vars(object$formula$primary_formula)[1]
      intercept_col <- grep("Intercept", row.names(summary(object$model)[["coefficients"]]) )
      if(length(which(summary(object$model)[["coefficients"]][-intercept_col, "Pr(>|t|)"] < .05)) > 0) {
        ols_sig_b <- names(which(summary(object$model)[["coefficients"]][-intercept_col, "Pr(>|t|)"] < .05))
      } else {
        ols_sig_b <- "No significant coefficients in your model at the 0.05 alpha level."
      }
      # Determine if there was an increase or decrease in coefficients
      if(length(intersect(names(which(summary(object$model)[["coefficients"]][-intercept_col, "Estimate"] > 0 )), ols_sig_b) > 0)) {
        ols_sig_increase <- intersect(names(which(summary(object$model)[["coefficients"]][-intercept_col, "Estimate"] > 0 )), ols_sig_b)
      } else {
        ols_sig_increase <- "No positive coefficients in your model were significant."
      }
      #Decrease
      if(length(intersect(names(which(summary(object$model)[["coefficients"]][-intercept_col, "Estimate"] < 0 )), ols_sig_b) > 0)) {
        ols_sig_decrease <- intersect(names(which(summary(object$model)[["coefficients"]][-intercept_col, "Estimate"] < 0 )), ols_sig_b)
      } else {
        ols_sig_decrease <- "No negative coefficients in your model were significant."
      }
      ols_r2 <- summary(object$model)$r.squared
      #OLS interpretations
      introduction <- c("These estimates tell you about the relationship between the \nindependent variables and the dependent variable. These estimates \ntell the amount of change in outcome scores that would be \npredicted by a 1 unit increase in the predictor.")
      all_significant <- paste0("The following predictor variable(s) have coefficient(s) \nsignificantly different from 0 using an alpha of 0.05:\n", paste(ols_sig_b, collapse=", "))
      positive_beta <- paste0("For every 1 unit increase in these predictor variables,\n", Y_var_ols, " is predicted to increase by the value of the \ncoefficient, holding all other variables constant. The following \npredictor variable(s) have positive coefficient(s) that \nincrease the predicted value of the outcome: \n", paste(ols_sig_increase, collapse=", "))
      negative_beta <- paste0("For every 1 unit increase in these predictor variables,\n", Y_var_ols, " is predicted to decrease by the value of the \ncoefficient, holding all other variables constant. The following \npredictor variable(s) have negative coefficient(s) that \ndecrease the predicted value of the outcome: \n", paste(ols_sig_decrease, collapse=", "))
      R2 <- paste0("R-Squared (R2) is the proportion of variance in the dependent \nvariable which can be predicted from the independent \nvariable(s). For example, if R2 = 0.50, 50% of the variance \nin test scores can be predicted from the 5 variables. R2 >= 0.80 \nmay be at a level to reliably make individual predictions. \nLower R2 may be helpful in group level predictions. And low R2 can \nstill be adequate for hypothesis testing. The R2 is ", signif(ols_r2, digits), ".")
    }
  }
  # Logistic model #

  #Length of non intercept sig predictors
  if("assess" %in% class(object) ) {
    if(object$analysis_type$regression_type == "logistic") {
      intercept_column <- grep("Intercept", row.names(summary(object$model)[["coefficients"]]) )
      sig_cov <- names(which(summary(object$model)[["coefficients"]][, "Pr(>|z|)"][-intercept_column] < .05))
      sig_increase <- names(which((summary(object$model)[["coefficients"]][, "Pr(>|z|)"] < .05)[-intercept_column] & (summary(object$model)[["coefficients"]][, "Estimate"] > 0)[-intercept_column] ))
      sig_decrease <- names(which((summary(object$model)[["coefficients"]][, "Pr(>|z|)"] < .05)[-intercept_column] & (summary(object$model)[["coefficients"]][, "Estimate"] < 0)[-intercept_column] ))
    }
  }

  if("assess" %in% class(object) ) {
    if(object$analysis_type$regression_type == "logistic") {
      Y_var_log <- all.vars(object$formula$primary_formula)[1]
      intercept_col <- grep("Intercept", row.names(summary(object$model)[["coefficients"]]) )
      if(length(sig_cov) != 0) {
        log_sig_b <- sig_cov
      }
      if(length(sig_cov) == 0) {
        log_sig_b <- "No significant coefficients in your model at the 0.05 alpha level."
      }
      # Determine if there was an increase or decrease in coefficients
      #Increased
      if(length(sig_increase) != 0) {
        log_sig_increase <- intersect(names(which(summary(object$model)[["coefficients"]][, "Estimate"] > 0 )), log_sig_b)
      }
      if(length(sig_increase) == 0) {
        log_sig_increase <- "No positive coefficients in your model were significant."
      }
      #Decrease
      if(length(sig_decrease) != 0) {
        log_sig_decrease <- intersect(names(which(summary(object$model)[["coefficients"]][, "Estimate"] < 0 )), log_sig_b)
      }
      if(length(sig_decrease) == 0) {
        log_sig_decrease <- "No negative coefficients in your model were significant."
      }
      #Get odds ratios for those that increased/decreased
      #Increased
      if(length(sig_increase) != 0) {
      or_res_inc <- exp(object$model[["coefficients"]])[log_sig_increase]
      }
      #Decreased
      if(length(sig_decrease) != 0) {
        or_res_dec <- exp(object$model[["coefficients"]])[log_sig_decrease]
      }
      ## Functions to get increased/decreased % change in odds
      #Increased
      fncIncOdds <- function(y, digits) {
        if(y > 1) {
          tmp_out <- paste0("(", signif((y - 1) * 100, digits), "% increased odds or odds are ", signif(y, digits), " times higher", ")" )
        }
      }
      #Decreased odds
      fncDecOdds <- function(y, digits) {
        if(y < 1) {
          tmp_out <- paste0("(", signif((1 - y) * 100, digits), "% decreased odds", ")" )
        }
      }
      #Increased odds
      if(length(sig_increase) > 0) {
        oddsr1 <- sapply(or_res_inc, FUN=fncIncOdds, digits=digits)
        odds_increase_text <- paste(names(oddsr1), oddsr1, collapse= "\n")
      } else {
        odds_increase_text <- log_sig_increase
      }
      #Decreased odds
      if(length(sig_decrease) > 0) {
        oddsr2 <- sapply(or_res_dec, FUN=fncDecOdds, digits=digits)
        odds_decrease_text <- paste(names(oddsr2), oddsr2, collapse= "\n")
      } else {
        odds_decrease_text <- log_sig_decrease
      }

      #c-statitic/AUC
      fncAUCham <- function(assess_model) {
        # Get model
        fit1 <- assess_model$model
        # Get Y
        obs_y <- fit1$y
        # Model predictions
        preds <- predict(fit1, type = "response")
        # final model data
        final_df <- na.omit(data.frame(obs_y = obs_y, preds = preds))
        # Get observed and predicted Y
        obsY <- final_df$obs_y
        predY   <- final_df$preds
        # order predictions
        o <- order(predY, decreasing = TRUE)
        obsY <- obsY[o]
        # cumsum preds
        truepos <- cumsum(obsY == 1)
        falsepos <- cumsum(obsY == 0)
        # true and false positives
        tprate <- c(0, truepos / sum(obsY == 1))
        fprate <- c(0, falsepos / sum(obsY == 0))
        # AUC using the trapezoidal rule
        cstat <- sum(diff(fprate) * (tprate[-1] + tprate[-length(tprate)]) / 2)
        return(cstat)
      }
      #Get c-stat from model
      log_model_auc <- fncAUCham(object)

      #Logistic interpretations
      introduction <- c("These estimates tell you about the relationship between the \nindependent variables and the dependent variable. These estimates \ntell the amount of change in outcome scores that would be \npredicted by a 1 unit increase in the predictor.")
      all_significant <- paste0("The following predictor variable(s) have coefficient(s) \nsignificantly different from 0 using an alpha of 0.05:\n", paste(log_sig_b, collapse=", "))
      positive_beta <- paste0("For every 1 unit increase in these predictor variables,\n", Y_var_log, " is predicted to increase by the value of the \ncoefficient, holding all other variables constant. The following \npredictor variable(s) have positive coefficient(s) that \nincrease the predicted value and odds of the outcome: \n", odds_increase_text)
      negative_beta <- paste0("For every 1 unit increase in these predictor variables,\n", Y_var_log, " is predicted to decrease by the value of the \ncoefficient, holding all other variables constant. The following \npredictor variable(s) have negative coefficient(s) that \ndecrease the predicted value and odds of the outcome: \n", odds_decrease_text)
      R2 <- paste0("C-statistic/AUC. The probability of concordance is identical \nto the AUC. It computes all possible pairs of subjects \n(response=1 vs. response=0). The index is the proportion of such \npairs with the responder having a higher predicted probability of \nresponse than the nonresponder. The C-statistic/AUC is ", signif(log_model_auc, digits), ".")
    }
  }

  #############
  ## Poisson ##
  #############
  #Length of non intercept sig predictors
  if("assess" %in% class(object) ) {
    if(object$analysis_type$regression_type == "poisson") {
      intercept_column <- grep("Intercept", row.names(summary(object$model)[["coefficients"]]) )
      sig_cov <- names(which(summary(object$model)[["coefficients"]][, "Pr(>|z|)"][-intercept_column] < .05))
      sig_increase <- names(which((summary(object$model)[["coefficients"]][, "Pr(>|z|)"] < .05)[-intercept_column] & (summary(object$model)[["coefficients"]][, "Estimate"] > 0)[-intercept_column] ))
      sig_decrease <- names(which((summary(object$model)[["coefficients"]][, "Pr(>|z|)"] < .05)[-intercept_column] & (summary(object$model)[["coefficients"]][, "Estimate"] < 0)[-intercept_column] ))
    }
  }

  if("assess" %in% class(object) ) {
    if(object$analysis_type$regression_type == "poisson") {
      Y_var_log <- all.vars(object$formula$primary_formula)[1]
      intercept_col <- grep("Intercept", row.names(summary(object$model)[["coefficients"]]) )
      if(length(sig_cov) != 0) {
        log_sig_b <- sig_cov
      }
      if(length(sig_cov) == 0) {
        log_sig_b <- "No significant coefficients in your model at the 0.05 alpha level."
      }
      # Determine if there was an increase or decrease in coefficients
      #Increased
      if(length(sig_increase) != 0) {
        log_sig_increase <- intersect(names(which(summary(object$model)[["coefficients"]][, "Estimate"] > 0 )), log_sig_b)
      }
      if(length(sig_increase) == 0) {
        log_sig_increase <- "No positive coefficients in your model were significant."
      }
      #Decrease
      if(length(sig_decrease) != 0) {
        log_sig_decrease <- intersect(names(which(summary(object$model)[["coefficients"]][, "Estimate"] < 0 )), log_sig_b)
      }
      if(length(sig_decrease) == 0) {
        log_sig_decrease <- "No negative coefficients in your model were significant."
      }
      #Get odds ratios for those that increased/decreased
      #Increased
      if(length(sig_increase) != 0) {
        or_res_inc <- exp(object$model[["coefficients"]])[log_sig_increase]
      }
      #Decreased
      if(length(sig_decrease) != 0) {
        or_res_dec <- exp(object$model[["coefficients"]])[log_sig_decrease]
      }
      ## Functions to get increased/decreased % change in odds
      #Increased
      fncIncIR <- function(y, digits) {
        if(y > 1) {
          tmp_out <- paste0("(", signif((y - 1) * 100, digits), "% increased incidence rate (IR) or IRs are ", signif(y, digits), " times higher", ")" )
        }
      }
      #Decreased odds
      fncDecIR <- function(y, digits) {
        if(y < 1) {
          tmp_out <- paste0("(", signif((1 - y) * 100, digits), "% decreased incidence rate", ")" )
        }
      }
      #Increased odds
      if(length(sig_increase) > 0) {
        oddsr1 <- sapply(or_res_inc, FUN=fncIncIR, digits=digits)
        odds_increase_text <- paste(names(oddsr1), oddsr1, collapse= "\n")
      } else {
        odds_increase_text <- log_sig_increase
      }
      #Decreased odds
      if(length(sig_decrease) > 0) {
        oddsr2 <- sapply(or_res_dec, FUN=fncDecIR, digits=digits)
        odds_decrease_text <- paste(names(oddsr2), oddsr2, collapse= "\n")
      } else {
        odds_decrease_text <- log_sig_decrease
      }

      #Poisson interpretations
      introduction <- c("These estimates tell you about the relationship between the \nindependent variables and the dependent variable. These estimates \ntell the amount of change in outcome scores that would be \npredicted by a 1 unit increase in the predictor.")
      all_significant <- paste0("The following predictor variable(s) have coefficient(s) \nsignificantly different from 0 using an alpha of 0.05:\n", paste(log_sig_b, collapse=", "))
      positive_beta <- paste0("For every 1 unit increase in these predictor variables,\n", Y_var_log, " is predicted to increase by the value of the \ncoefficient, holding all other variables constant. The following \npredictor variable(s) have positive coefficient(s) that \nincrease the predicted value and incidence rate of the outcome: \n", odds_increase_text)
      negative_beta <- paste0("For every 1 unit increase in these predictor variables,\n", Y_var_log, " is predicted to decrease by the value of the \ncoefficient, holding all other variables constant. The following \npredictor variable(s) have negative coefficient(s) that \ndecrease the predicted value and incidence rate of the outcome: \n", odds_decrease_text)
      R2 <- "There is no R2 or C-statistic (AUC) information provided."
    }
  }

  #############
  ## Cox PH  ##
  #############

  #Length of sig predictors
  if("assess" %in% class(object) ) {
    if(object$analysis_type$regression_type == "coxph") {
      sig_cov <- names(which(summary(object$model)[["coefficients"]][, "Pr(>|z|)"] < .05))
      sig_increase <- names(which((summary(object$model)[["coefficients"]][, "Pr(>|z|)"] < .05) & (summary(object$model)[["coefficients"]][, "coef"] > 0) ))
      sig_decrease <- names(which((summary(object$model)[["coefficients"]][, "Pr(>|z|)"] < .05) & (summary(object$model)[["coefficients"]][, "coef"] < 0) ))
    }
  }

  if("assess" %in% class(object) ) {
    if(object$analysis_type$regression_type == "coxph") {
      Y_var_log <- all.vars(object$formula$primary_formula)[1]
      if(length(sig_cov) != 0) {
        log_sig_b <- sig_cov
      }
      if(length(sig_cov) == 0) {
        log_sig_b <- "No significant coefficients in your model at the 0.05 alpha level."
      }
      # Determine if there was an increase or decrease in coefficients
      #Increased
      if(length(sig_increase) != 0) {
        log_sig_increase <- intersect(names(which(summary(object$model)[["coefficients"]][, "coef"] > 0 )), log_sig_b)
      }
      if(length(sig_increase) == 0) {
        log_sig_increase <- "No positive coefficients in your model were significant."
      }
      #Decrease
      if(length(sig_decrease) != 0) {
        log_sig_decrease <- intersect(names(which(summary(object$model)[["coefficients"]][, "coef"] < 0 )), log_sig_b)
      }
      if(length(sig_decrease) == 0) {
        log_sig_decrease <- "No negative coefficients in your model were significant."
      }
      #Get hazards ratios for those that increased/decreased
      #Increased
      if(length(sig_increase) != 0) {
        hr_res_inc <- exp(object$model[["coefficients"]])[log_sig_increase]
      }
      #Decreased
      if(length(sig_decrease) != 0) {
        or_res_dec <- exp(object$model[["coefficients"]])[log_sig_decrease]
      }
      ## Functions to get increased/decreased % change in hazards
      #Increased
      fncIncHazards <- function(y, digits) {
        if(y > 1) {
          tmp_out <- paste0("(", signif((y - 1) * 100, digits), "% increased hazard or hazard is ", signif(y, digits), " times higher", ")" )
        }
      }
      #Decreased hazards
      fncDecHazards <- function(y, digits) {
        if(y < 1) {
          tmp_out <- paste0("(", signif((1 - y) * 100, digits), "% decreased hazard", ")" )
        }
      }
      #Increased hazards
      if(length(sig_increase) > 0) {
        hazardsr1 <- sapply(hr_res_inc, FUN=fncIncHazards, digits=digits)
        hazards_increase_text <- paste(names(hazardsr1), hazardsr1, collapse= "\n")
      } else {
        hazards_increase_text <- log_sig_increase
      }
      #Decreased hazards
      if(length(sig_decrease) > 0) {
        hazardsr2 <- sapply(or_res_dec, FUN=fncDecHazards, digits=digits)
        hazards_decrease_text <- paste(names(hazardsr2), hazardsr2, collapse= "\n")
      } else {
        hazards_decrease_text <- log_sig_decrease
      }

      coxph_r2 <- round(summary(object$model)$rsq[1], 3)
      coxph_c <- round(summary(object$model)$concordance[1], 3)
      #Cox PH interpretations
      introduction <- c("These estimates tell you about the relationship between the \nindependent variables and the dependent variable. These estimates \ntell the amount of change in outcome scores that would be \npredicted by a 1 unit increase in the predictor.")
      all_significant <- paste0("The following predictor variable(s) have coefficient(s) \nsignificantly different from 0 using an alpha of 0.05:\n", paste(log_sig_b, collapse=", "))
      positive_beta <- paste0("For every 1 unit increase in these predictor variables,\n", Y_var_log, ", time-to-event, is predicted to increase by the value of the \ncoefficient, holding all other variables constant. The following \npredictor variable(s) have positive coefficient(s) that \nincrease the hazard of the outcome (i.e., worse survival): \n", hazards_increase_text)
      negative_beta <- paste0("For every 1 unit increase in these predictor variables,\n", Y_var_log, ", time-to-event, is predicted to decrease by the value of the \ncoefficient, holding all other variables constant. The following \npredictor variable(s) have negative coefficient(s) that \ndecrease the hazard of the outcome (i.e., better survival): \n", hazards_decrease_text)
      R2 <-            paste0("Psuedo R-Squared (R2) is the fraction of -2*log-likelihood \nexplained that is capable of being explained, analogous to \nR2 in OLS. Lower levels of pseudo R2 (e.g., 0.20) can be \nconsidered very good in Cox PH models because of the complexity \nof predicting time-to-event. And low R2 can still be adequate \nfor hypothesis testing. The R2 is ", signif(coxph_r2, digits), ".",
                              "\n\nC-statistic/AUC. The probability of concordance is identical \nto the AUC. It computes all possible pairs of subjects \n(response=1 vs. response=0). The index is the proportion of such \npairs with the responder having a higher predicted probability of \nresponse than the nonresponder. The C-statistic/AUC is ", signif(coxph_c, digits), ".")
    }
  }

  #############
  # DID model #
  #############
  if("assess" %in% class(object) ) {
    if(object$analysis_type$did_type == "many") {
      Y_var_did <- all.vars(object$formula$DID_formula)[1]
      # Significance test
      did_b1_sig <- ifelse(summary(object$DID)[["coefficients"]][, "Pr(>|t|)"][which(names(coef(object$DID))=="Period")] < .05, "significant", "non-significant")
      did_b2_sig <- ifelse(summary(object$DID)[["coefficients"]][, "Pr(>|t|)"][which(names(coef(object$DID))=="DID")] < .05, "significant", "non-significant")
      did_b3_sig <- ifelse(summary(object$DID)[["coefficients"]][, "Pr(>|t|)"][which(names(coef(object$DID))=="DID.Trend")] < .05, "significant", "non-significant")
      # Determine if there was an increase or decrease in coefficients
      did_b1_change <- ifelse(coef(object$DID)[which(names(coef(object$DID))=="Period")] > 0, "increase", "decrease")
      did_b2_change <- ifelse(coef(object$DID)[which(names(coef(object$DID))=="DID")] > 0, "increase", "decrease")
      did_b3_change <- ifelse(coef(object$DID)[which(names(coef(object$DID))=="DID.Trend")] > 0, "increase", "decrease")
      #many times period interpretations
      B0_coef <- coef(object$DID)[which(names(coef(object$DID))== "(Intercept)")]
      B1_coef <- coef(object$DID)[which(names(coef(object$DID))== "Period")]
      B2_coef <- coef(object$DID)[which(names(coef(object$DID))== "DID")]
      B3_coef <- coef(object$DID)[which(names(coef(object$DID))== "DID.Trend")]
      B_0 <- paste0("The intercept represents the starting point of the control \ngroup's trend line at the baseline period (Time 1): ", signif(B0_coef, digits), ".")
      B_1 <- paste0("Period is the change in the control group's ", Y_var_did, " value trend \nline after the baseline period. There is a ", did_b1_sig, " ", did_b1_change, " \nfor the control group after the baseline period: ",signif(B1_coef, digits), ".")
      B_2 <- paste0("DID estimates the difference in mean overall level between \nthe intervention and both the non-intervention period/group. \nIn other words, there is a ", did_b2_sig, " ", did_b2_change, " in the \nmean ", Y_var_did, " by ", signif(B2_coef, digits)," for the intervention group.")
      B_3 <- paste0("DID.Trend is the difference in the intervention group's \ntrend line after the intervention period started (> Time 1). \nThe intervention group had a ", did_b3_sig, " ", did_b3_change, " in trend \nof the mean ", Y_var_did, " by ", signif(B3_coef, digits),  " after the intervention started.")
      did_covariates <- c("If there are additional variables in the model then the coefficients \nabove represent the effects after controlling for the other variables.")
      # R2
      did_r2 <- summary(object$DID)$r.squared
      R2 <- paste0("R-Squared (R2) is the proportion of variance in the dependent \nvariable which can be predicted from the independent \nvariable(s). For example, if R2 = 0.50, 50% of the variance \nin test scores can be predicted from the 5 variables. R2 >= 0.80 \nmay be at a level to reliably make individual predictions. \nLower R2 may be helpful in group level predictions. And low R2 can \nstill be adequate for hypothesis testing. The R2 is ", signif(did_r2, digits), ".")
    }
    if(object$analysis_type$did_type == "two") {
      Y_var_did <- all.vars(object$formula$DID_formula)[1]
      # Significance test
      did_b1_sig <- ifelse(summary(object$DID)[["coefficients"]][, "Pr(>|t|)"][which(names(coef(object$DID))=="Post.All")] < .05, "significant", "non-significant")
      did_b2_sig <- ifelse(summary(object$DID)[["coefficients"]][, "Pr(>|t|)"][which(names(coef(object$DID))=="Int.Var")] < .05, "significant", "non-significant")
      did_b3_sig <- ifelse(summary(object$DID)[["coefficients"]][, "Pr(>|t|)"][which(names(coef(object$DID))=="DID")] < .05, "significant", "non-significant")
      # Determine if there was an increase or decrease in coefficients
      did_b1_change <- ifelse(coef(object$DID)[which(names(coef(object$DID))=="Post.All")] > 0, "increase", "decrease")
      did_b2_change <- ifelse(coef(object$DID)[which(names(coef(object$DID))=="Int.Var")] > 0, "increase", "decrease")
      did_b3_change <- ifelse(coef(object$DID)[which(names(coef(object$DID))=="DID")] > 0, "increase", "decrease")
      # 2 time periods
      B0_coef <- coef(object$DID)[which(names(coef(object$DID))== "(Intercept)")]
      B1_coef <- coef(object$DID)[which(names(coef(object$DID))== "Post.All")]
      B2_coef <- coef(object$DID)[which(names(coef(object$DID))== "Int.Var")]
      B3_coef <- coef(object$DID)[which(names(coef(object$DID))=="DID")]
      B_0 <- paste0("The intercept represents the mean ", Y_var_did, " value of the \ncontrol group at the baseline period (Time 1): ", signif(B0_coef, digits), ".")
      B_1 <- paste0("Post.All is the change in the control group\'s ", Y_var_did, " \nvalue in the 2nd time period (Time 2). There is a \n", did_b1_sig, " ", did_b1_change," for the control group \nat time 2: ", signif(B1_coef, digits), ".")
      B_2 <- paste0("Int.Var is the difference between the intervention \nand control group at the baseline period (Time 1). The \nintervention group had a ", did_b2_sig, " ", did_b2_change, " in the \nmean ", Y_var_did, " value compared to the control group: ", signif(B2_coef, digits), ".")
      B_3 <- paste0("DID estimates the average treatment effect on the \ntreated group (ATET). This interaction represents the \ndifference in the trend differences for the intervention and \ncontrol groups: \n(Int. Time 2 - Int. Time 1) - (Ctl. Time 2 - Ctl. Time 1) = ", signif(B3_coef, digits), ".", " ", " \nIn other words, there is a ", did_b3_sig, " ", did_b3_change," in the \nmean ", Y_var_did, " trend by ", signif(B3_coef, digits)," for the intervention group.")
      did_covariates <- c("If there are additional variables in the model then the coefficients \nabove represent the effects after controlling for the other variables.")
      # R2
      did_r2 <- summary(object$DID)$r.squared
      R2 <- paste0("R-Squared (R2) is the proportion of variance in the dependent \nvariable which can be predicted from the independent \nvariable(s). For example, if R2 = 0.50, 50% of the variance \nin test scores can be predicted from the 5 variables. R2 >= 0.80 \nmay be at a level to reliably make individual predictions. \nLower R2 may be helpful in group level predictions. And low R2 can \nstill be adequate for hypothesis testing. The R2 is ", signif(did_r2, digits), ".")
    }
  }

  # ITSA model #
  if("assess" %in% class(object) ) {
    if(object$analysis_type$itsa_type == "sgst") {
      Y_var_its <- all.vars(object$formula$ITS_formula)[1]
      X_var_its <- all.vars(object$formula$ITS_formula)[-1][1:3]
      # Coefficients
      its_b0_coef <- summary(object$ITS)[["coefficients"]][1, "Estimate"]
      its_b1_coef <- summary(object$ITS)[["coefficients"]][2, "Estimate"]
      its_b2_coef <- summary(object$ITS)[["coefficients"]][3, "Estimate"]
      its_b3_coef <- summary(object$ITS)[["coefficients"]][4, "Estimate"]
      Smry_int_coef <- object$ITS.Effects[1, "Effect"]
      # Significance test
      its_b0_sig <- ifelse(summary(object$ITS)[["coefficients"]][1, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b1_sig <- ifelse(summary(object$ITS)[["coefficients"]][2, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b2_sig <- ifelse(summary(object$ITS)[["coefficients"]][3, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b3_sig <- ifelse(summary(object$ITS)[["coefficients"]][4, "Pr(>|t|)"] < .05, "significant", "non-significant")
      Smry_int_sig <- ifelse(object$ITS.Effects[1, "p.value"] < .05, "significant", "non-significant")
      # Interpretations
      its_intro <- c("Note: Some variable names below based on time points (or 'interruptions'). \nThis analysis is for a one-group, single intervention period (interruption).")
      B0 <- paste0("Intercept is ", signif(its_b0_coef, digits), " and the starting value of the trend \nfor the intervention group.")
      B1 <- paste0("ITS.Time is ", signif(its_b1_coef, digits), " and the slope prior to intervention. \nThe coefficient is ", its_b1_sig, ".")
      B2 <- paste0(X_var_its[2], " is ", signif(its_b2_coef, digits), " and the immediate shift in the trend line \nafter the intervention start (e.g., 1st year of intervention). \nThe coefficient is ", its_b2_sig, ".")
      B3 <- paste0(X_var_its[3], " is ", signif(its_b3_coef, digits), " and the difference between pre- and \npost-intervention slopes (e.g., change in the pre-intervention \nslope). The coefficient is ", its_b3_sig,".")
      its_Summary <- paste0("Summary: The results show that after the start of the intervention, \nthere is a ", Smry_int_sig, " change in the ", Y_var_its, " trend. This gives \na post-intervention trend change per time unit in the ", Y_var_its, " of ", signif(Smry_int_coef, digits), " \n(i.e., the value of change per-unit-of-time, such as month or year, in \nthe intervention period; not the change relative to pre-intervention).")
      its_covariates <- c("If there are additional variables in the model then the coefficients \nabove represent effects after controlling for the other variables.")
      # R2
      its_r2 <- summary(object$ITS)$r.squared
      R2 <- paste0("R-Squared (R2) is the proportion of variance in the dependent \nvariable which can be predicted from the independent \nvariable(s). For example, if R2 = 0.50, 50% of the variance \nin test scores can be predicted from the 5 variables. R2 >= 0.80 \nmay be at a level to reliably make individual predictions. \nLower R2 may be helpful in group level predictions. And low R2 can \nstill be adequate for hypothesis testing. The R2 is ", signif(its_r2, digits), ".")
    }
    # mgst
    if(object$analysis_type$itsa_type == "mgst") {
      Y_var_its <- all.vars(object$formula$ITS_formula)[1]
      X_var_its <- all.vars(object$formula$ITS_formula)[-1][1:7]
      # Coefficients
      its_b0_coef <- summary(object$ITS)[["coefficients"]][1, "Estimate"]
      its_b1_coef <- summary(object$ITS)[["coefficients"]][2, "Estimate"]
      its_b2_coef <- summary(object$ITS)[["coefficients"]][3, "Estimate"]
      its_b3_coef <- summary(object$ITS)[["coefficients"]][4, "Estimate"]
      its_b4_coef <- summary(object$ITS)[["coefficients"]][5, "Estimate"]
      its_b5_coef <- summary(object$ITS)[["coefficients"]][6, "Estimate"]
      its_b6_coef <- summary(object$ITS)[["coefficients"]][7, "Estimate"]
      its_b7_coef <- summary(object$ITS)[["coefficients"]][8, "Estimate"]
      Smry_int_coef <- object$ITS.Effects[1, "Effect"]
      Smry_con_coef <- object$ITS.Effects[2, "Effect"]
      Smry_diff_coef <- object$ITS.Effects[3, "Effect"]
      # Significance test
      its_b0_sig <- ifelse(summary(object$ITS)[["coefficients"]][1, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b1_sig <- ifelse(summary(object$ITS)[["coefficients"]][2, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b2_sig <- ifelse(summary(object$ITS)[["coefficients"]][3, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b3_sig <- ifelse(summary(object$ITS)[["coefficients"]][4, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b4_sig <- ifelse(summary(object$ITS)[["coefficients"]][5, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b5_sig <- ifelse(summary(object$ITS)[["coefficients"]][6, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b6_sig <- ifelse(summary(object$ITS)[["coefficients"]][7, "Pr(>|t|)"] < .05, "significant", "non-significant")
      its_b7_sig <- ifelse(summary(object$ITS)[["coefficients"]][8, "Pr(>|t|)"] < .05, "significant", "non-significant")
      Smry_int_sig <- ifelse(object$ITS.Effects[1, "p.value"] < .05, "significant", "non-significant")
      Smry_con_sig <- ifelse(object$ITS.Effects[2, "p.value"] < .05, "significant", "non-significant")
      Smry_diff_sig <- ifelse(object$ITS.Effects[3, "p.value"] < .05, "significant", "non-significant")
      # Interpretations
      its_intro <- c("Note: Some variable names below based on time points (or 'interruptions'). \nThis analysis is for a two-group, single intervention period (interruption). \nPositive values indicate higher intervention group values and vice-versa for: \nCoefficients that begin with 'post', 'txp', 'ixp', and 'txip'.")
      B0 <- paste0("Intercept is ", signif(its_b0_coef, digits), " and the starting value of the trend for the \ncontrol group.")
      B1 <- paste0("ITS.Time is ", signif(its_b1_coef, digits), " and the control group\'s slope prior to intervention. \nThe coefficient is ", its_b1_sig, ".")
      B2 <- paste0("ITS.Int is ", signif(its_b2_coef, digits), " and the difference in the level between intervention \nand control group prior to intervention (intervention - control). \nThe coefficient is ", its_b2_sig, ".")
      B3 <- paste0("txi is ", signif(its_b3_coef, digits), " and the difference between the intervention and \ncontrol group\'s pre-intervention slopes (intervention - control). \nThe coefficient is ", its_b3_sig, ".")
      B4 <- paste0(X_var_its[4], " is ", signif(its_b4_coef, digits), " and the immediate shift in the control group \ntrend line after the intervention start. The coefficient is \n", its_b4_sig, ".")
      B5 <- paste0(X_var_its[5], " is ", signif(its_b5_coef, digits), " and the difference between pre- and post- \ncontrol group slopes (e.g., change in the pre-intervention \nslope). The coefficient is ", its_b5_sig, ".")
      B6 <- paste0(X_var_its[6], " is ", signif(its_b6_coef, digits), " and the difference between the intervention and \ncontrol groups (intervention - control) in the period immediately \nafter the intervention started (e.g., 1st year of intervention). \nThe coefficient is ", its_b6_sig, ".")
      B7 <- paste0(X_var_its[7], " is ", signif(its_b7_coef, digits), " and ", its_b7_sig, "."," This is the difference in both \ngroup\'s slope changes since pre-intervention (pre-slopes compared \nto post-slopes). For example, both have pre-intervention slopes \nof 2, the control group\'s slope remained the same, therefore the \npost-intervention slope is 0. And the intervention group's slope \nincreased by 2, then txip1 = 2 (= 2 - 0).")
      its_Summary <- paste0("Summary: For the intervention period, the results show that the \nintervention group\'s ", Smry_int_sig, " change in ",Y_var_its, ", \npost-intervention is ", signif(Smry_int_coef, digits), " (i.e., value of change per-unit-of-time, ","\nsuch as month or year, in the intervention period; not the change" ,"\nrelative to the prior period). The control group\'s ",Smry_con_sig, " \nchange in ",Y_var_its, ", post-intervention is ", signif(Smry_con_coef, digits), ". The ", Smry_diff_sig, " \ndifference between both groups is ", signif(Smry_diff_coef, digits), ".")
      its_covariates <- c("If there are additional variables in the model then the coefficients \nabove represent effects after controlling for the other variables.")
      # R2
      its_r2 <- summary(object$ITS)$r.squared
      R2 <- paste0("R-Squared (R2) is the proportion of variance in the dependent \nvariable which can be predicted from the independent \nvariable(s). For example, if R2 = 0.50, 50% of the variance \nin test scores can be predicted from the 5 variables. R2 >= 0.80 \nmay be at a level to reliably make individual predictions. \nLower R2 may be helpful in group level predictions. And low R2 can \nstill be adequate for hypothesis testing. The R2 is ", signif(its_r2, digits), ".")
    }
    # sgmt
    if(object$analysis_type$itsa_type == "sgmt") {
      # Get specific values #
      Y_var_its <- all.vars(object$formula$ITS_formula)[1]
      X_var_its <- object[["ITS.Names"]] # main causal model terms
      #Full list of variables for later coefficient names
      mainvars2 <- c("(Intercept)", X_var_its)
      #Get interruptions
      interruptions <- object$study$interrupt
      # Number of expected main ITS coefficients
      expect_coefs <- length(mainvars2)
      # Coefficients
      its_b0_coef <- summary(object$ITS)[["coefficients"]][1, "Estimate"]
      its_b1_coef <- summary(object$ITS)[["coefficients"]][2, "Estimate"]
      # Make for loops for types of variables #
      post_its_coef <- vector(mode="numeric", length=length(interruptions))
      txp_its_coef <- vector(mode="numeric", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        post_its_coef[i] <- summary(object$ITS)[["coefficients"]][seq(3, expect_coefs, by=2)[i], "Estimate"]
        txp_its_coef[i] <- summary(object$ITS)[["coefficients"]][seq(4, expect_coefs, by=2)[i], "Estimate"]
      }
      # Give names for the elements of the types of variables #
      for(i in 1:length(interruptions)) {
        names(post_its_coef)[i] <- paste0("its_b", seq(3, expect_coefs, by=2)[i]-1, "_coef")
        names(txp_its_coef)[i] <-  paste0("its_b", seq(4, expect_coefs, by=2)[i]-1, "_coef")
      }
      ## Summary of ITS effects ##
      Smry_int_coef <- object$ITS.Effects[, "Effect"]
      # Significance test for coefficients #
      its_b_sig <- ifelse(summary(object$ITS)[["coefficients"]][, "Pr(>|t|)"] < .05, "significant", "non-significant")
      # Significance test for ITS effects #
      Smry_int_sig <- ifelse(object$ITS.Effects[, "p.value"] < .05, "significant", "non-significant")
      # Interpretations #
      its_intro <- c("Note: Some variable names below based on time points (or 'interruptions'). \nThis analysis is for a one-group, multiple intervention period (interruption). \nPositive values indicate higher intervention group values and vice-versa for: \nCoefficients that begin with 'post' and 'txp'.")
      # These are static interpretations that are NOT repeated
      B0 <- paste0("Intercept is ", signif(its_b0_coef, 3), " and the starting value of the trend for the \ncontrol group.")
      B1 <- paste0("ITS.Time is ", signif(its_b1_coef, 3), " and the group\'s slope prior to intervention. \nThe coefficient is ", its_b_sig[2], ".")
      # Interpretations that come from a for loop #
      # post
      post_interpret <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        post_interpret[i] <- paste0(mainvars2[seq(3, expect_coefs, by=2)][i], " is ", signif(post_its_coef[i], digits), " and the immediate shift in the group trend \nline after this intervention time starts. The coefficient is \n", its_b_sig[seq(3, expect_coefs, by=2)][i], ".")
      }
      # txp
      txp_interpret <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        txp_interpret[i] <- paste0(mainvars2[seq(4, expect_coefs, by=2)][i], " is ", signif(txp_its_coef[i], digits), " and the difference between current and prior intervention \ngroup slopes (e.g., change in the pre-intervention slope). \nThe coefficient is ", its_b_sig[seq(4, expect_coefs, by=2)][i], ".")
      }
      ## Intervention period effect ##
      its_Summary <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        its_Summary[i] <- paste0("Summary ", i, ": For this intervention period ", i, ", ", "the results show that the \ngroup\'s ", Smry_int_sig[i], " change in ", Y_var_its, ", post-intervention is ", signif(Smry_int_coef[i], digits), "\n(i.e., the value of change per-unit-of-time, such as month or year, in \nthe intervention period; not the change relative to the prior period).")
      }
      # additional variables
      its_covariates <- c("If there are additional variables in the model then the coefficients \nabove represent effects after controlling for the other variables.")
      # R2
      its_r2 <- summary(object$ITS)$r.squared
      R2 <- paste0("R-Squared (R2) is the proportion of variance in the dependent \nvariable which can be predicted from the independent \nvariable(s). For example, if R2 = 0.50, 50% of the variance \nin test scores can be predicted from the 5 variables. R2 >= 0.80 \nmay be at a level to reliably make individual predictions. \nLower R2 may be helpful in group level predictions. And low R2 can \nstill be adequate for hypothesis testing. The R2 is ", signif(its_r2, digits), ".")
    }
    # mgmt
    if(object$analysis_type$itsa_type == "mgmt") {
      # Get specific values #
      Y_var_its <- all.vars(object$formula$ITS_formula)[1]
      X_var_its <- object[["ITS.Names"]] # main causal model terms
      #Full list of variables for later coefficient names
      mainvars2 <- c("(Intercept)", X_var_its)
      #Get interruptions
      interruptions <- object$study$interrupt
      # Number of expected main ITS coefficients
      expect_coefs <- length(mainvars2)
      # Coefficients
      its_b0_coef <- summary(object$ITS)[["coefficients"]][1, "Estimate"]
      its_b1_coef <- summary(object$ITS)[["coefficients"]][2, "Estimate"]
      its_b2_coef <- summary(object$ITS)[["coefficients"]][3, "Estimate"]
      its_b3_coef <- summary(object$ITS)[["coefficients"]][4, "Estimate"]
      # Make for loops for types of variables #
      post_its_coef <- vector(mode="numeric", length=length(interruptions))
      txp_its_coef <- vector(mode="numeric", length=length(interruptions))
      ixp_its_coef <- vector(mode="numeric", length=length(interruptions))
      txip_its_coef <- vector(mode="numeric", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        post_its_coef[i] <- summary(object$ITS)[["coefficients"]][seq(5, expect_coefs, by=4)[i], "Estimate"]
        txp_its_coef[i] <- summary(object$ITS)[["coefficients"]][seq(6, expect_coefs, by=4)[i], "Estimate"]
        ixp_its_coef[i] <- summary(object$ITS)[["coefficients"]][seq(7, expect_coefs, by=4)[i], "Estimate"]
        txip_its_coef[i] <- summary(object$ITS)[["coefficients"]][seq(8, expect_coefs, by=4)[i], "Estimate"]
      }
      # Give names for the elements of the types of variables #
      for(i in 1:length(interruptions)) {
        names(post_its_coef)[i] <- paste0("its_b", seq(5, expect_coefs, by=4)[i]-1, "_coef")
        names(txp_its_coef)[i] <-  paste0("its_b", seq(6, expect_coefs, by=4)[i]-1, "_coef")
        names(ixp_its_coef)[i] <-  paste0("its_b", seq(7, expect_coefs, by=4)[i]-1, "_coef")
        names(txip_its_coef)[i] <-  paste0("its_b", seq(8, expect_coefs, by=4)[i]-1, "_coef")
      }
      ## Summary of ITS effects ##
      Smry_int_coef <- vector(mode="numeric", length=length(interruptions))
      Smry_con_coef <- vector(mode="numeric", length=length(interruptions))
      Smry_diff_coef <- vector(mode="numeric", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        Smry_int_coef[i] <- object$ITS.Effects[seq(1, length(interruptions)*3, by=3)[i], "Effect"]
        Smry_con_coef[i] <- object$ITS.Effects[seq(2, length(interruptions)*3, by=3)[i], "Effect"]
        Smry_diff_coef[i] <- object$ITS.Effects[seq(3, length(interruptions)*3, by=3)[i], "Effect"]
      }
      # Significance test for coefficients #
      its_b_sig <- ifelse(summary(object$ITS)[["coefficients"]][, "Pr(>|t|)"] < .05, "significant", "non-significant")
      # Significance test for ITS effects #
      Smry_sig_all <- ifelse(object$ITS.Effects[, "p.value"] < .05, "significant", "non-significant")
      # Make vectors for intervention, control, and difference values
      Smry_int_sig <- vector(mode="character", length=length(interruptions))
      Smry_con_sig <- vector(mode="character", length=length(interruptions))
      Smry_diff_sig <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        Smry_int_sig[i] <- Smry_sig_all[seq(1, length(Smry_sig_all), by=3)][i]
        Smry_con_sig[i] <- Smry_sig_all[seq(2, length(Smry_sig_all), by=3)][i]
        Smry_diff_sig[i] <- Smry_sig_all[seq(3, length(Smry_sig_all), by=3)][i]
      }
      # Interpretations #
      its_intro <- c("Note: Some variable names below based on time points (or 'interruptions'). \nThis analysis is for a two-group, multiple intervention period (interruption). \nPositive values indicate higher intervention group values and vice-versa for: \nCoefficients that begin with 'post', 'txp', 'ixp', and 'txip'.")
      # These are static interpretations that are NOT repeated
      B0 <- paste0("Intercept is ", signif(its_b0_coef, digits), " and the starting value of the trend for the \ncontrol group.")
      B1 <- paste0("ITS.Time is ", signif(its_b1_coef, digits), " and the control group\'s slope prior to intervention. \nThe coefficient is ", its_b_sig[2], ".")
      B2 <- paste0("ITS.Int is ", signif(its_b2_coef, digits), " and the difference in the level between intervention \nand control group prior to intervention 1 (intervention - control). \nThe coefficient is ", its_b_sig[3], ".")
      B3 <- paste0("txi is ", signif(its_b3_coef, digits), " and the difference between the intervention and \ncontrol group\'s pre-intervention slopes (intervention - control). \nThe coefficient is ", its_b_sig[4], ".")
      # Interpretations that come from a for loop #
      # post
      post_interpret <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        post_interpret[i] <- paste0(mainvars2[seq(5, expect_coefs, by=4)][i], " is ", signif(post_its_coef[i], digits), " and the immediate shift in the control group trend \nline after this intervention time starts. The coefficient is \n", its_b_sig[seq(5, expect_coefs, by=4)][i], ".")
      }
      # txp
      txp_interpret <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        txp_interpret[i] <- paste0(mainvars2[seq(6, expect_coefs, by=4)][i], " is ", signif(txp_its_coef[i], digits), " and the difference between current and prior intervention \ncontrol group slopes (e.g., change in the pre-intervention slope). \nThe coefficient is ", its_b_sig[seq(6, expect_coefs, by=4)][i], ".")
      }
      # ixp
      ixp_interpret <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        ixp_interpret[i] <- paste0(mainvars2[seq(7, expect_coefs, by=4)][i], " is ", signif(ixp_its_coef[i], digits), " and the difference between the intervention and \ncontrol groups (intervention - control) in the period immediately \nafter this intervention started (e.g., 1st year of intervention 1). \nThe coefficient is ", its_b_sig[seq(7, expect_coefs, by=4)][i], ".")
      }
      # txip
      txip_interpret <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        txip_interpret[i] <- paste0(mainvars2[seq(8, expect_coefs, by=4)][i], " is ", signif(txip_its_coef[i], digits), " and ", its_b_sig[seq(8, expect_coefs, by=4)][i], "."," This is the difference in both \ngroup\'s slope changes since the prior intervention (pre-slopes compared \nto post-slopes). For example, both have pre-intervention slopes \nof 2, the control group\'s slope remained the same, therefore the \npost 1st intervention slope is 0. And the intervention group's slope \nincreased by 2, then txip1 = 2 (= 2 - 0).")
      }
      ## Intervention period effect ##
      its_Summary <- vector(mode="character", length=length(interruptions))
      for(i in 1:length(interruptions)) {
        its_Summary[i] <- paste0("Summary ", i, ": For this intervention period ", i, ", ", "the results show that \nthe intervention group\'s ", Smry_int_sig[i], " change in ", Y_var_its, ", \npost-intervention is ", signif(Smry_int_coef[i], digits), " (i.e., value of change per-unit-of-time,", "\nsuch as month or year, in the intervention period; not the change", "\nrelative to the prior period).", " The control group\'s ",Smry_con_sig[i], " \nchange in ", Y_var_its, ", post-intervention is ", signif(Smry_con_coef[i], digits), ". The ", Smry_diff_sig[i], " \ndifference between both groups, per-unit-of-time, is ", signif(Smry_diff_coef[i], digits), ".")
      }
      # additional variables
      its_covariates <- c("If there are additional variables in the model then the coefficients \nabove represent effects after controlling for the other variables.")
      # R2
      its_r2 <- summary(object$ITS)$r.squared
      R2 <- paste0("R-Squared (R2) is the proportion of variance in the dependent \nvariable which can be predicted from the independent \nvariable(s). For example, if R2 = 0.50, 50% of the variance \nin test scores can be predicted from the 5 variables. R2 >= 0.80 \nmay be at a level to reliably make individual predictions. \nLower R2 may be helpful in group level predictions. And low R2 can \nstill be adequate for hypothesis testing. The R2 is ", signif(its_r2, digits), ".")
    }
  }
  ## Return ##
  if (interpret_type == "alpha") {
    z <- list(alpha_overall=alpha_overall, descriptives=descriptives, deleted=deleted,
              excluded=excluded)
    class(z) <- c("interpret", "alpha", "ham", "list")
    return(z)
  }
  if (interpret_type == "assess") {
    if(object$analysis_type$regression_type %in% c("ols","logistic", "poisson", "coxph")) {
      model <- list(introduction=introduction, all_significant=all_significant,
                    positive_beta=positive_beta, negative_beta=negative_beta, R2=R2)
    }
    if(object$analysis_type$did_type %in% c("two","many")) {
      did <- list(B_0=B_0, B_1=B_1, B_2=B_2, B_3=B_3, did_covariates=did_covariates, R2=R2)
    }  #"sgst", "sgmt", "mgst", "mgmt"
    if(object$analysis_type$itsa_type == "sgst") {
      its <- list(its_intro=its_intro, B0=B0, B1=B1, B2=B2, B3=B3,
                  its_Summary=its_Summary, its_covariates=its_covariates, R2=R2)
    }
    if(object$analysis_type$itsa_type == "mgst") {
      its <- list(its_intro=its_intro, B0=B0, B1=B1, B2=B2, B3=B3,
                  B4=B4,B5=B5,B6=B6,B7=B7, its_Summary=its_Summary,
                  its_covariates=its_covariates, R2=R2)
    }
    if(object$analysis_type$itsa_type == "sgmt") {
      its <- list(its_intro=its_intro, B0=B0, B1=B1, post_interpret=post_interpret,
                  txp_interpret=txp_interpret, its_Summary=its_Summary, its_covariates=its_covariates, R2=R2)
    }
    if(object$analysis_type$itsa_type == "mgmt") {
      its <- list(its_intro=its_intro, B0=B0, B1=B1, B2=B2, B3=B3,
                  post_interpret=post_interpret, txp_interpret=txp_interpret, ixp_interpret=ixp_interpret,
                  txip_interpret=txip_interpret, its_Summary=its_Summary, its_covariates=its_covariates, R2=R2)
    }
  }

  # Regression models
  if (interpret_type == "assess") {
    z <- list(model=model, did=did, its=its)
    if(!is.null(z$model)) {
      class(z$model) <- c("interpret", "assess","model", "ham", "list")
    }
    if(!is.null(z$did)) {
      class(z$did) <- c("interpret", "assess", "did","ham", "list")
    }
    if(!is.null(z$its)) {
      if(object$analysis_type$itsa_type == "sgst") {
        class(z$its) <- c("interpret", "assess", "its","sgst","ham", "list")
      }
    }
    if(!is.null(z$its)) {
      if(object$analysis_type$itsa_type == "mgst") {
        class(z$its) <- c("interpret", "assess", "its","mgst","ham", "list")
      }
    }
    if(!is.null(z$its)) {
      if(object$analysis_type$itsa_type == "sgmt") {
        class(z$its) <- c("interpret", "assess", "its","sgmt","ham", "list")
      }
    }
    if(!is.null(z$its)) {
      if(object$analysis_type$itsa_type == "mgmt") {
        class(z$its) <- c("interpret", "assess", "its","mgmt","ham", "list")
      }
    }
    return(z)
  }

  ## Diagnostics ##
  #Section intro/background
  if(interpret_type == "Dx") {
    rep_dx_intro <- "MCMC representativeness: The Gelman-Rubin statistic (shrink factor) measures \nthe ratio of within- and between-chain variance and is considered as having \na good range of 1.0 to 1.1 with a value of 1.0 indicating the chains are \nfully converged and values above 1.1 suggesting the chains have not converged \nyet. For MCMC representativeness graphs, please examine trace plots and \ndensity plots found with plot(Bayes())."
    acc_dx_intro <- "MCMC accuracy: 1) The autocorrelation factor (ACF) is a measure of chain step \nconcentration or clustering with values near 0 being ideal (indicating no \nclustering) for each chain at various lags (interested in lags 1-20). In \nother words, higher ACF indicates that it changes only gradually from step \nto step. Values of 0 to 0.05 are essentially the same, very good, with \nregards to the ESS formula (see below). 2) The effective sample size (ESS) \ntells us the sample size of a completely non-correlated chain that yielded \nthe same info because we'd like a measure of how much independent info there \nis in autocorrelated chains. An ESS of >= 10,000 is recommended. Note that \nthe ESS uses the ACF in its calculations with higher ACF leading to lower ESS. \n3) The Monte Carlo standard error (MCSE) = parameter Std. Dev. / sqrt(ESS) \nwith values on the parameter scale. If the MCSE is much smaller than the \nparameter mean, this indicates a good MCSE."
    eff_dx_intro <- "MCMC efficiency: Please see Kruschke, 2015, to read more about efficiency such \nas 1) using different samplers, 2) parallel R, 3) changing parametrizations of \nthe model, 4) and thinning chains (recording fewer steps)."
    dx_back_1 <- "We have 3 main quality goals when generating MCMC samples from our posterior \ndistribution: A) Chain values are representative of the posterior and there \nis no excessive initial value influence, therefore our chains explore the full \nposterior range. B) Chains are sufficiently large for accurate and stable \nestimates (e.g., 95% HDI). C) Chains should be efficient in terms of \ncompletion time and computing power."
    dx_back_2 <- "1) Visual inspection of trace and density plots, see plot(Bayes()), and the \nGelman-Rubin statistic can suggest whether the burn-in period has been \nsuitably passed and \n2) suggests whether the chains are well-mixed and representative of the posterior. \n3) Remember these don't guarantee representativeness. \n4) ESS and MCSE suggest how stable and accurate the chains are. \n5) For stability in sparse regions (e.g., 95% HDI limits), ideally ESS >= 10,000. \n6) If you want accuracy in the dense regions of the distribution such as the mean, \na small MCSE may suggest the mean can be estimated very stably even with a low ESS."
  } else {
    rep_dx_intro <- NULL
    acc_dx_intro <- NULL
    eff_dx_intro <- NULL
    dx_back_1 <- NULL
    dx_back_2 <- NULL
  }
  ## Shrink factor ##
  if(interpret_type == "Dx") {
    length_1.1 <- length(object$Shrink.Factor$Gelman.Rubin.Statistic)
    first_1.1 <- which(as.data.frame(object$Shrink.Factor$Gelman.Rubin.Statistic) < 1.1)
    iter_1.1 <- object$Shrink.Factor$Iteration[first_1.1[1]]
  } else {
    length_1.1 <- NULL
    first_1.1 <- NULL
    iter_1.1 <- NULL
  }
  #Get lowest GRS value
  if(interpret_type == "Dx") {
    lowest_1.1 <- min(object$Shrink.Factor$Gelman.Rubin.Statistic)
  }
  #If they had a good GRS
  if(interpret_type == "Dx") {
    if(lowest_1.1 < 1.1) {
      GRS_1 <- paste0("1. According to the Gelman-Rubin Statistic (GRS) results, your MCMC first \nreached the level below 1.1 by about step ", iter_1.1, " in the chain.")
      GRS_2 <- paste0("2. The lowest GRS was ", round(lowest_1.1, digits),". And ",length(first_1.1)," of the selected ",length_1.1," steps between the first \nand last steps in the MCMC had Gelman-Rubin statistics below 1.10.")
    } else {
      GRS_1 <- paste0("1. According to the Gelman-Rubin Statistic (GRS) results, your chains did \nnot fall below the 1.1 cutoff during these ",length_1.1," selected steps.")
      GRS_2 <- paste0("2. The lowest GRS was ", round(lowest_1.1, digits),". The chains may not have \nconverged yet and you may want to consider adjusting your model or adding \nmore steps/iterations in the MCMC.")
    }
  }
#Autocorrelation Factor
  if(interpret_type == "Dx") {
    acf_lags <- rowMeans(object$Auto.Correlation.Factor[which(object$Auto.Correlation.Factor$Lag %in% c(1,5,10,15,20)), -1])
    ACF_1 <- paste0("1. Your average Autocorrelation Factor across chains is: \n", paste(round(acf_lags, digits=digits), collapse =", ")," at the \n1st, 5th, 10th, 15th, and 20th lags.")
  } else {
    acf_lags <- NULL
    ACF_1 <- NULL
  }
  #Effective Sample Size
  if(interpret_type == "Dx") {
    ess_target <- object$Effective.Sample.Size
    ess_target_met <- ifelse(ess_target >= 10000, "above", "below")
    ESS_1 <- paste0("2. Your Effective Sample Size is ", round(ess_target, digits=digits)," and is ", ess_target_met ," the ideal target of 10,000 \nor more for sparse regions of the distributions (e.g., limits of 95% HDIs).")
  } else {
    ess_target <- NULL
    ess_target_met <- NULL
    ESS_1 <- NULL
  }
  #Monte Carlo Standard Error
  if(interpret_type == "Dx") {
    MCSE_1 <- paste0("3. Your Monte Carlo Standard Error is ", round(object$Monte.Carlo.Standard.Error, digits=digits), ". Please compare this value with \nthe parameter's average to understand how large or small the MCSE is.")
  } else {
    MCSE_1 <- NULL
  }

  if (interpret_type == "Dx") {
    z <- list(rep_dx_intro=rep_dx_intro, GRS_1=GRS_1, GRS_2=GRS_2,
              acc_dx_intro=acc_dx_intro, ACF_1=ACF_1, ESS_1=ESS_1, MCSE_1=MCSE_1,
              eff_dx_intro=eff_dx_intro, dx_back_1=dx_back_1, dx_back_2=dx_back_2)
    class(z) <- c("interpret", "Dx", "ham", "list")
    return(z)
  }
  #############
  ## Targets ##
  #############
  if (interpret_type == "target") {
    if("target" %in% class(object) ) {
      #Function to produce Cohen's H effect size text
      fncESText <-  function(x) {
        if(x < 0.2) {
          ESText <- "less than small"
        }
        if(x >= 0.2) {
          ESText <- "small"
        }
        if(x >= 0.5) {
          ESText <- "medium"
        }
        if(x >= 0.8) {
          ESText <- "large"
        }
        return(ESText)
      }

      # Get specific targets #
      if(any(!is.na(object$targets$y))) {
        Y_targets <- sort(object$targets$y)
      } else {
        Y_targets <- NA
      }
      if(any(!is.na(object$targets$p))) {
        P_targets <- sort(object$targets$p)
      } else {
        P_targets <- NA
      }
      if(any(!is.na(object$targets$e))) {
        E_targets <- do.call(cbind.data.frame, object$targets$e)
      } else {
        E_targets <- NA
      }

      #Get target estimates
      if(any(!is.na(object$Target$Est.Prob.LT.Y))) {
        Y_targets_est <- object$Target$Est.Prob.LT.Y
      } else {
        Y_targets_est <- NA
      }
      #Y interval
      if(is.numeric(object$Target$Est.Prob.LT.Y["High.Low.Interval"][[1]])) {
        Y_interval_est <- object$Target$Est.Prob.LT.Y$High.Low.Interval
      } else {
        Y_interval_est <- NA
      }
      if(any(!is.na(object$Target$Est.Quantile.P))) {
        P_targets_est <- object$Target$Est.Quantile.P
      } else {
        P_targets_est <- NA
      }
      #P interval
      if(is.numeric(object$Target$Est.Quantile.P["High.Low.Interval"][[1]])) {
        P_interval_est <- object$Target$Est.Quantile.P$High.Low.Interval
      } else {
        P_interval_est <- NA
      }
      #Cohen's h effect size
      if(any(!is.na(object$Target$Effect.Size.Prop))) {
        E_targets_est <- object$Target$Effect.Size.Prop
      } else {
        E_targets_est <- NA
      }
      #Get effect size text
      if(any(!is.na(E_targets_est))) {
        E_targets_ESize <- vapply(E_targets_est, FUN=fncESText, FUN.VALUE=character(1))
      } else {
        E_targets_ESize <- NA
      }
      #Number needed to treat
      if(any(!is.na(object$Target$Number.Needed.Treat))) {
        E_NNT_est <- object$Target$Number.Needed.Treat
      } else {
        E_NNT_est <- NA
      }
      #Switch Relative Risk Ratio
      if(any(!is.na(object$Target$Switch.Risk.Ratio))) {
        E_SRR_est <- object$Target$Switch.Risk.Ratio
      } else {
        E_SRR_est <- NA
      }
      #Get beta mean estimate
      if(any(!is.na(object$Target$Est.Mean.Beta))) {
        beta_mean <- object$Target$Est.Mean.Beta
      } else {
        beta_mean <- NA
      }
      # Interpretations #
      Y_targets_intro <- c("Based on the cumulative distribution function for P(X <= x), \nthe following probability is at or less than point x, with \n95% Highest Density Intervals [HDI Low, HDI High]:")
      P_targets_intro <- c("Based on the inverse cumulative distribution function for \nP(X <= x) = p'th quantile, the following x is at this percentile, \nwith 95% Highest Density Intervals [HDI Low, HDI High]:")
      Y_interval_intro <- c("The estimated interval of the lowest and highest x values you \nlisted have this estimated area under the curve between them:")
      P_interval_intro <- c("The estimated interval of the lowest and highest percentile values you \nlisted have this estimated absolute difference in x between them:")
      E_targets_intro <- c("Cohen's h effect sizes may help understand the difference in potential \ntargets, adjusted for the distance to 0 or 1. And the number needed \nto treat (NNT) helps us understand the level of effort needed to impact \nour outcome (e.g., to reach the target when NNT= 20, we'll create an \nintervention that works well enough to reduce harm for 1 additional \npatient out of 20). The switch risk ratio (SRR) is the relative risk \nratio adjusted for how close the outcome is to 0 or 1. For the following \nabsolute differences in proportions:")
      beta_mean_intro <- c("The estimated mean of X (if using type= 'bin' with parameters 'omega' \n& 'kappa') and 95% Highest Density Intervals [HDI Low, HDI High]:")

      # Interpretations that come from a for loop #
      # Y_targets #
      if(any(!is.na(Y_targets))) {
        Y_interpret <- vector(mode="character", length=length(Y_targets))
        for(i in 1:length(Y_targets)) {
          Y_interpret[i] <- paste0("The probability of x <= ", Y_targets[i], " is ", signif(Y_targets_est[[i]][1], digits=digits), " [", signif(Y_targets_est[[i]][2], digits=digits), ", ", signif(Y_targets_est[[i]][3], digits=digits), "].")
        }
      } else {
        Y_interpret <- NA
      }
      # P_targets #
      if(any(!is.na(P_targets))) {
        P_interpret <- vector(mode="character", length=length(P_targets))
        for(i in 1:length(P_targets)) {
          if (isTRUE(all.equal((P_targets[i]/0.1), round((P_targets[i]/0.1))))) {
            P_interpret[i] <- paste0("The ", P_targets[i]*100, "th percentile of x is ", signif(P_targets_est[[i]][1], digits=digits), " [", signif(P_targets_est[[i]][2], digits=digits), ", ", signif(P_targets_est[[i]][3], digits=digits), "].")
          } else if (substr(as.character(P_targets[i]), nchar(as.character(P_targets[i])), nchar(as.character(P_targets[i]))) == "1") {
            P_interpret[i] <- paste0("The ", P_targets[i]*100, "st percentile of x is ", signif(P_targets_est[[i]][1], digits=digits), " [", signif(P_targets_est[[i]][2], digits=digits), ", ", signif(P_targets_est[[i]][3], digits=digits), "].")
          } else if (substr(as.character(P_targets[i]), nchar(as.character(P_targets[i])), nchar(as.character(P_targets[i]))) == "2") {
            P_interpret[i] <- paste0("The ", P_targets[i]*100, "nd percentile of x is ", signif(P_targets_est[[i]][1], digits=digits), " [", signif(P_targets_est[[i]][2], digits=digits), ", ", signif(P_targets_est[[i]][3], digits=digits), "].")
          } else if (substr(as.character(P_targets[i]), nchar(as.character(P_targets[i])), nchar(as.character(P_targets[i]))) == "3") {
            P_interpret[i] <- paste0("The ", P_targets[i]*100, "rd percentile of x is ", signif(P_targets_est[[i]][1], digits=digits), " [", signif(P_targets_est[[i]][2], digits=digits), ", ", signif(P_targets_est[[i]][3], digits=digits), "].")
          } else {
            P_interpret[i] <- paste0("The ", P_targets[i]*100, "th percentile of x is ", signif(P_targets_est[[i]][1], digits=digits), " [", signif(P_targets_est[[i]][2], digits=digits), ", ", signif(P_targets_est[[i]][3], digits=digits), "].")
          }
        }
      } else {
        P_interpret <- NA
      }
      # Cohen's effect sizes #
      if(any(!is.na(E_targets))) {
        E_interpret <- vector(mode="character", length=nrow(E_targets))
        for(i in 1:nrow(E_targets)) {
          E_interpret[i] <- paste0(signif(E_targets[i, 2], digits=digits), " to ", signif(E_targets[i, 1], digits=digits)," is a ", E_targets_ESize[i]," effect size (h=", signif(E_targets_est[i], digits=digits), "). ", "NNT is ", signif(E_NNT_est[i], digits=digits), ". ", "SRR is ", signif(E_SRR_est[i], digits=digits), ".")
        }
      } else {
        E_interpret <- NA
      }

      #No for loop needed
      # Y and P intervals P_interval_est
      if(any(!is.na(Y_interval_est))) {
        Y_int_interpret <- paste0("The AUC in the interval of ", min(Y_targets), " and ", max(Y_targets), " is ",
                                  signif(Y_interval_est[1], digits=digits), " [", signif(Y_interval_est[2], digits=digits), ", ", signif(Y_interval_est[3], digits=digits),"].")
      } else {
        Y_int_interpret <- NA
      }
      if(any(!is.na(P_interval_est))) {
        P_int_interpret <- paste0("The difference in the interval of ", min(P_targets), " and ", max(P_targets), " is ",
                                  signif(P_interval_est[1], digits=digits), " [", signif(P_interval_est[2], digits=digits), ", ", signif(P_interval_est[3], digits=digits),"].")
      } else {
        P_int_interpret <- NA
      }
      #Beta estimate with HDIs
      if(any(!is.na(beta_mean))) {
        beta_interpret <- paste0("The estimated mean is ", signif(beta_mean[2], digits=digits),
                                    " [", signif(beta_mean[1], digits=digits), ", ", signif(beta_mean[3], digits=digits),"]." )
      } else {
        beta_interpret <- NA
      }

    }
  }

  #Make final object
  if (interpret_type == "target") {
    if("target" %in% class(object) ) {
      z <- list(Y_targets_intro=Y_targets_intro, Y_interpret=Y_interpret,
                Y_interval_intro=Y_interval_intro, Y_int_interpret=Y_int_interpret,
                P_targets_intro =P_targets_intro , P_interpret=P_interpret,
                P_interval_intro=P_interval_intro, P_int_interpret=P_int_interpret,
                beta_mean_intro=beta_mean_intro, beta_interpret=beta_interpret,
                E_targets_intro=E_targets_intro, E_interpret=E_interpret,
                E_NNT_est=E_NNT_est, E_SRR_est=E_SRR_est)
      class(z) <- c("interpret", "target", "ham", "list")
  }
  }

  #NPV objects
  if("npv" %in% class(object) ) {
    NPV_overall <- paste0("The net present value (NPV) is ", format(round(object$NPV, digits), big.mark = ","), ". \nIt is the sum of the present value of all future cash flows \nminus the baseline investment. It's the amount the investment \nwill generate. We generally consider accepting financial \nplans in which NPV > 0. Often, NPV results supersede IRR and \npayback period.")
    IRR_overall <- paste0("The internal rate of return (IRR) is ",  paste0(round(object$IRR, digits)* 100, "%"), ". \nIt is the discount rate in which NPV equals 0. We generally \nwant our IRR to be larger than our financial plan's discount \nrate and accept projects with discount rates that are lower \nthan the IRR.")
    Payback_overall <- paste0("The payback period is ", round(object$Payback, digits), ". \nIt is the duration of time to payoff the initial, \nbaseline investment.")
  }
  if (interpret_type == "npv") {
    if("npv" %in% class(object) ) {
      z <- list(NPV_overall=NPV_overall, IRR_overall=IRR_overall, Payback_overall=Payback_overall)
    class(z) <- c("interpret", "npv", "ham", "list")
    }
  }

  return(z)
}
