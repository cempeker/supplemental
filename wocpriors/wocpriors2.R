######### Empirical analysis for "Single-question crowd wisdom with heterogeneous priors" by Cem Peker
######### Study 2 - Inflation expectations

######## LIBRARIES
options(scipen = 999)
library(tidyverse)
library(ggplot2)
library(dplyr)
library(tidyr)
library(xtable)
library(car)
library(haven)

library(quadprog)
library(CVXR)

######## FUNCTIONS

# read and prepare data
readCoibionData = function(){
  
  # Read Wave 8 data
  
  data <- read_dta("data/coibion2021/workfile_QJE.dta")

  # Define inflation bins
  
  bins <- c(
    "25plus",
    "15_25",
    "10_15",
    "8_10",
    "6_8",
    "4_6",
    "2_4",
    "0_2",
    "0_neg2",
    "neg2_neg4",
    "neg4_neg6",
    "neg6_neg8",
    "neg8_neg10",
    "neg10_neg15",
    "neg15_neg25",
    "moreneg25"
  )
  
  # Select variables
  
  own_cols <- paste0("w8_epi_12m_", bins)
  ho_cols  <- paste0("w8_epi_ho_12m_", bins)
  
  characteristics <- c(
    "industry",
    "w8_manager_educ",
    "w8_manager_tenure_industry",
    "w8_manager_tenure_firm",
    "w8_age",
    "w8_empl",
    "w8_pi_12m"
  )
  
  # Reshape first- and second-order beliefs
  
  df2 <- data %>%
    select(
      id,
      all_of(own_cols),
      all_of(ho_cols),
      any_of(characteristics)
    ) %>%
    rename(
      userId = id,
      manager_educ = w8_manager_educ,
      manager_tenure_industry = w8_manager_tenure_industry,
      manager_tenure_firm = w8_manager_tenure_firm,
      firm_age = w8_age,
      employment = w8_empl,
      perceived_inflation = w8_pi_12m
    ) %>%
    pivot_longer(
      cols = all_of(c(own_cols, ho_cols)),
      names_to = "variable",
      values_to = "forecast"
    ) %>%
    mutate(
      belief_target = ifelse(
        str_detect(variable, "_ho_"),
        "second",
        "first"
      ),
      bin = case_when(
        belief_target == "first" ~
          str_remove(variable, "^w8_epi_12m_"),
        belief_target == "second" ~
          str_remove(variable, "^w8_epi_ho_12m_")
      )
    ) %>%
    select(
      userId, bin, belief_target, forecast,
      all_of(c(
        "industry",
        "manager_educ",
        "manager_tenure_industry",
        "manager_tenure_firm",
        "firm_age",
        "employment",
        "perceived_inflation"
      ))
    ) %>%
    pivot_wider(
      names_from = belief_target,
      values_from = forecast
    ) %>%
    rename(
      b_i = first,
      m_i = second
    ) %>%
    mutate(
      wave = 8,
      horizon = 12,
      userId = paste0("w8_", userId),
      bin = factor(bin, levels = bins)
    ) %>%
    arrange(userId, bin) %>%
    as.data.frame()
  
  return(df2)
}
aggregateBins = function(data){
  
  data <- data %>%
    mutate(
      bin = case_when(
        as.character(bin) %in% c(
          "moreneg25", "neg15_neg25", "neg10_neg15",
          "neg8_neg10", "neg6_neg8", "neg4_neg6",
          "neg2_neg4", "0_neg2"
        ) ~ "below0",
        
        as.character(bin) == "0_2" ~ "0_2",
        
        as.character(bin) == "2_4" ~ "2_4",
        
        as.character(bin) == "4_6" ~ "4_6",
        
        as.character(bin) == "6_8" ~ "6_8",
        
        as.character(bin) %in% c(
          "8_10", "10_15", "15_25", "25plus"
        ) ~ "8plus"
      )
    ) %>%
    group_by(
      userId, bin,
      industry,
      manager_educ,
      manager_tenure_industry,
      manager_tenure_firm,
      firm_age,
      employment,
      perceived_inflation,
      wave,
      horizon
    ) %>%
    summarise(
      b_i = sum(b_i),
      m_i = sum(m_i),
      .groups = "drop"
    ) %>%
    mutate(
      bin = factor(
        bin,
        levels = c(
          "below0", "0_2", "2_4",
          "4_6", "6_8", "8plus"
        )
      )
    ) %>%
    as.data.frame()
  
  return(data)
}
# summary stats
tabulateBins = function(df2){
  
  # ------------------------------------------------------------
  # 1. Calculate summary statistics
  # ------------------------------------------------------------
  
  tab <- df2 %>%
    group_by(bin) %>%
    summarise(
      n_predictions = sum(b_i > 0, na.rm = TRUE),
      mean_probability = mean(b_i, na.rm = TRUE),
      Q1 = quantile(b_i, 0.25, na.rm = TRUE),
      median = median(b_i, na.rm = TRUE),
      Q3 = quantile(b_i, 0.75, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    as.data.frame()
  
  # ------------------------------------------------------------
  # 2. Format bin labels
  # ------------------------------------------------------------
  
  bin_labels <- c(
    "below0" = "$<0$",
    "0_2" = "$0$--$2$",
    "2_4" = "$2$--$4$",
    "4_6" = "$4$--$6$",
    "6_8" = "$6$--$8$",
    "8plus" = "$\\geq 8$"
  )
  
  tab$bin <- unname(bin_labels[as.character(tab$bin)])
  
  # ------------------------------------------------------------
  # 3. Format numerical values
  # ------------------------------------------------------------
  
  tab$n_predictions <- as.character(tab$n_predictions)
  
  numeric_cols <- c(
    "mean_probability", "Q1", "median", "Q3"
  )
  
  tab[numeric_cols] <- lapply(
    tab[numeric_cols],
    function(x) sprintf("%.2f", x)
  )
  
  # ------------------------------------------------------------
  # 4. Rename columns
  # ------------------------------------------------------------
  
  names(tab) <- c(
    "Inflation bin (\\%)",
    "Positive predictions",
    "Mean",
    "Q1",
    "Median",
    "Q3"
  )
  
  # ------------------------------------------------------------
  # 5. Create LaTeX table
  # ------------------------------------------------------------
  
  xt <- xtable(
    tab,
    caption = paste(
      "Distribution of first-order probability beliefs",
      "across inflation bins."
    ),
    label = "tab:inflation_bins",
    align = c("l", "l", rep("c", 5))
  )
  
  print(
    xt,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "H",
    hline.after = c(-1, 0, nrow(tab))
  )
  
  return(invisible(xt))
}
tabulateBinsOriginal = function(df){
  
  # ------------------------------------------------------------
  # 1. Calculate summary statistics
  # ------------------------------------------------------------
  
  tab <- df %>%
    group_by(bin) %>%
    summarise(
      n_predictions = sum(b_i > 0, na.rm = TRUE),
      mean_probability = mean(b_i, na.rm = TRUE),
      Q1 = quantile(b_i, 0.25, na.rm = TRUE),
      median = median(b_i, na.rm = TRUE),
      Q3 = quantile(b_i, 0.75, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    as.data.frame()
  
  # ------------------------------------------------------------
  # 2. Format original inflation bin labels
  # ------------------------------------------------------------
  
  bin_labels <- c(
    "moreneg25" = "$< -25$",
    "neg15_neg25" = "$-25$--$-15$",
    "neg10_neg15" = "$-15$--$-10$",
    "neg8_neg10" = "$-10$--$-8$",
    "neg6_neg8" = "$-8$--$-6$",
    "neg4_neg6" = "$-6$--$-4$",
    "neg2_neg4" = "$-4$--$-2$",
    "0_neg2" = "$-2$--$0$",
    "0_2" = "$0$--$2$",
    "2_4" = "$2$--$4$",
    "4_6" = "$4$--$6$",
    "6_8" = "$6$--$8$",
    "8_10" = "$8$--$10$",
    "10_15" = "$10$--$15$",
    "15_25" = "$15$--$25$",
    "25plus" = "$>25$"
  )
  
  tab$bin <- unname(bin_labels[as.character(tab$bin)])
  
  # ------------------------------------------------------------
  # 3. Format numerical values
  # ------------------------------------------------------------
  
  tab$n_predictions <- as.character(tab$n_predictions)
  
  numeric_cols <- c(
    "mean_probability", "Q1", "median", "Q3"
  )
  
  tab[numeric_cols] <- lapply(
    tab[numeric_cols],
    function(x) sprintf("%.2f", x)
  )
  
  # ------------------------------------------------------------
  # 4. Rename columns
  # ------------------------------------------------------------
  
  names(tab) <- c(
    "Inflation bin (\\%)",
    "Nonzero beliefs (N)",
    "Mean",
    "Q1",
    "Median",
    "Q3"
  )
  
  # ------------------------------------------------------------
  # 5. Create LaTeX table
  # ------------------------------------------------------------
  
  xt <- xtable(
    tab,
    caption = paste(
      "Distribution of first-order probability beliefs",
      "across the original 16 inflation bins."
    ),
    label = "tab:inflation_bins_original",
    align = c("l", "l", rep("c", 5))
  )
  
  print(
    xt,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "H",
    hline.after = c(-1, 0, nrow(tab))
  )
  
  return(invisible(xt))
}
# run regressions for linear equivalence
runRegressions = function(df2){

  #dat <- aggregateBins(df2)
  dat = df2
  
  # ------------------------------------------------------------
  # 2. Reshape to one observation per respondent
  # ------------------------------------------------------------
  
  reg_data <- dat %>%
    select(userId, bin, b_i, m_i) %>%
    pivot_wider(
      names_from = bin,
      values_from = c(b_i, m_i)
    ) %>%
    left_join(
      df2 %>%
        distinct(userId, perceived_inflation),
      by = "userId"
    ) %>%
    filter(
      !is.na(perceived_inflation),
      if_all(starts_with("b_i_"), ~ !is.na(.x)),
      if_all(starts_with("m_i_"), ~ !is.na(.x))
    ) %>%
    as.data.frame()
  
  # ------------------------------------------------------------
  # 3. Run one regression for each state
  # ------------------------------------------------------------
  
  states <- c(
    "below0", "0_2", "2_4",
    "4_6", "6_8", "8plus"
  )
  
  # Omit one first-order probability to avoid multicollinearity
  reference_state <- "below0"
  
  regressors <- paste0(
    "b_i_", states[states != reference_state]
  )
  
  # Run regressions
  models <- lapply(states, function(state){
    
    formula <- as.formula(
      paste0(
        "m_i_", state,
        " ~ (",
        paste(regressors, collapse = " + "),
        ") * perceived_inflation"
      )
    )
    
    lm(formula, data = reg_data)
  })
  
  names(models) <- states
  
  # ------------------------------------------------------------
  # 4. Return regression models
  # ------------------------------------------------------------
  
  return(models)
}
tabulateRegressions = function(reg_models){
  
  # ------------------------------------------------------------
  # 1. Extract coefficients and standard errors
  # ------------------------------------------------------------
  
  models <- lapply(reg_models, summary)
  
  coef_names <- unique(unlist(
    lapply(models, function(m) rownames(m$coefficients))
  ))
  
  # ------------------------------------------------------------
  # 2. Define variable labels
  # ------------------------------------------------------------
  
  variable_labels <- c(
    "(Intercept)" = "Constant",
    "b_i_0_2" = "$b_i(0-2)$",
    "b_i_2_4" = "$b_i(2-4)$",
    "b_i_4_6" = "$b_i(4-6)$",
    "b_i_6_8" = "$b_i(6-8)$",
    "b_i_8plus" = "$b_i(>8)$",
    "perceived_inflation" = "$z_i$",
    "b_i_0_2:perceived_inflation" =
      "$b_i(0-2) \\times z_i$",
    "b_i_2_4:perceived_inflation" =
      "$b_i(2-4) \\times z_i$",
    "b_i_4_6:perceived_inflation" =
      "$b_i(4-6) \\times z_i$",
    "b_i_6_8:perceived_inflation" =
      "$b_i(6-8) \\times z_i$",
    "b_i_8plus:perceived_inflation" =
      "$b_i(>8) \\times z_i$"
  )
  
  # ------------------------------------------------------------
  # 3. Construct coefficient and standard error rows
  # ------------------------------------------------------------
  
  tab <- data.frame(
    Variable = character(),
    stringsAsFactors = FALSE
  )
  
  for(j in seq_along(models)){
    tab[[paste0("Model", j)]] <- character()
  }
  
  for(variable in coef_names){
    
    label <- if(variable %in% names(variable_labels)){
      unname(variable_labels[variable])
    } else {
      variable
    }
    
    coef_row <- c(label)
    se_row <- c("")
    
    for(j in seq_along(models)){
      
      coefs <- models[[j]]$coefficients
      
      if(variable %in% rownames(coefs)){
        
        estimate <- coefs[variable, "Estimate"]
        se <- coefs[variable, "Std. Error"]
        p <- coefs[variable, "Pr(>|t|)"]
        
        stars <- ifelse(
          p < 0.01, "***",
          ifelse(
            p < 0.05, "**",
            ifelse(p < 0.1, "*", "")
          )
        )
        
        coef_row <- c(
          coef_row,
          paste0(sprintf("%.2f", estimate), stars)
        )
        
        se_row <- c(
          se_row,
          paste0("(", sprintf("%.2f", se), ")")
        )
        
      } else {
        
        coef_row <- c(coef_row, "")
        se_row <- c(se_row, "")
        
      }
    }
    
    tab[nrow(tab) + 1, ] <- coef_row
    tab[nrow(tab) + 1, ] <- se_row
  }
  
  # ------------------------------------------------------------
  # 4. Add model statistics
  # ------------------------------------------------------------
  
  add_stat <- function(label, values){
    
    new_row <- c(label, as.character(values))
    
    tab[nrow(tab) + 1, ] <<- new_row
  }
  
  # Observations
  add_stat(
    "Observations",
    sapply(reg_models, nobs)
  )
  
  # R-squared
  add_stat(
    "$R^2$",
    sapply(models, function(m){
      sprintf("%.2f", m$r.squared)
    })
  )
  
  # F-statistic
  add_stat(
    "F-statistic",
    sapply(models, function(m){
      sprintf("%.2f", unname(m$fstatistic[1]))
    })
  )
  
  # Overall F-test p-value
  add_stat(
    "p-value",
    sapply(models, function(m){
      
      f <- m$fstatistic
      
      p <- pf(
        f[1],
        f[2],
        f[3],
        lower.tail = FALSE
      )
      
      if(p < 0.001){
        return("$<0.001$")
      } else {
        return(sprintf("%.3f", p))
      }
    })
  )
  
  # ------------------------------------------------------------
  # 5. Create LaTeX table
  # ------------------------------------------------------------
  
  state_labels <- c(
    "below0" = "$m_i(<0)$",
    "0_2" = "$m_i(0-2)$",
    "2_4" = "$m_i(2-4)$",
    "4_6" = "$m_i(4-6)$",
    "6_8" = "$m_i(6-8)$",
    "8plus" = "$m_i(>8)$"
  )
  
  model_names <- names(reg_models)
  
  if(is.null(model_names)){
    model_names <- names(state_labels)[seq_along(models)]
  }
  
  names(tab) <- c(
    "Variable",
    unname(state_labels[model_names])
  )
  
  xt <- xtable(
    tab,
    caption = paste(
      "Regressions of second-order inflation beliefs",
      "on first-order beliefs, perceived inflation,",
      "and their interactions."
    ),
    label = "tab:inflation_regressions",
    align = c("l", "l", rep("c", length(models)))
  )
  
  # ------------------------------------------------------------
  # 6. Print LaTeX table with significance note
  # ------------------------------------------------------------
  
  print(
    xt,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "htbp",
    hline.after = c(
      -1, 0,
      2 * length(coef_names),
      nrow(tab)
    ),
    add.to.row = list(
      pos = list(nrow(tab)),
      command = paste0(
        "\\multicolumn{7}{l}{",
        "\\footnotesize{Notes: Standard errors in parentheses. ",
        "$^{***}p<0.01$, ",
        "$^{**}p<0.05$, ",
        "$^{*}p<0.10$.}",
        "} \\\\ \n"
      )
    )
  )
  
  return(invisible(xt))
}
testParams = function(reg_models){
  
  results <- map_dfr(names(reg_models), function(state){
    
    model <- reg_models[[state]]
    
    # Identify coefficients involving perceived inflation
    restrictions <- names(coef(model))[
      grepl("perceived_inflation", names(coef(model)))
    ]
    
    # Joint F-test
    test <- car::linearHypothesis(
      model,
      paste0(restrictions, " = 0")
    )
    
    data.frame(
      state = state,
      F_stat = test$F[2],
      p_value = test$`Pr(>F)`[2]
    )
  })
  
  return(results)
}
testLinearEquivalence = function(reg_models){
  
  # 1. Extract the common regression design matrix
  X <- model.matrix(reg_models[[1]])
  
  # 2. Extract five dependent variables
  # Omit one state because probabilities sum to 100
  Y <- do.call(
    cbind,
    lapply(reg_models[-1], function(model){
      model.response(model.frame(model))
    })
  )
  
  colnames(Y) <- names(reg_models)[-1]
  
  # 3. Construct multivariate regression
  # Using the same observations and regressors
  reg_data <- as.data.frame(X)
  reg_data$Y <- I(Y)
  
  model <- lm(Y ~ X - 1)
  
  # 4. Identify coefficients involving perceived inflation
  restrictions <- colnames(X)[
    grepl("perceived_inflation", colnames(X))
  ]
  
  # 5. Joint multivariate test
  test <- car::linearHypothesis(
    model,
    paste0("X", restrictions, " = 0"),
    test = "Wilks"
  )
  
  return(test)
}
# plots
plotFirstOrderBeliefs = function(df2){
  
  # ------------------------------------------------------------
  # 1. Create four perceived inflation groups
  # ------------------------------------------------------------
  
  respondents <- df2 %>%
    distinct(userId, perceived_inflation) %>%
    filter(!is.na(perceived_inflation)) %>%
    mutate(
      inflation_group = ntile(perceived_inflation, 4)
    )
  
  # Calculate actual ranges for each group
  group_labels <- respondents %>%
    group_by(inflation_group) %>%
    summarise(
      min_pi = min(perceived_inflation),
      max_pi = max(perceived_inflation),
      .groups = "drop"
    ) %>%
    mutate(
      label = paste0(
        min_pi, "–", max_pi, "%"
      )
    )
  
  respondents <- respondents %>%
    mutate(
      inflation_group = factor(
        inflation_group,
        levels = 1:4,
        labels = group_labels$label
      )
    )
  
  # ------------------------------------------------------------
  # 2. Assign groups to first-order beliefs
  # ------------------------------------------------------------
  
  plot_data <- df2 %>%
    left_join(
      respondents %>%
        select(userId, inflation_group),
      by = "userId"
    ) %>%
    filter(
      !is.na(inflation_group),
      !is.na(b_i)
    )
  
  # ------------------------------------------------------------
  # 3. Calculate average first-order beliefs
  # ------------------------------------------------------------
  
  plot_data <- plot_data %>%
    group_by(inflation_group, bin) %>%
    summarise(
      mean_b = mean(b_i, na.rm = TRUE),
      .groups = "drop"
    )
  
  # ------------------------------------------------------------
  # 4. Plot side-by-side bars
  # ------------------------------------------------------------
  
  p <- ggplot(
    plot_data,
    aes(
      x = inflation_group,
      y = mean_b,
      fill = bin
    )
  ) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.75,
      color = "white",
      linewidth = 0.2
    ) +
    scale_fill_brewer(
      palette = "Spectral",
      direction = -1,
      breaks = c(
        "below0", "0_2", "2_4",
        "4_6", "6_8", "8plus"
      ),
      labels = c(
        "<0", "0–2", "2–4",
        "4–6", "6–8", ">8"
      )
    ) +
    labs(
      x = "Perceived inflation, last 12 months (%)",
      y = "Average first-order belief (%)",
      fill = "Future inflation (next 12 months)"
    ) +
    guides(
      fill = guide_legend(nrow = 1)
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "top",
      legend.direction = "horizontal",
      axis.text.x = element_text(
        angle = 0,
        hjust = 0.5
      )
    )
  
  return(p)
}


######## MAIN

# read and prepare data
df = readCoibionData()
df2 = aggregateBins(df)

# summary stats
tabulateBins(df2)
tabulateBinsOriginal(df)

# regression analysis for linear equivalence
reg_models = runRegressions(df2)
lapply(reg_models, summary)
tabulateRegressions(reg_models)
test_results = testParams(reg_models)
testLinearEquivalence(reg_models)

# plots
pl_fob = plotFirstOrderBeliefs(df2)
ggsave("pl_fob_inflation.pdf",pl_fob,width = 8,height = 4.5)


