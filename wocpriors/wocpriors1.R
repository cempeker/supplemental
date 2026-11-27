######### Empirical analysis for "Single-question crowd wisdom with heterogeneous priors" by Cem Peker
######### Study 1 - Long-term risk forecasts

######## LIBRARIES
options(scipen = 999)
library(tidyverse)
library(ggplot2)
library(dplyr)
library(tidyr)
library(xtable)
library(car)
#library(patchwork)

######## FUNCTIONS
# read and prepare data
readData = function(){
  
  #### 1. Read raw data
  data_dir = "data/xptraw"
  xpt <- read_csv(
    file.path(data_dir, "forecasts_anon.csv"),,show_col_types = FALSE
  ) %>% as.data.frame()
  experts <- read_csv(
    file.path(data_dir, "expertsG1_anon.csv"),show_col_types = FALSE
  ) %>% as.data.frame()
  supers <- read_csv(
    file.path(data_dir, "supers_anon.csv"),
    show_col_types = FALSE
  ) %>% as.data.frame()
  
  
  #### 2. Construct Stage-1 XPT forecast data
  # Identify question sets for which reciprocal (second-order) beliefs were elicited
  reciprocal_sets <- xpt %>%
    filter(
      stage == 1,
      str_detect(
        questionName,
        fixed("Other Experts' Beliefs", ignore_case = TRUE)
      )
    ) %>%
    distinct(setName) %>%
    pull(setName)
  
  # Keep Stage-1 first- and second-order beliefs
  xpt <- xpt %>%
    filter(
      stage == 1,
      setName %in% reciprocal_sets,
      answerText == "Probability",
      str_detect(
        questionName,
        regex(
          "Your Beliefs|Other Experts' Beliefs|Other Superforecasters' Beliefs",
          ignore_case = TRUE
        )
      )
    ) %>%
    
    # Keep the final Stage-1 submission if an individual
    # updated the same forecast within Stage 1
    group_by(userId, questionId) %>%
    slice_max(
      order_by = timestampId,
      n = 1,
      with_ties = FALSE
    ) %>%
    ungroup() %>%
    
    # Construct useful variables
    mutate(
      year = as.integer(str_extract(questionName, "\\d{4}")),
      belief_target = case_when(
        str_detect(
          questionName,
          fixed(
            "Other Superforecasters' Beliefs",
            ignore_case = TRUE
          )
        ) ~ "superforecaster",
        str_detect(
          questionName,
          fixed(
            "Other Experts' Beliefs",
            ignore_case = TRUE
          )
        ) ~ "expert",
        str_detect(
          questionName,
          fixed(
            "Your Beliefs",
            ignore_case = TRUE
          )
        ) ~ "own",
        
        TRUE ~ NA_character_
      ),
      # Explicitly classify participants using both ID lists.
      # Anyone appearing in neither list is left as NA.
      participant_group = case_when(
        userId %in% experts$userId ~ "expert",
        userId %in% supers$x ~ "superforecaster",
        TRUE ~ NA_character_
      )
    ) %>%
    select(
      userId,participant_group,setName,setId,questionName,questionId,year,belief_target,forecast,timestamp,timestampId,stage
    ) %>% as.data.frame()
  
  #rm(experts,supers,reciprocal_sets)
  
  
  # 3. Read and reshape public-survey data
  
  # Read only the public-survey supplement containing
  # first- and second-order belief data
  public_raw <- read_csv(
    file.path(data_dir, "public_supplement1_anon.csv"),
    show_col_types = FALSE
  ) %>%
    as.data.frame()
  
  # Read public-survey column mapping
  survey_map <- read_csv(
    file.path(data_dir, "survey_column_matches.csv"),
    show_col_types = FALSE
  ) %>%
    filter(
      beliefSet %in% c("Your", "Experts", "Superforecasters"),
      sheet == "public_supplement1"
    ) %>%
    mutate(
      year = as.integer(year),
      belief_target = case_when(
        beliefSet == "Your" ~ "own",
        beliefSet == "Experts" ~ "expert",
        beliefSet == "Superforecasters" ~ "superforecaster",
        TRUE ~ NA_character_
      )
    ) %>% as.data.frame()
  
  # Reshape public survey from wide to long format
  public_long <- public_raw %>%
    select(ID, Finished, any_of(survey_map$colName)) %>%
    pivot_longer(
      cols = any_of(survey_map$colName),
      names_to = "colName",
      values_to = "forecast"
    ) %>%
    left_join(
      survey_map,
      by = "colName"
    ) %>%
    filter(!is.na(forecast), !is.na(belief_target)) %>%
    mutate(
      participant_group = "layperson",
      source = "public_survey"
    ) %>%
    as.data.frame()
  
  #rm(survey_map)
  
  # 4. Combine XPT participants and public-survey respondents
  
  # Create a question crosswalk from XPT, used to attach the original XPT questionId and questionName to the public-survey data
  question_key <- xpt %>%
    distinct(setName, year, belief_target, setId, questionId, questionName) %>%
    as.data.frame()
  
  # Attach XPT question identifiers to public-survey data
  public_long <- public_long %>%
    left_join(
      question_key,
      by = c("setName", "year", "belief_target")
    ) %>%
    mutate(
      userId = paste0("lay_", ID),
      stage = NA_integer_,
      timestamp = NA_character_,
      timestampId = NA_integer_
    ) %>%
    select(userId, participant_group, source, setName, setId, questionName, questionId,
           year, belief_target, forecast, timestamp, timestampId, stage) %>%
    as.data.frame()
  
  # create all forecasts data set
  df <- bind_rows(
    xpt, public_long
  ) %>%
    arrange(
      setName, year, participant_group, userId, belief_target
    ) %>% as.data.frame()
  
  #rm(question_key, public_long, public_raw, xpt)
  
  return(df)
}
reshapeData = function(df){
  
  # Remove participant-question-year cells where ANY belief is invalid
  df_clean <- df %>%
    group_by(userId, participant_group, setName, setId, year) %>%
    filter(
      all(
        is.na(forecast) |
          (forecast >= 0 & forecast <= 100)
      )
    ) %>%
    ungroup()
  
  # Reshape data for analysis
  df_wide <- df_clean %>%
    select(userId, participant_group, setName, setId, year, belief_target, forecast) %>%
    pivot_wider(
      names_from = belief_target,
      values_from = forecast
    ) %>%
    rename(
      b_i = own,
      m_expert = expert,
      m_super = superforecaster
    ) %>%
    as.data.frame()
  
  rho_expert <- 80 / 169
  rho_super  <- 89 / 169
  
  df_wide <- df_wide %>%
    mutate(
      m_i = case_when(
        participant_group %in% c("expert", "superforecaster") ~
          rho_expert * m_expert + rho_super * m_super,
        TRUE ~ NA_real_
      )
    ) %>%
    as.data.frame()
  
  return(df_wide)
}
# summary stats and basic tests
testFirstOrderBeliefs = function(df2){
  
  # ------------------------------------------------------------
  # 1. Experts vs. superforecasters only: Wilcoxon rank-sum test
  # ------------------------------------------------------------
  
  results_two_groups <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster"),
      !is.na(b_i)
    ) %>%
    group_by(setName, year) %>%
    group_modify(~{
      
      test <- wilcox.test(
        b_i ~ participant_group,
        data = .x,
        exact = FALSE
      )
      
      data.frame(
        N = nrow(.x),
        groups = "expert, superforecaster",
        
        median_expert = median(
          .x$b_i[.x$participant_group == "expert"],
          na.rm = TRUE
        ),
        
        median_super = median(
          .x$b_i[.x$participant_group == "superforecaster"],
          na.rm = TRUE
        ),
        
        statistic = unname(test$statistic),
        p_value = test$p.value
      )
      
    }) %>%
    ungroup() %>%
    mutate(question_number = as.integer(str_extract(setName, "^\\d+"))) %>%
    arrange(question_number, year) %>%
    select(-question_number) %>%
    as.data.frame()
  
  
  # ------------------------------------------------------------
  # 2. Experts vs. superforecasters vs. laypeople:
  #    Kruskal-Wallis test, only where all three groups exist
  # ------------------------------------------------------------
  
  results_three_groups <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster", "layperson"),
      !is.na(b_i)
    ) %>%
    group_by(setName, year) %>%
    filter(n_distinct(participant_group) == 3) %>%
    group_modify(~{
      
      test <- kruskal.test(
        b_i ~ participant_group,
        data = .x
      )
      
      data.frame(
        N = nrow(.x),
        groups = "expert, layperson, superforecaster",
        
        median_expert = median(
          .x$b_i[.x$participant_group == "expert"],
          na.rm = TRUE
        ),
        
        median_super = median(
          .x$b_i[.x$participant_group == "superforecaster"],
          na.rm = TRUE
        ),
        
        median_layperson = median(
          .x$b_i[.x$participant_group == "layperson"],
          na.rm = TRUE
        ),
        
        statistic = unname(test$statistic),
        df = unname(test$parameter),
        p_value = test$p.value
      )
      
    }) %>%
    ungroup() %>%
    mutate(question_number = as.integer(str_extract(setName, "^\\d+"))) %>%
    arrange(question_number, year) %>%
    select(-question_number) %>%
    as.data.frame()
  
  
  return(
    list(
      two_groups = results_two_groups,
      three_groups = results_three_groups
    )
  )
}
tabulateFirstOrderBeliefs = function(test_fob){
  
  # ------------------------------------------------------------
  # 1. Experts vs. superforecasters: Wilcoxon rank-sum tests
  # ------------------------------------------------------------
  
  tab_two <- test_fob$two_groups %>%
    mutate(
      cell = ifelse(
        p_value < 0.0001,
        sprintf("$W = %.1f$, $p < 0.0001$", statistic),
        sprintf("$W = %.1f$, $p = %.4f$", statistic, p_value)
      )
    ) %>%
    select(setName, year, cell) %>%
    pivot_wider(names_from = year, values_from = cell) %>%
    mutate(question_number = as.integer(str_extract(setName, "^\\d+"))) %>%
    arrange(question_number) %>%
    select(-question_number)
  
  names(tab_two) <- c("Question", "2030", "2050", "2100")
  
  xt_two <- xtable(
    tab_two,
    caption = "Wilcoxon rank-sum tests of first-order beliefs: experts versus superforecasters.",
    label = "tab:fob_wilcoxon",
    align = c("l", "p{6cm}", "p{3.5cm}", "p{3.5cm}", "p{3.5cm}")
  )
  
  
  # ------------------------------------------------------------
  # 2. Experts vs. superforecasters vs. laypeople:
  #    Kruskal-Wallis tests
  # ------------------------------------------------------------
  
  tab_three <- test_fob$three_groups %>%
    mutate(
      cell = ifelse(
        p_value < 0.0001,
        sprintf("$\\chi^2 = %.2f$, $p < 0.0001$", statistic),
        sprintf("$\\chi^2 = %.2f$, $p = %.4f$", statistic, p_value)
      )
    ) %>%
    select(setName, year, cell) %>%
    pivot_wider(names_from = year, values_from = cell) %>%
    mutate(question_number = as.integer(str_extract(setName, "^\\d+"))) %>%
    arrange(question_number) %>%
    select(-question_number)
  
  names(tab_three) <- c("Question", "2030", "2050", "2100")
  
  xt_three <- xtable(
    tab_three,
    caption = "Kruskal--Wallis tests of first-order beliefs: experts, superforecasters, and laypeople.",
    label = "tab:fob_kw",
    align = c("l", "p{6cm}", "p{3.5cm}", "p{3.5cm}", "p{3.5cm}")
  )
  
  
  # ------------------------------------------------------------
  # Print both LaTeX tables
  # ------------------------------------------------------------
  
  print(
    xt_two,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "htbp",
    hline.after = c(-1, 0, nrow(tab_two))
  )
  
  cat("\n\n")
  
  print(
    xt_three,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "htbp",
    hline.after = c(-1, 0, nrow(tab_three))
  )
  
  return(
    invisible(
      list(
        two_groups = xt_two,
        three_groups = xt_three
      )
    )
  )
}
testFullRankCondition = function(df2){
  
  results <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster"),
      !is.na(b_i)
    ) %>%
    group_by(setName, year) %>%
    group_modify(~{
      
      # Convert percentage forecasts to probabilities
      b1 <- .x$b_i / 100
      
      # Construct first-order belief matrix
      B <- cbind(
        state1 = b1,
        state0 = 1 - b1
      )
      
      # Calculate matrix rank
      rank_B <- qr(B)$rank
      
      data.frame(
        N = nrow(B),
        rank = rank_B,
        K = ncol(B),
        full_rank = (rank_B == ncol(B)),
        distinct_beliefs = n_distinct(b1)
      )
      
    }) %>%
    ungroup() %>%
    mutate(
      question = as.integer(str_extract(setName, "^\\d+"))
    ) %>%
    arrange(question, year) %>%
    select(
      question, year, N, rank, K,
      full_rank, distinct_beliefs
    ) %>%
    as.data.frame()
  
  return(results)
}
tabulateFullRankCondition = function(rank_results){
  
  tab <- rank_results %>%
    mutate(
      full_rank = ifelse(full_rank, "Yes", "No")
    ) %>%
    select(
      question, year, N, rank, K,
      full_rank, distinct_beliefs
    )
  
  names(tab) <- c(
    "Question", "Year", "$N$", "Rank",
    "$K$", "Full Rank", "Distinct Beliefs"
  )
  
  xt <- xtable(
    tab,
    caption = "Full column rank condition of the first-order belief matrix.",
    label = "tab:fullrank",
    align = c("l", "c", "c", "c", "c", "c", "c", "c")
  )
  
  print(
    xt,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "htbp",
    hline.after = c(-1, 0, nrow(tab))
  )
  
  return(invisible(xt))
}
testStateSeparation = function(df2){
  
  # Keep pooled expert and superforecaster data
  id_data <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster"),
      !is.na(b_i),
      !is.na(m_i)
    )
  
  results <- id_data %>%
    group_by(setName, year) %>%
    group_modify(~{
      
      # Convert percentages to probabilities
      b1 <- .x$b_i / 100
      m1 <- .x$m_i / 100
      
      # First-order belief matrix
      B <- cbind(
        state1 = b1,
        state0 = 1 - b1
      )
      
      # Second-order belief matrix
      M <- cbind(
        state1 = m1,
        state0 = 1 - m1
      )
      
      # Check full column rank
      rank_B <- qr(B)$rank
      
      if(rank_B < 2){
        return(data.frame(
          N = nrow(B),
          A11 = NA_real_,
          A12 = NA_real_,
          A21 = NA_real_,
          A22 = NA_real_,
          realized_state1 = mean(b1),
          realized_state0 = mean(1 - b1),
          state_separating = NA
        ))
      }
      
      # Recover A using OLS
      A_hat <- solve(
        t(B) %*% B,
        t(B) %*% M
      )
      
      # Constrain estimated entries to [0, 1]
      A_hat <- pmin(pmax(A_hat, 0), 1)
      
      # Realized average first-order predictions
      realized <- colMeans(B)
      
      # Check state separation
      state_separating <- sqrt(
        sum((A_hat[1, ] - A_hat[2, ])^2)
      ) > 1e-8
      
      data.frame(
        N = nrow(B),
        A11 = A_hat[1, 1],
        A12 = A_hat[1, 2],
        A21 = A_hat[2, 1],
        A22 = A_hat[2, 2],
        realized_state1 = realized[1],
        realized_state0 = realized[2],
        state_separating = state_separating
      )
      
    }) %>%
    ungroup() %>%
    mutate(
      question = as.integer(str_extract(setName, "^\\d+"))
    ) %>%
    arrange(question, year) %>%
    select(
      question, year, N,
      A11, A12, A21, A22,
      realized_state1, realized_state0,
      state_separating
    ) %>%
    as.data.frame()
  
  return(results)
}
tabulateStateSeparation = function(state_separation){
  
  tab <- state_separation %>%
    mutate(
      state_separating = ifelse(state_separating, "Yes", "No")
    ) %>%
    select(
      question, year, N,
      A11, A12, A21, A22,
      realized_state1, realized_state0,
      state_separating
    )
  
  names(tab) <- c(
    "Question", "Year", "$N$",
    "$\\widehat A_{11}$",
    "$\\widehat A_{12}$",
    "$\\widehat A_{21}$",
    "$\\widehat A_{22}$",
    "$\\bar b_{N1}$",
    "$\\bar b_{N0}$",
    "State Separation"
  )
  
  xt <- xtable(
    tab,
    digits = c(0, 0, 0, 0, 3, 3, 3, 3, 3, 3, 0),
    caption = "Estimated state-contingent average predictions and state separation.",
    label = "tab:stateseparation",
    align = c("l", rep("c", 10))
  )
  
  print(
    xt,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "htbp",
    hline.after = c(-1, 0, nrow(tab))
  )
  
  return(invisible(xt))
}
# run regressions for linear equivalence
runSingleRegression = function(data){
  
  model <- lm(
    m_i ~ b_i * expert_dummy,
    data = data
  )
  
  return(model)
}
runRegressions = function(df2){
  
  reg_data <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster"),
      !is.na(b_i),
      !is.na(m_i)
    ) %>%
    mutate(
      expert_dummy = as.integer(participant_group == "expert")
    )
  
  # Split data by question and year
  data_list <- reg_data %>%
    group_by(setName, year) %>%
    group_split()
  
  # Create names for each question-year combination
  model_names <- data_list %>%
    map_chr(~ paste0(
      unique(.x$setName),
      " - ",
      unique(.x$year)
    ))
  
  # Run one regression for each question-year combination
  models <- data_list %>%
    map(runSingleRegression)
  names(models) <- model_names
  
  return(models)
}
tabulateRegressions = function(reg_models){
  
  results <- map_dfr(names(reg_models), function(model_name){
    
    model <- reg_models[[model_name]]
    sm <- summary(model)
    ci <- confint(model, level = 0.95)
    
    year <- as.integer(str_extract(model_name, "\\d{4}$"))
    setName <- str_remove(model_name, " - \\d{4}$")
    question <- as.integer(str_extract(setName, "^\\d+"))
    
    # Detect whether this is a levels or log-log regression
    coef_names <- rownames(sm$coefficients)
    
    if ("log_b_i" %in% coef_names) {
      b_name <- "log_b_i"
      interaction_name <- "log_b_i:expert_dummy"
    } else {
      b_name <- "b_i"
      interaction_name <- "b_i:expert_dummy"
    }
    
    fstat <- sm$fstatistic
    f_value <- unname(fstat[1])
    f_p <- pf(
      fstat[1],
      fstat[2],
      fstat[3],
      lower.tail = FALSE
    )
    
    format_ci <- function(row){
      lower <- ci[row, 1]
      upper <- ci[row, 2]
      
      sprintf("[%.2f, %.2f]", lower, upper)
    }
    
    model_text <- ifelse(
      f_p < 0.001,
      sprintf("$F = %.2f$, $p < 0.001$", f_value),
      sprintf("$F = %.2f$, $p = %.3f$", f_value, f_p)
    )
    
    data.frame(
      question_year = paste0(question, "-", year),
      question = question,
      year = year,
      beta0 = format_ci("(Intercept)"),
      beta1 = format_ci(b_name),
      beta2 = format_ci("expert_dummy"),
      beta3 = format_ci(interaction_name),
      model = model_text
    )
  })
  
  tab <- results %>%
    arrange(question, year) %>%
    select(question_year, beta0, beta1, beta2, beta3, model)
  
  names(tab) <- c(
    "Question-Year",
    "$\\beta_0$",
    "$\\beta_1$",
    "$\\beta_2$",
    "$\\beta_3$",
    "Model"
  )
  
  xt <- xtable(
    tab,
    align = c("l", "c", "c", "c", "c", "c", "c")
  )
  
  print(
    xt,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "htbp",
    hline.after = c(-1, 0, nrow(tab))
  )
  
  return(invisible(xt))
}
testParams = function(reg_models){
  
  results <- map_dfr(names(reg_models), function(model_name){
    
    model <- reg_models[[model_name]]
    
    year <- as.integer(str_extract(model_name, "\\d{4}$"))
    setName <- str_remove(model_name, " - \\d{4}$")
    question <- as.integer(str_extract(setName, "^\\d+"))
    
    test <- car::linearHypothesis(
      model,
      c(
        "expert_dummy = 0",
        "b_i:expert_dummy = 0"
      )
    )
    
    data.frame(
      question_year = paste0(question, "-", year),
      question = question,
      year = year,
      F_stat = test$F[2],
      p_value = test$`Pr(>F)`[2]
    )
  })
  
  results <- results %>%
    arrange(question, year) %>%
    as.data.frame()
  
  return(results)
}
tabulateTestResults = function(test_result){
  
  tab <- test_result %>%
    mutate(
      p_text = ifelse(
        p_value < 0.001,
        "$p < 0.001$",
        sprintf("$p = %.3f$", p_value)
      ),
      test = sprintf("$F = %.2f$, %s", F_stat, p_text)
    ) %>%
    arrange(question, year) %>%
    select(question_year, test)
  
  # Split into two blocks
  left_block <- tab[1:15, ]
  right_block <- tab[16:30, ]
  
  # Combine side by side
  tab_wide <- data.frame(
    question_year_1 = left_block$question_year,
    test_1 = left_block$test,
    question_year_2 = right_block$question_year,
    test_2 = right_block$test
  )
  
  names(tab_wide) <- c(
    "Question-Year",
    "Joint Test",
    "Question-Year",
    "Joint Test"
  )
  
  xt <- xtable(
    tab_wide,
    align = c("l", "c", "c", "c", "c")
  )
  
  print(
    xt,
    include.rownames = FALSE,
    sanitize.text.function = identity,
    floating = TRUE,
    table.placement = "htbp",
    hline.after = c(-1, 0, nrow(tab_wide))
  )
  
  return(invisible(xt))
}
# plots
plotFobDiff = function(df2, n_boot = 2000, seed = 123){
  
  set.seed(seed)
  
  # Keep expert and superforecaster first-order beliefs
  plot_data <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster"),
      !is.na(b_i)
    ) %>%
    mutate(
      question = as.integer(str_extract(setName, "^\\d+"))
    )
  
  # Difference in medians and bootstrap confidence intervals
  diff_data <- plot_data %>%
    group_by(question, year) %>%
    group_modify(~{
      
      expert <- .x$b_i[
        .x$participant_group == "expert"
      ]
      
      super <- .x$b_i[
        .x$participant_group == "superforecaster"
      ]
      
      # Observed difference in medians
      estimate <- median(expert) - median(super)
      
      # Bootstrap:
      # resample independently within each group
      boot_diff <- replicate(
        n_boot,
        {
          expert_boot <- sample(
            expert,
            size = length(expert),
            replace = TRUE
          )
          
          super_boot <- sample(
            super,
            size = length(super),
            replace = TRUE
          )
          
          median(expert_boot) - median(super_boot)
        }
      )
      
      # Percentile bootstrap 95% CI
      ci <- quantile(
        boot_diff,
        probs = c(0.025, 0.975),
        na.rm = TRUE,
        names = FALSE
      )
      
      data.frame(
        estimate = estimate,
        conf_low = ci[1],
        conf_high = ci[2]
      )
    }) %>%
    ungroup() %>%
    mutate(
      year = factor(
        year,
        levels = c(2030, 2050, 2100)
      )
    )
  
  # Plot
  p <- ggplot(
    diff_data,
    aes(
      x = factor(question),
      y = estimate,
      color = year,
      shape = year,
      group = year
    )
  ) +
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      linewidth = 0.6
    ) +
    
    geom_errorbar(
      aes(
        ymin = conf_low,
        ymax = conf_high
      ),
      position = position_dodge(width = 0.6),
      width = 0.15,
      linewidth = 0.8
    ) +
    geom_point(
      position = position_dodge(width = 0.6),
      size = 3
    ) +
    labs(
      x = "Question",
      y = "Diff in median FO beliefs (pp)",
      color = "Horizon",
      shape = "Horizon"
    ) +
    theme_classic(base_size = 14) +
    theme(
      legend.position = "top"
    )
  
  return(p)
}
plotFob = function(df2){
  
  plot_data <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster"),
      !is.na(b_i)
    )
  
  data_list <- plot_data %>%
    group_by(setName, year) %>%
    group_split()
  
  plot_names <- map_chr(
    data_list,
    ~ paste0(
      unique(.x$setName),
      " - ",
      unique(.x$year)
    )
  )
  
  plots <- map(data_list, function(plot_df){
    
    ggplot(
      plot_df,
      aes(
        x = participant_group,
        y = b_i,
        color = participant_group
      )
    ) +
      geom_boxplot(
        width = 0.55,
        outlier.shape = NA,
        linewidth = 0.8
      ) +
      geom_jitter(
        width = 0.12,
        size = 2,
        alpha = 0.6
      ) +
      scale_color_manual(
        values = c(
          "expert" = "red",
          "superforecaster" = "darkturquoise"
        )
      ) +
      scale_x_discrete(
        labels = c(
          "expert" = "Experts",
          "superforecaster" = "Superforecasters"
        )
      ) +
      labs(
        x = NULL,
        y = "First-order belief"
      ) +
      theme_classic(base_size = 14) +
      theme(
        legend.position = "none"
      )
  })
  
  names(plots) <- plot_names
  
  return(plots)
}
plotFobSlide = function(df2){
  
  plot_data <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster"),
      !is.na(b_i)
    )
  
  data_list <- plot_data %>%
    group_by(setName, year) %>%
    group_split()
  
  plot_names <- map_chr(
    data_list,
    ~ paste0(
      unique(.x$setName),
      " - ",
      unique(.x$year)
    )
  )
  
  plots <- map(data_list, function(plot_df){
    
    ggplot(
      plot_df,
      aes(
        x = b_i,
        y = participant_group,
        color = participant_group
      )
    ) +
      geom_boxplot(
        width = 0.55,
        outlier.shape = NA,
        linewidth = 0.8
      ) +
      geom_jitter(
        height = 0.12,
        width = 0,
        size = 2,
        alpha = 0.6
      ) +
      scale_color_manual(
        values = c(
          "expert" = "red",
          "superforecaster" = "darkturquoise"
        )
      ) +
      scale_y_discrete(
        labels = c(
          "expert" = "Experts",
          "superforecaster" = "Superforecasters"
        )
      ) +
      labs(
        x = "First-order belief",
        y = NULL
      ) +
      theme_classic(base_size = 14) +
      theme(
        legend.position = "none"
      )
  })
  
  names(plots) <- plot_names
  
  return(plots)
}
plotLinear = function(df2){
  
  plot_data <- df2 %>%
    filter(
      participant_group %in% c("expert", "superforecaster"),
      !is.na(b_i),
      !is.na(m_i)
    )
  
  data_list <- plot_data %>%
    group_by(setName, year) %>%
    group_split()
  
  plot_names <- map_chr(
    data_list,
    ~ paste0(
      unique(.x$setName),
      " - ",
      unique(.x$year)
    )
  )
  
  plots <- map(data_list, function(plot_df){
    
    ggplot(
      plot_df,
      aes(
        x = b_i,
        y = m_i,
        color = participant_group,
        shape = participant_group
      )
    ) +
      
      # Data points
      geom_point(
        size = 3,
        alpha = 0.8
      ) +
      
      # Group-specific regression lines with 95% confidence bands
      geom_smooth(
        method = "lm",
        se = TRUE,
        level = 0.95,
        aes(
          linetype = participant_group,
          fill = participant_group
        ),
        linewidth = 1.1,
        alpha = 0.15
      ) +
      
      # Pooled regression line without confidence band
      geom_smooth(
        aes(
          x = b_i,
          y = m_i,
          color = "All",
          linetype = "All"
        ),
        method = "lm",
        se = FALSE,
        inherit.aes = FALSE,
        linewidth = 1.1
      ) +
      
      # Colors
      scale_color_manual(
        values = c(
          "expert" = "red",
          "superforecaster" = "darkturquoise",
          "All" = "black"
        ),
        breaks = c(
          "expert",
          "superforecaster",
          "All"
        ),
        labels = c(
          "expert" = "Experts",
          "superforecaster" = "Superforecasters",
          "All" = "All"
        )
      ) +
      
      # Confidence-band colors
      scale_fill_manual(
        values = c(
          "expert" = "red",
          "superforecaster" = "darkturquoise"
        ),
        guide = "none"
      ) +
      
      # Point shapes
      scale_shape_manual(
        values = c(
          "expert" = 16,
          "superforecaster" = 17
        ),
        guide = "none"
      ) +
      
      # Line types
      scale_linetype_manual(
        values = c(
          "expert" = "dashed",
          "superforecaster" = "dashed",
          "All" = "solid"
        ),
        guide = "none"
      ) +
      
      # Single legend, without confidence-band shading
      guides(
        color = guide_legend(
          override.aes = list(
            shape = c(16, 17, NA),
            linetype = c("dashed", "dashed", "solid"),
            linewidth = c(1.1, 1.1, 1.1),
            alpha = c(0.8, 0.8, 1),
            fill = NA
          )
        )
      ) +
      
      labs(
        x = "First-order belief",
        y = "Second-order belief",
        color = NULL
      ) +
      
      theme_classic(base_size = 14) +
      
      theme(
        legend.position = c(0.08, 0.90),
        legend.justification = c(0, 1),
        legend.background = element_rect(
          fill = "white",
          color = "black",
          linewidth = 0.5
        ),
        legend.key = element_rect(
          fill = "white",
          color = NA
        )
      )
  })
  
  names(plots) <- plot_names
  
  return(plots)
}

######## MAIN
# read data
df = readData()
df2 = reshapeData(df)
# summary statistics and tests
test_fob = testFirstOrderBeliefs(df2)
tabulateFirstOrderBeliefs(test_fob)
# regression analysis
reg_models = runRegressions(df2)
tabulateRegressions(reg_models)
# tests
test_result = testParams(reg_models)
tabulateTestResults(test_result)
# plots
pl_fob_diff = plotFobDiff(df2)
ggsave("pl_fob_diff.pdf",pl_fob_diff,width = 7,height = 4.2)
pl_fob = plotFob(df2)
pl_fob_slide = plotFobSlide(df2)
pl_linear = plotLinear(df2)
ggsave("pl_fob.pdf",pl_fob[[30]],width = 3,height = 4)
ggsave("pl_fob_slide.pdf",pl_fob_slide[[30]],width = 6,height = 3)
ggsave("pl_linear.pdf",pl_linear[[30]],width = 6,height = 4.5)
