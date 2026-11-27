######### Empirical analysis for "Single-question crowd wisdom with heterogeneous priors" by Cem Peker
######### Study 3 - General Knowledge questions

### LIBRARIES

set.seed(123)
library(tidyverse)
library(reshape2)
library(ggplot2)
library(mclust)
library(xtable)
library(splines)

### FUNCTIONS

# read Wilkening et al. (2022) data 
getGradesData = function(){
  
  # read raw data, responses to Grades questions
  dataset_names = c('r2a_rawdata','r2b_rawdata','r2c_rawdata','r2d_rawdata','r2e_rawdata')
  dataset_links = paste0('./data/wilkening2022/',dataset_names,'.csv')
  dat_gr = NULL
  subject_count = 0
  
  for(i in 1:5){
    
    # read raw data, part i
    dat_gr_temp = as.data.frame(read.csv(dataset_links[i], header = FALSE))
    dat_gr_temp$Dataset = i
    dat_gr_temp$subject = subject_count + 1:nrow(dat_gr_temp)
    subject_count = subject_count + nrow(dat_gr_temp)
    
    # select forecast data, rename columns
    colnames(dat_gr_temp) = c(1:400,'Dataset','subject')
    colnames(dat_gr_temp)[seq(1,397,by=4)] = paste0('vote.',100*(i-1) + 1:100)
    colnames(dat_gr_temp)[seq(2,398,by=4)] = paste0('metavote.',100*(i-1) + 1:100)
    colnames(dat_gr_temp)[seq(3,399,by=4)] = paste0('prob.',100*(i-1) + 1:100)
    colnames(dat_gr_temp)[seq(4,400,by=4)] = paste0('metaprob.',100*(i-1) + 1:100)
    
    # wide to long
    dat_gr_temp = melt(dat_gr_temp,id.vars=c('Dataset','subject'))
    dat_gr_temp = dat_gr_temp %>% separate(variable,into=c('report','item'))
    dat_gr_temp$item = paste0('gr',dat_gr_temp$item)
    dat_gr_temp$task_type = 'Grades'
    
    # bind to whole data set
    dat_gr = rbind(dat_gr,dat_gr_temp)
    
    rm(dat_gr_temp)
  }
  
  # question list and outcomes
  dat_gr_questions = read.csv('./data/wilkening2022/r2_outcomes.csv',header = FALSE)
  colnames(dat_gr_questions) = c('item','Actual','Difficulty','Question')
  dat_gr_questions$item = paste0('gr',dat_gr_questions$item)
  
  # merge outcome data with response data
  dat_gr = merge(dat_gr,dat_gr_questions)
  colnames(dat_gr)[which(colnames(dat_gr) == 'Actual')] = 'binary_outcome'
  
  rm(dataset_links,dataset_names,dat_gr_questions)
  
  # reshape data
  dat_gr = dcast(
    dat_gr,
    item + Dataset + subject + binary_outcome + task_type + Difficulty ~ report,
    value.var = 'value'
  )
  
  # convert votes to 0/1
  dat_gr$vote = dat_gr$vote - 1
  
  # remove missing reports
  dat_gr = dat_gr[complete.cases(dat_gr), ]
  
  # exclude inconsistent vote-probability responses
  n_before = nrow(dat_gr)
  
  dat_gr = dat_gr[
    !(
      (dat_gr$vote == 1 & dat_gr$prob < 50) |
        (dat_gr$vote == 0 & dat_gr$prob > 50)
    ),
  ]
  
  cat(
    "Inconsistent responses excluded:",
    n_before - nrow(dat_gr),
    sprintf("(%.1f%%)\n", 100 * (n_before - nrow(dat_gr)) / n_before)
  )
  
  # convert percentages to probabilities
  dat_gr$prob = 0.01 * dat_gr$prob
  dat_gr$metaprob = 0.01 * dat_gr$metaprob
  
  return(dat_gr)
}

### linearity tests
testQuadratic = function(df){
  
  df$n = NA_integer_
  df$F_stat = NA_real_
  df$p_value = NA_real_
  df$reject_5pct = NA
  
  for(q in unique(df$item)){
    
    idx = which(df$item == q)
    d = df[idx, ]
    d = d[complete.cases(d[, c("prob", "metaprob")]), ]
    
    if(nrow(d) < 5 || length(unique(d$prob)) < 3){
      next
    }
    
    restricted = lm(metaprob ~ prob, data = d)
    unrestricted = lm(metaprob ~ prob + I(prob^2), data = d)
    
    test = anova(restricted, unrestricted)
    
    df$n[idx] = nrow(d)
    df$F_stat[idx] = test$F[2]
    df$p_value[idx] = test$`Pr(>F)`[2]
    df$reject_5pct[idx] = !is.na(df$p_value[idx]) &
      df$p_value[idx] < 0.05
  }
  
  return(df)
}
tabulateQuadraticTest = function(df2){
  
  dat = unique(df2[, c(
    "item", "task_type", "Difficulty",
    "binary_outcome", "reject_5pct"
  )])
  
  dat = dat[!is.na(dat$reject_5pct), ]
  
  dat$group = ifelse(
    dat$task_type == "Grades",
    paste0("Grades - Difficulty ", dat$Difficulty),
    dat$task_type
  )
  
  tab = aggregate(
    reject_5pct ~ group,
    data = dat,
    FUN = function(x) c(
      n_items = length(x),
      rejected = sum(x),
      not_rejected = sum(!x)
    )
  )
  
  tab = data.frame(
    group = tab$group,
    n_items = tab$reject_5pct[, "n_items"],
    rejected = tab$reject_5pct[, "rejected"],
    not_rejected = tab$reject_5pct[, "not_rejected"]
  )
  
  grades = dat[dat$task_type == "Grades", ]
  
  if(nrow(grades) > 0){
    
    tab = rbind(
      tab,
      data.frame(
        group = "Grades - All",
        n_items = nrow(grades),
        rejected = sum(grades$reject_5pct),
        not_rejected = sum(!grades$reject_5pct)
      )
    )
  }
  
  tab = tab[order(
    match(tab$group, c(
      paste0("Grades - Difficulty ", 1:5),
      "Grades - All",
      "States"
    ))
  ), ]
  
  names(tab) = c(
    "Task Type", "Items", "Rejected", "Not Rejected"
  )
  
  print(
    xtable::xtable(tab, digits = 0),
    include.rownames = FALSE,
    floating = FALSE
  )
  
  outcome_tab = data.frame()
  
  for(t in unique(dat$task_type)){
    
    d = dat[dat$task_type == t, ]
    
    for(r in c(FALSE, TRUE)){
      
      x = d[d$reject_5pct == r, ]
      n = nrow(x)
      
      n_false = sum(x$binary_outcome == 0)
      n_true = sum(x$binary_outcome == 1)
      
      outcome_tab = rbind(
        outcome_tab,
        data.frame(
          task_type = t,
          group = ifelse(r, "Rejected", "Not Rejected"),
          false = if(n > 0)
            sprintf("%d (%.1f\\%%)", n_false, 100 * n_false / n)
          else NA_character_,
          true = if(n > 0)
            sprintf("%d (%.1f\\%%)", n_true, 100 * n_true / n)
          else NA_character_,
          total = n
        )
      )
    }
  }
  
  names(outcome_tab) = c(
    "Task Type", "Linearity", "False", "True", "Total"
  )
  
  print(
    xtable::xtable(outcome_tab),
    include.rownames = FALSE,
    floating = FALSE,
    sanitize.text.function = identity
  )
  
  return(invisible(list(
    rejection_table = tab,
    outcome_table = outcome_tab
  )))
}

# accuracy analysis
identifyTrueState = function(df2){
  
  df2$truestate_pred = NA_integer_
  
  for(q in unique(df2$item)){
    
    idx = which(df$item == q)
    d = df[idx, ]
    d = d[complete.cases(d[, c("prob", "metaprob")]), ]
    
    if(nrow(d) < 5 || length(unique(d$prob)) < 2){
      next
    }
    
    fit = lm(metaprob ~ prob, data = d)
    
    alpha = unname(coef(fit)[1])
    beta = unname(coef(fit)[2])
    
    if(!is.finite(alpha) || !is.finite(beta)){
      next
    }
    
    j0 = alpha
    j1 = alpha + beta
    
    mean_b = mean(d$prob)
    
    if(abs(mean_b - j1) < abs(mean_b - j0)){
      predicted = 1L
    } else if(abs(mean_b - j1) > abs(mean_b - j0)){
      predicted = 0L
    } else {
      predicted = NA_integer_
    }
    
    df2$truestate_pred[idx] = predicted
  }
  
  return(df2)
}
calculateBenchmarks = function(df2){
  
  df2$majority_pred = NA_integer_
  df2$confidence_pred = NA_integer_
  
  for(q in unique(df2$item)){
    
    idx = which(df2$item == q)
    d = df2[idx, ]
    
    votes = d$vote[!is.na(d$vote)]
    probs = d$prob[!is.na(d$prob)]
    
    if(length(votes) > 0){
      
      mean_vote = mean(votes)
      
      df2$majority_pred[idx] = if(mean_vote > 0.5) 1L else 0L
    }
    
    if(length(probs) > 0){
      
      mean_prob = mean(probs)
      
      df2$confidence_pred[idx] = if(mean_prob > 0.5) 1L else 0L
    }
  }
  
  return(df2)
}
calculateAccuracy = function(df2, n_boot = 1000){
  
  dat = unique(df2[, c(
    "item", "task_type", "binary_outcome",
    "reject_5pct", "majority_pred",
    "confidence_pred", "truestate_pred"
  )])
  
  dat = dat[complete.cases(dat), ]
  
  results = data.frame()
  
  methods = c(
    "Majority voting",
    "Confidence-weighting",
    "Prior-invariant (Rejected)",
    "Prior-invariant (Not rejected)"
  )
  
  predictions = c(
    "majority_pred",
    "confidence_pred",
    "truestate_pred",
    "truestate_pred"
  )
  
  for(t in unique(dat$task_type)){
    
    d = dat[dat$task_type == t, ]
    
    subsets = list(
      d,
      d,
      d[d$reject_5pct == TRUE, ],
      d[d$reject_5pct == FALSE, ]
    )
    
    for(j in seq_along(methods)){
      
      x = subsets[[j]]
      n = nrow(x)
      
      if(n > 0){
        
        correct = as.numeric(
          x[[predictions[j]]] == x$binary_outcome
        )
        
        n_correct = sum(correct)
        accuracy = 100 * mean(correct)
        
        boot = replicate(
          n_boot,
          100 * mean(sample(correct, n, replace = TRUE))
        )
        
        se = sd(boot)
        
      } else {
        
        n_correct = NA_integer_
        accuracy = NA_real_
        se = NA_real_
      }
      
      results = rbind(
        results,
        data.frame(
          task_type = t,
          method = methods[j],
          n_items = n,
          n_correct = n_correct,
          accuracy = accuracy,
          se = se
        )
      )
    }
  }
  
  results$method = factor(results$method, levels = methods)
  
  p = ggplot(
    results,
    aes(x = method, y = accuracy, fill = method)
  ) +
    geom_col(
      width = 0.6,
      color = "black"
    ) +
    geom_errorbar(
      aes(
        ymin = pmax(0, accuracy - se),
        ymax = pmin(100, accuracy + se)
      ),
      width = 0.1,
      linewidth = 0.6
    ) +
    scale_fill_grey(
      start = 0.8,
      end = 0.3
    ) +
    scale_y_continuous(
      limits = c(0, 100)
    ) +
    labs(
      x = NULL,
      y = "Accuracy (%)"
    ) +
    theme_classic(base_size = 12) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = 20, hjust = 1)
    )
  
  if(length(unique(dat$task_type)) > 1){
    p = p + facet_wrap(~ task_type)
  }
  
  print(p)
  
  return(list(
    results = results,
    plot = p
  ))
}
tabulateAccuracy = function(accuracy){
  
  tab = accuracy$results[, c(
    "method", "n_items", "n_correct", "accuracy", "se"
  )]
  
  names(tab) = c(
    "Method", "Items", "Correct", "Accuracy (\\%)", "SE"
  )
  
  print(
    xtable::xtable(
      tab,
      digits = c(0, 0, 0, 0, 1, 2)
    ),
    include.rownames = FALSE,
    floating = FALSE,
    sanitize.colnames.function = identity
  )
  
  return(invisible(tab))
}
regressAccuracy = function(df2){
  
  dat = unique(df2[, c(
    "item", "Difficulty", "binary_outcome",
    "truestate_pred", "reject_5pct"
  )])
  
  dat = dat[complete.cases(dat), ]
  
  dat$correct = as.integer(
    dat$truestate_pred == dat$binary_outcome
  )
  
  reg = lm(
    correct ~ reject_5pct + factor(Difficulty),
    data = dat
  )
  
  print(summary(reg))
  
  return(reg)
}
tabulateRegression = function(reg){
  
  tab = as.data.frame(summary(reg)$coefficients)
  
  tab$Variable = c(
    "Intercept",
    "Linearity rejected",
    "Difficulty 2",
    "Difficulty 3",
    "Difficulty 4",
    "Difficulty 5"
  )
  
  tab = tab[, c("Variable", "Estimate", "Std. Error", "Pr(>|t|)")]
  
  names(tab) = c(
    "Variable", "Estimate", "Std. Error", "p-value"
  )
  
  print(
    xtable::xtable(
      tab,
      digits = c(0, 0, 3, 3, 3)
    ),
    include.rownames = FALSE,
    floating = FALSE
  )
  
  return(invisible(tab))
}


### MAIN

# Wilkening et al. (2022) data 
df = getGradesData()

# quadratic test
df2 = testQuadratic(df)
tabulateQuadraticTest(df2)

# accuracy analysis
df2 = identifyTrueState(df2)
df2 = calculateBenchmarks(df2)
accuracy = calculateAccuracy(df2)
tabulateAccuracy(accuracy)
reg = regressAccuracy(df2)
tabulateRegression(reg)



