library(metafor)
library(writexl)
library(tidyverse)

##############################
#### ALL SUICIDE - UNADJ  ####
##############################
#### Import Table ####
unadj_allsui <- read_csv("Meta Files/UP_Un_PH Over_Cats x All Sui.csv")
View(unadj_allsui)
#### Convert chr to num ####
unadj_allsui$n_exp <- as.numeric(as.character(unadj_allsui$n_exp))
unadj_allsui$n_unexp <- as.numeric(as.character(unadj_allsui$n_unexp))
unadj_allsui$r <- as.numeric(as.character(unadj_allsui$r))
#### ratios ####
dat_ratio <- unadj_allsui %>%
  filter(type %in% c("OR","HR","RR","IRR","SMR","SIR","MMR","ARR","PR")) %>%
  mutate(
    yi = log(effect),
    vi = ((log(upper) - log(lower)) / (2 * 1.96))^2
  )
#### 2x2 raw data ####
dat_2x2 <- unadj_allsui %>%
  filter(type == "2x2") %>%
  escalc(
    measure = "OR",
    ai = cases_exp,
    bi = n_exp - cases_exp,
    ci = cases_unexp,
    di = n_unexp - cases_unexp,
    data = .
  )
#### incidence ####
dat_inc <- unadj_allsui %>%
  filter(type == "incidence") %>%
  escalc(
    measure = "IRR",
    x1i = cases_exp, t1i = py_exp,
    x2i = cases_unexp, t2i = py_unexp,
    data = .
  )
#### mean(SD) ####
dat_md <- unadj_allsui %>%
  filter(type == "mean(SD)") %>%
  escalc(
    measure = "SMD",
    m1i = mean_exp, sd1i = sd_exp, n1i = n_exp,
    m2i = mean_unexp, sd2i = sd_unexp, n2i = n_unexp,
    data = .
  ) %>%
  mutate(
    yi = yi * pi / sqrt(3),
    vi = vi * (pi^2 / 3)
  )
#### r ####  
#MASSI: I transform r into d, then d into log(OR)
dat_r <- unadj_allsui %>%
  filter(type == "r") %>%
  mutate(
    yi = (2 * pi / sqrt(3)) * r / sqrt(1 - r^2),
    vi = (4 * pi^2 / 3) /
      ((n_total - 3) * (1 - r^2))
  )
#### prevalence (95% CI) ####
dat_prev <- unadj_allsui %>%
  filter(type == "prev") %>%
  mutate(
    p = prevalence / 100,
    l = lower / 100,
    u = upper / 100,
    logit_p = qlogis(p),
    logit_l = qlogis(l),
    logit_u = qlogis(u),
    sei = (logit_u - logit_l) / (2 * 1.96)
  ) %>%
  select(row, study, year, exposure, category, outcome, type,
         group, logit_p, sei, quality, continent, FU, female) %>%
  summarise(
    row = first(row),
    study = first(study),
    year = first(year),
    exposure = first(exposure),
    category = first(category),
    outcome = first(outcome),
    type = first(type),
    yi = logit_p[group == "case"] - logit_p[group == "control"],
    vi = sei[group == "case"]^2 + sei[group == "control"]^2,
    quality = first(quality),
    continent = first(continent),
    FU = first(FU),
    female = first(female),
    .groups = "drop"
  )
View(dat_prev)
#### combine all effect sizes ####
unadj_allsui <- bind_rows(
  dat_ratio,
  dat_2x2,
  dat_inc,
  dat_md,
  dat_r,
  dat_prev
)
View(unadj_allsui)

###############################
#### SUICIDE CATS - UNADJ  ####
###############################
#### Import Table ####
unadj_suicats <- read_csv("Meta Files/UP_Un_PH Over x Sui Cats.csv")
View(unadj_suicats)
#### Convert chr to num ####
unadj_suicats$n_exp <- as.numeric(as.character(unadj_suicats$n_exp))
unadj_suicats$n_unexp <- as.numeric(as.character(unadj_suicats$n_unexp))
unadj_suicats$r <- as.numeric(as.character(unadj_suicats$r))
#### ratios ####
dat_ratio <- unadj_suicats %>%
  filter(type %in% c("OR","HR","RR","IRR","SMR","SIR","MMR","ARR","PR")) %>%
  mutate(
    yi = log(effect),
    vi = ((log(upper) - log(lower)) / (2 * 1.96))^2
  )
#### 2x2 raw data ####
dat_2x2 <- unadj_suicats %>%
  filter(type == "2x2") %>%
  escalc(
    measure = "OR",
    ai = cases_exp,
    bi = n_exp - cases_exp,
    ci = cases_unexp,
    di = n_unexp - cases_unexp,
    data = .
  )
#### incidence ####
dat_inc <- unadj_suicats %>%
  filter(type == "incidence") %>%
  escalc(
    measure = "IRR",
    x1i = cases_exp, t1i = py_exp,
    x2i = cases_unexp, t2i = py_unexp,
    data = .
  )
#### mean(SD) ####
dat_md <- unadj_suicats %>%
  filter(type == "mean(SD)") %>%
  escalc(
    measure = "SMD",
    m1i = mean_exp, sd1i = sd_exp, n1i = n_exp,
    m2i = mean_unexp, sd2i = sd_unexp, n2i = n_unexp,
    data = .
  ) %>%
  mutate(
    yi = yi * pi / sqrt(3),
    vi = vi * (pi^2 / 3)
  )
#### r ####  
#MASSI: I transform r into d, then d into log(OR)
dat_r <- unadj_suicats %>%
  filter(type == "r") %>%
  mutate(
    yi = (2 * pi / sqrt(3)) * r / sqrt(1 - r^2),
    vi = (4 * pi^2 / 3) /
      ((n_total - 3) * (1 - r^2))
  )
#### prevalence (95% CI) ####
dat_prev <- unadj_suicats %>%
  filter(type == "prev") %>%
  mutate(
    p = prevalence / 100,
    l = lower / 100,
    u = upper / 100,
    logit_p = qlogis(p),
    logit_l = qlogis(l),
    logit_u = qlogis(u),
    sei = (logit_u - logit_l) / (2 * 1.96)
  ) %>%
  select(row, study, year, exposure, category, outcome, type,
         group, logit_p, sei, quality, continent, FU, female) %>%
  summarise(
    row = first(row),
    study = first(study),
    year = first(year),
    exposure = first(exposure),
    category = first(category),
    outcome = first(outcome),
    type = first(type),
    yi = logit_p[group == "case"] - logit_p[group == "control"],
    vi = sei[group == "case"]^2 + sei[group == "control"]^2,
    quality = first(quality),
    continent = first(continent),
    FU = first(FU),
    female = first(female),
    .groups = "drop"
  )
View(dat_prev)
#### combine all effect sizes ####
unadj_suicats <- bind_rows(
  dat_ratio,
  dat_2x2,
  dat_inc,
  dat_md,
  dat_r,
  dat_prev
)
View(unadj_suicats)

########################
#### UNADJ ANALYSES ####
########################
#### ALL CONDS X ALL SUI ####
dat_unadj_allsui <- unadj_allsui %>% 
  filter(
    !is.na(yi),
    !is.na(vi),
    is.finite(yi),
    is.finite(vi),
    vi > 0
  )
res_all_un <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_unadj_allsui,            
  method = "REML"               
)
summary(res_all_un)
# transform to odds ratios #
exp(cbind(
  OR = res_all_un$b,
  ci.lb = res_all_un$ci.lb,
  ci.ub = res_all_un$ci.ub
))
#### overall I2 calc ####
# total I2
W <- diag(1/res_all_un$vi)
X <- model.matrix(res_all_un)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_all_un$sigma2) / (sum(res_all_un$sigma2) + (res_all_un$k-res_all_un$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_all_un$sigma2 / (sum(res_all_un$sigma2) + (res_all_un$k-res_all_un$p)/sum(diag(P)))
#### Year moderation ####
res_all_un_yr <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_allsui,            
  method = "REML",
  mods = ~ year
) # does not explain heterogeneity
summary(res_all_un_yr)
# year I2
W <- diag(1/res_all_un_yr$vi)
X <- model.matrix(res_all_un_yr)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_all_un_yr$sigma2) / (sum(res_all_un_yr$sigma2) + (res_all_un_yr$k-res_all_un_yr$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_all_un_yr$sigma2 / (sum(res_all_un_yr$sigma2) + (res_all_un_yr$k-res_all_un_yr$p)/sum(diag(P)))
# R2
100 * (sum(res_all_un$sigma2) - sum(res_all_un_yr$sigma2)) / sum(res_all_un$sigma2)
#### Continent moderation ####
res_all_un_con <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_allsui,            
  method = "REML",
  mods = ~ continent
) # Asia is ref category
summary(res_all_un_con) # explains ~9% of heterogeneity
# continent I2
W <- diag(1/res_all_un_con$vi)
X <- model.matrix(res_all_un_con)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_all_un_con$sigma2) / (sum(res_all_un_con$sigma2) + (res_all_un_con$k-res_all_un_con$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_all_un_con$sigma2 / (sum(res_all_un_con$sigma2) + (res_all_un_con$k-res_all_un_con$p)/sum(diag(P)))
# R2
100 * (sum(res_all_un$sigma2) - sum(res_all_un_con$sigma2)) / sum(res_all_un$sigma2)
#### FU length moderation ####
res_all_un_FU <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_allsui,            
  method = "REML",
  mods = ~ FU
) # does not explain heterogeneity
summary(res_all_un_FU) 
# FU I2
W <- diag(1/res_all_un_FU$vi)
X <- model.matrix(res_all_un_FU)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_all_un_FU$sigma2) / (sum(res_all_un_FU$sigma2) + (res_all_un_FU$k-res_all_un_FU$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_all_un_FU$sigma2 / (sum(res_all_un_FU$sigma2) + (res_all_un_FU$k-res_all_un_FU$p)/sum(diag(P)))
# R2
100 * (sum(res_all_un$sigma2) - sum(res_all_un_FU$sigma2)) / sum(res_all_un$sigma2)
#### Female % moderation ####
res_all_un_fem <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_allsui,            
  method = "REML",
  mods = ~ female
) # does not explain heterogeneity
summary(res_all_un_fem) 
# female I2
W <- diag(1/res_all_un_fem$vi)
X <- model.matrix(res_all_un_fem)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_all_un_fem$sigma2) / (sum(res_all_un_fem$sigma2) + (res_all_un_fem$k-res_all_un_fem$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_all_un_fem$sigma2 / (sum(res_all_un_fem$sigma2) + (res_all_un_fem$k-res_all_un_fem$p)/sum(diag(P)))
# R2
100 * (sum(res_all_un$sigma2) - sum(res_all_un_fem$sigma2)) / sum(res_all_un$sigma2)
#### Quality moderation ####
res_all_un_qual <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_allsui,            
  method = "REML",
  mods = ~ quality
) # explains ~6% of heterogeneity
summary(res_all_un_qual)
# quality I2
W <- diag(1/res_all_un_qual$vi)
X <- model.matrix(res_all_un_qual)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_all_un_qual$sigma2) / (sum(res_all_un_qual$sigma2) + (res_all_un_qual$k-res_all_un_qual$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_all_un_qual$sigma2 / (sum(res_all_un_qual$sigma2) + (res_all_un_qual$k-res_all_un_qual$p)/sum(diag(P)))
# R2
100 * (sum(res_all_un$sigma2) - sum(res_all_un_qual$sigma2)) / sum(res_all_un$sigma2)
#### Exposure category moderation ####
res_all_un_exp <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_allsui,            
  method = "REML",
  mods = ~ exposure
) # explains 22 % of heterogeneity
summary(res_all_un_exp)
# quality I2
W <- diag(1/res_all_un_exp$vi)
X <- model.matrix(res_all_un_exp)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_all_un_exp$sigma2) / (sum(res_all_un_exp$sigma2) + (res_all_un_exp$k-res_all_un_exp$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_all_un_exp$sigma2 / (sum(res_all_un_exp$sigma2) + (res_all_un_exp$k-res_all_un_exp$p)/sum(diag(P)))
# R2
100 * (sum(res_all_un$sigma2) - sum(res_all_un_exp$sigma2)) / sum(res_all_un$sigma2)
#### Leave one out ####
loo <- dat_unadj_allsui
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_all_PH <- final_table
#### ASTHMA ####
dat_asthma<- subset(dat_unadj_allsui, category == "Asthma")
res_asthma <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_asthma,
  method = "REML"
)
summary(res_asthma)
exp(cbind(
  OR = res_asthma$b,
  ci.lb = res_asthma$ci.lb,
  ci.ub = res_asthma$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_asthma$vi)
X <- model.matrix(res_asthma)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_asthma$sigma2) / (sum(res_asthma$sigma2) + (res_asthma$k-res_asthma$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_asthma$sigma2 / (sum(res_asthma$sigma2) + (res_asthma$k-res_asthma$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_asthma
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_asthma <- final_table
#### BRAIN ####
dat_brain <- subset(dat_unadj_allsui, category == "Brain")
res_brain <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_brain,
  method = "REML"
)
summary(res_brain)
exp(cbind(
  OR = res_brain$b,
  ci.lb = res_brain$ci.lb,
  ci.ub = res_brain$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_brain$vi)
X <- model.matrix(res_brain)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_brain$sigma2) / (sum(res_brain$sigma2) + (res_brain$k-res_brain$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_brain$sigma2 / (sum(res_brain$sigma2) + (res_brain$k-res_brain$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_brain
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_brain <- final_table
#### CANCER ####
dat_cancer <- subset(dat_unadj_allsui, category == "Cancer")
res_cancer <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_cancer,
  method = "REML"
)
summary(res_cancer)
exp(cbind(
  OR = res_cancer$b,
  ci.lb = res_cancer$ci.lb,
  ci.ub = res_cancer$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_cancer$vi)
X <- model.matrix(res_cancer)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_cancer$sigma2) / (sum(res_cancer$sigma2) + (res_cancer$k-res_cancer$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_cancer$sigma2 / (sum(res_cancer$sigma2) + (res_cancer$k-res_cancer$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_cancer
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_cancer <- final_table
#### CONGENITAL ####
dat_con <- subset(dat_unadj_allsui, category == "Congenital")
res_con <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_con,
  method = "REML"
)
summary(res_con)
exp(cbind(
  OR = res_con$b,
  ci.lb = res_con$ci.lb,
  ci.ub = res_con$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_con$vi)
X <- model.matrix(res_con)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_con$sigma2) / (sum(res_con$sigma2) + (res_con$k-res_con$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_con$sigma2 / (sum(res_con$sigma2) + (res_con$k-res_con$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_con
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_cong <- final_table
#### DIABETES ####
dat_dia <- subset(dat_unadj_allsui, category == "Diabetes")
res_dia <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_dia,
  method = "REML"
)
summary(res_dia)
exp(cbind(
  OR = res_dia$b,
  ci.lb = res_dia$ci.lb,
  ci.ub = res_dia$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_dia$vi)
X <- model.matrix(res_dia)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_dia$sigma2) / (sum(res_dia$sigma2) + (res_dia$k-res_dia$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_dia$sigma2 / (sum(res_dia$sigma2) + (res_dia$k-res_dia$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_dia
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_diabetes <- final_table
#### HIV ####
dat_hiv <- subset(dat_unadj_allsui, category == "HIV")
res_hiv <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_hiv,
  method = "REML"
)
summary(res_hiv)
exp(cbind(
  OR = res_hiv$b,
  ci.lb = res_hiv$ci.lb,
  ci.ub = res_hiv$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_hiv$vi)
X <- model.matrix(res_hiv)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_hiv$sigma2) / (sum(res_hiv$sigma2) + (res_hiv$k-res_hiv$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_hiv$sigma2 / (sum(res_hiv$sigma2) + (res_hiv$k-res_hiv$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_hiv
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_HIV <- final_table
#### HORMONAL ####
dat_hor <- subset(dat_unadj_allsui, category == "Hormonal")
res_hor <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_hor,
  method = "REML"
)
summary(res_hor)
exp(cbind(
  OR = res_hor$b,
  ci.lb = res_hor$ci.lb,
  ci.ub = res_hor$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_hor$vi)
X <- model.matrix(res_hor)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_hor$sigma2) / (sum(res_hor$sigma2) + (res_hor$k-res_hor$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_hor$sigma2 / (sum(res_hor$sigma2) + (res_hor$k-res_hor$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_hor
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_hor <- final_table
#### INFLAMMATORY ####
dat_inf <- subset(dat_unadj_allsui, category == "Inflammatory")
res_inf <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_inf,
  method = "REML"
)
summary(res_inf)
exp(cbind(
  OR = res_inf$b,
  ci.lb = res_inf$ci.lb,
  ci.ub = res_inf$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_inf$vi)
X <- model.matrix(res_inf)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_inf$sigma2) / (sum(res_inf$sigma2) + (res_inf$k-res_inf$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_inf$sigma2 / (sum(res_inf$sigma2) + (res_inf$k-res_inf$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_inf
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_inf <- final_table
#### INJURY ####
dat_inj <- subset(dat_unadj_allsui, category == "Injury")
res_inj <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_inj,
  method = "REML"
)
summary(res_inj)
exp(cbind(
  OR = res_inj$b,
  ci.lb = res_inj$ci.lb,
  ci.ub = res_inj$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_inj$vi)
X <- model.matrix(res_inj)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_inj$sigma2) / (sum(res_inj$sigma2) + (res_inj$k-res_inj$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_inj$sigma2 / (sum(res_inj$sigma2) + (res_inj$k-res_inj$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_inj
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_inj <- final_table
#### NEUROLOGICAL ####
dat_neur <- subset(dat_unadj_allsui, category == "Neurological")
res_neur <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_neur,
  method = "REML"
)
summary(res_neur)
exp(cbind(
  OR = res_neur$b,
  ci.lb = res_neur$ci.lb,
  ci.ub = res_neur$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_neur$vi)
X <- model.matrix(res_neur)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_neur$sigma2) / (sum(res_neur$sigma2) + (res_neur$k-res_neur$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_neur$sigma2 / (sum(res_neur$sigma2) + (res_neur$k-res_neur$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_neur
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_neur <- final_table
#### PAIN ####
dat_pain <- subset(dat_unadj_allsui, category == "Pain")
res_pain <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_pain,
  method = "REML"
)
summary(res_pain)
exp(cbind(
  OR = res_pain$b,
  ci.lb = res_pain$ci.lb,
  ci.ub = res_pain$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_pain$vi)
X <- model.matrix(res_pain)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_pain$sigma2) / (sum(res_pain$sigma2) + (res_pain$k-res_pain$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_pain$sigma2 / (sum(res_pain$sigma2) + (res_pain$k-res_pain$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_pain
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_pain <- final_table
#### SKIN ####
dat_skin <- subset(dat_unadj_allsui, category == "Skin")
res_skin <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_skin,
  method = "REML"
)
summary(res_skin)
exp(cbind(
  OR = res_skin$b,
  ci.lb = res_skin$ci.lb,
  ci.ub = res_skin$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_skin$vi)
X <- model.matrix(res_skin)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_skin$sigma2) / (sum(res_skin$sigma2) + (res_skin$k-res_skin$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_skin$sigma2 / (sum(res_skin$sigma2) + (res_skin$k-res_skin$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_skin
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_skin <- final_table
#### SLEEP ####
dat_sleep <- subset(dat_unadj_allsui, category == "Sleep")
res_sleep <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_sleep,
  method = "REML"
)
summary(res_sleep)
exp(cbind(
  OR = res_sleep$b,
  ci.lb = res_sleep$ci.lb,
  ci.ub = res_sleep$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_sleep$vi)
X <- model.matrix(res_sleep)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_sleep$sigma2) / (sum(res_sleep$sigma2) + (res_sleep$k-res_sleep$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_sleep$sigma2 / (sum(res_sleep$sigma2) + (res_sleep$k-res_sleep$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_sleep
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_sleep <- final_table
#### WEIGHT ####
dat_wei <- subset(dat_unadj_allsui, category == "Weight")
res_wei <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_wei,
  method = "REML"
)
summary(res_wei)
exp(cbind(
  OR = res_wei$b,
  ci.lb = res_wei$ci.lb,
  ci.ub = res_wei$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_wei$vi)
X <- model.matrix(res_wei)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_wei$sigma2) / (sum(res_wei$sigma2) + (res_wei$k-res_wei$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_wei$sigma2 / (sum(res_wei$sigma2) + (res_wei$k-res_wei$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_wei
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_wei <- final_table
#### OTHER ####
dat_oth <- subset(dat_unadj_allsui, category == "Other")
res_oth <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_oth,
  method = "REML"
)
summary(res_oth)
exp(cbind(
  OR = res_oth$b,
  ci.lb = res_oth$ci.lb,
  ci.ub = res_oth$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_oth$vi)
X <- model.matrix(res_oth)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_oth$sigma2) / (sum(res_oth$sigma2) + (res_oth$k-res_oth$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_oth$sigma2 / (sum(res_oth$sigma2) + (res_oth$k-res_oth$p)/sum(diag (P)))
### Leave one out - can't do (2 studies) ###
#### CONDITIONS ####
dat_cond <- subset(dat_unadj_allsui, category == "Conditions")
res_cond <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_cond,
  method = "REML"
)
summary(res_cond)
exp(cbind(
  OR = res_cond$b,
  ci.lb = res_cond$ci.lb,
  ci.ub = res_cond$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_cond$vi)
X <- model.matrix(res_cond)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_cond$sigma2) / (sum(res_cond$sigma2) + (res_cond$k-res_cond$p)/sum(diag (P)))
# Between (left) and within (right)
100 * res_cond$sigma2 / (sum(res_cond$sigma2) + (res_cond$k-res_cond$p)/sum(diag (P)))
### Leave one out ###
loo <- dat_cond
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_cond <- final_table
#### PH x ALL SUI EGGER PLOTS ####
plot_egger <- function(dat, title_name) {
  
  dat$sei <- sqrt(dat$vi)
  
  egger_multi <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    mods = ~ sei,
    data = dat
  )
  
  # Funnel plot
  funnel(egger_multi,
         yaxis = "sei",
         xlab = "Effect Size",
         ylab = "SE",
         main = title_name,
         shade = c("white", "gray85", "gray75"),
         refline = coef(egger_multi)[1])
  
  # Egger line (correct orientation)
  b0 <- coef(egger_multi)[1]
  b1 <- coef(egger_multi)[2]
  
  x_vals <- seq(min(dat$yi), max(dat$yi), length.out = 100)
  y_vals <- (x_vals - b0) / b1
  
  lines(x_vals, y_vals, col = "red", lwd = 2)
  
  # Egger stats text
  egger_sum <- summary(egger_multi)
  est <- egger_sum$beta[2]
  se  <- egger_sum$se[2]
  p   <- egger_sum$pval[2]
  
  p_text <- ifelse(p < .001, "< .001", paste0("= ", round(p, 3)))
  
  label <- paste0(
    "Egger: b = ", round(est, 2),
    ", p ", p_text
  )
  
  mtext(label, side = 3, line = 0.5, adj = 1, cex = 0.6)
}

png("Egger_plots.png", width = 1000, height = 1300)

par(mfrow = c(6, 3))

plot_egger(dat_asthma, "Asthma")
plot_egger(dat_brain, "Brain injuries")
plot_egger(dat_cancer, "Cancer")
plot_egger(dat_con, "Congenital disorders")
plot_egger(dat_dia, "Diabetes")
plot_egger(dat_hiv, "HIV")
plot_egger(dat_hor, "Hormonal disorders")
plot_egger(dat_inf, "Inflammatory conditions")
plot_egger(dat_inj, "Injuries")
plot_egger(dat_neur, "Neurological conditions")
plot_egger(dat_pain, "Pain-related conditions")
plot_egger(dat_skin, "Skin conditions")
plot_egger(dat_sleep, "Sleep conditions")
plot_egger(dat_wei, "Weight-related conditions")
plot_egger(dat_oth, "Other conditions")
plot_egger(dat_cond, "Conditions (in general)")

dev.off()

png("Egger_plots_all.png", width = 1000, height = 1000)

plot_egger(dat_unadj_allsui, "Physical health conditions")

dev.off()
#### PH x ALL SUI COMBINED LOO SHEET ####
colnames(final_all_PH) <- c("Study", "OR (95% CI)")
colnames(final_asthma) <- c("Study", "OR (95% CI)")
colnames(final_brain) <- c("Study", "OR (95% CI)")
colnames(final_cancer) <- c("Study", "OR (95% CI)")
colnames(final_cong) <- c("Study", "OR (95% CI)")
colnames(final_diabetes) <- c("Study", "OR (95% CI)")
colnames(final_hor) <- c("Study", "OR (95% CI)")
colnames(final_HIV) <- c("Study", "OR (95% CI)")
colnames(final_inj) <- c("Study", "OR (95% CI)")
colnames(final_inf) <- c("Study", "OR (95% CI)")
colnames(final_neur) <- c("Study", "OR (95% CI)")
colnames(final_pain) <- c("Study", "OR (95% CI)")
colnames(final_skin) <- c("Study", "OR (95% CI)")
colnames(final_sleep) <- c("Study", "OR (95% CI)")
colnames(final_wei) <- c("Study", "OR (95% CI)")
colnames(final_cond) <- c("Study", "OR (95% CI)")

write_xlsx(
  list(
    All = final_all_PH,
    Asthma = final_asthma,
    Brain = final_brain,
    Cancer = final_cancer,
    Congential = final_cong,
    Diabetes = final_diabetes,
    HIV = final_HIV,
    Injury = final_inj,
    Inflammatory = final_inf,
    Neurological = final_neur,
    Pain = final_pain,
    Skin = final_skin,
    Sleep = final_sleep,
    Weight = final_wei,
    Conditions = final_cond
  ),
  "LOO_all_results.xlsx")
#### ALL CONDS X SUI CATS ####
dat_unadj_suicats <- unadj_suicats %>% 
  filter(
    !is.na(yi),
    !is.na(vi),
    is.finite(yi),
    is.finite(vi),
    vi > 0
  )
res_cat_un <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_unadj_suicats,            
  method = "REML"               
)
summary(res_cat_un)
# transform to odds ratios #
exp(cbind(
  OR = res_cat_un$b,
  ci.lb = res_cat_un$ci.lb,
  ci.ub = res_cat_un$ci.ub
))
#### overall I2 calc ####
# total I2
W <- diag(1/res_cat_un$vi)
X <- model.matrix(res_cat_un)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_cat_un$sigma2) / (sum(res_cat_un$sigma2) + (res_cat_un$k-res_cat_un$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_cat_un$sigma2 / (sum(res_cat_un$sigma2) + (res_cat_un$k-res_cat_un$p)/sum(diag(P)))
#### Year moderation ####
res_cat_un_yr <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_suicats,            
  method = "REML",
  mods = ~ year
) # does not explain heterogeneity
summary(res_cat_un_yr)
# year I2
W <- diag(1/res_cat_un_yr$vi)
X <- model.matrix(res_cat_un_yr)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_cat_un_yr$sigma2) / (sum(res_cat_un_yr$sigma2) + (res_cat_un_yr$k-res_cat_un_yr$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_cat_un_yr$sigma2 / (sum(res_cat_un_yr$sigma2) + (res_cat_un_yr$k-res_cat_un_yr$p)/sum(diag(P)))
# R2
100 * (sum(res_cat_un$sigma2) - sum(res_cat_un_yr$sigma2)) / sum(res_cat_un$sigma2)
#### Continent moderation ####
res_cat_un_con <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_suicats,            
  method = "REML",
  mods = ~ continent
) # Asia is ref category
summary(res_cat_un_con) # explains ~10% of heterogeneity
# continent I2
W <- diag(1/res_cat_un_con$vi)
X <- model.matrix(res_cat_un_con)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_cat_un_con$sigma2) / (sum(res_cat_un_con$sigma2) + (res_cat_un_con$k-res_cat_un_con$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_cat_un_con$sigma2 / (sum(res_cat_un_con$sigma2) + (res_cat_un_con$k-res_cat_un_con$p)/sum(diag(P)))
# R2
100 * (sum(res_cat_un$sigma2) - sum(res_cat_un_con$sigma2)) / sum(res_cat_un$sigma2)
#### FU length moderation ####
res_cat_un_FU <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_suicats,            
  method = "REML",
  mods = ~ FU
) # does not explain heterogeneity
summary(res_cat_un_FU) 
# FU I2
W <- diag(1/res_cat_un_FU$vi)
X <- model.matrix(res_cat_un_FU)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_cat_un_FU$sigma2) / (sum(res_cat_un_FU$sigma2) + (res_cat_un_FU$k-res_cat_un_FU$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_cat_un_FU$sigma2 / (sum(res_cat_un_FU$sigma2) + (res_cat_un_FU$k-res_cat_un_FU$p)/sum(diag(P)))
# R2
100 * (sum(res_cat_un$sigma2) - sum(res_cat_un_FU$sigma2)) / sum(res_cat_un$sigma2)
#### Female % moderation ####
res_cat_un_fem <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_suicats,            
  method = "REML",
  mods = ~ female
) # does not explain heterogeneity
summary(res_cat_un_fem) 
# female I2
W <- diag(1/res_cat_un_fem$vi)
X <- model.matrix(res_cat_un_fem)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_cat_un_fem$sigma2) / (sum(res_cat_un_fem$sigma2) + (res_cat_un_fem$k-res_cat_un_fem$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_cat_un_fem$sigma2 / (sum(res_cat_un_fem$sigma2) + (res_cat_un_fem$k-res_cat_un_fem$p)/sum(diag(P)))
# R2
100 * (sum(res_cat_un$sigma2) - sum(res_cat_un_fem$sigma2)) / sum(res_cat_un$sigma2)
#### Quality moderation ####
res_cat_un_qual <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_suicats,            
  method = "REML",
  mods = ~ quality
) # explains ~6% of heterogeneity
summary(res_cat_un_qual)
# quality I2
W <- diag(1/res_cat_un_qual$vi)
X <- model.matrix(res_cat_un_qual)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_cat_un_qual$sigma2) / (sum(res_cat_un_qual$sigma2) + (res_cat_un_qual$k-res_cat_un_qual$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_cat_un_qual$sigma2 / (sum(res_cat_un_qual$sigma2) + (res_cat_un_qual$k-res_cat_un_qual$p)/sum(diag(P)))
# R2
100 * (sum(res_cat_un$sigma2) - sum(res_cat_un_qual$sigma2)) / sum(res_cat_un$sigma2)
#### Exposure moderation ####
res_cat_un_exp <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row, 
  data = dat_unadj_suicats,            
  method = "REML",
  mods = ~ exposure
) 
summary(res_cat_un_exp)
# quality I2
W <- diag(1/res_cat_un_exp$vi)
X <- model.matrix(res_cat_un_exp)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Residual I2 (total)
100 * sum(res_cat_un_exp$sigma2) / (sum(res_cat_un_exp$sigma2) + (res_cat_un_exp$k-res_cat_un_exp$p)/sum(diag(P)))
# Residual I2 (between (left) + within (right))
100 * res_cat_un_exp$sigma2 / (sum(res_cat_un_exp$sigma2) + (res_cat_un_exp$k-res_cat_un_exp$p)/sum(diag(P)))
# R2
100 * (sum(res_cat_un$sigma2) - sum(res_cat_un_exp$sigma2)) / sum(res_cat_un$sigma2)
#### Leave one out ####
loo <- dat_unadj_suicats
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_sui_cats <- final_table
#### IDEATION ####
dat_idea<- subset(dat_unadj_suicats, outcome == "Ideation")
res_idea <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_idea,
  method = "REML"
)
summary(res_idea)
exp(cbind(
  OR = res_idea$b,
  ci.lb = res_idea$ci.lb,
  ci.ub = res_idea$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_idea$vi)
X <- model.matrix(res_idea)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_idea$sigma2) / (sum(res_idea$sigma2) + (res_idea$k-res_idea$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_idea$sigma2 / (sum(res_idea$sigma2) + (res_idea$k-res_idea$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_idea
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_idea <- final_table

#### SELF-HARM ####
dat_self_harm<- subset(dat_unadj_suicats, outcome == "Self-harm")
res_self_harm <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_self_harm,
  method = "REML"
)
summary(res_self_harm)
exp(cbind(
  OR = res_self_harm$b,
  ci.lb = res_self_harm$ci.lb,
  ci.ub = res_self_harm$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_self_harm$vi)
X <- model.matrix(res_self_harm)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_self_harm$sigma2) / (sum(res_self_harm$sigma2) + (res_self_harm$k-res_self_harm$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_self_harm$sigma2 / (sum(res_self_harm$sigma2) + (res_self_harm$k-res_self_harm$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_self_harm
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_self_harm <- final_table
#### ATTEMPT ####
dat_att<- subset(dat_unadj_suicats, outcome == "Attempt")
res_att <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_att,
  method = "REML"
)
summary(res_att)
exp(cbind(
  OR = res_att$b,
  ci.lb = res_att$ci.lb,
  ci.ub = res_att$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_att$vi)
X <- model.matrix(res_att)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_att$sigma2) / (sum(res_att$sigma2) + (res_att$k-res_att$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_att$sigma2 / (sum(res_att$sigma2) + (res_att$k-res_att$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_att
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formatted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formatted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_att <- final_table
#### MORTALITY ####
dat_mort<- subset(dat_unadj_suicats, outcome == "Mortality")
res_mort <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_mort,
  method = "REML"
)
summary(res_mort)
exp(cbind(
  OR = res_mort$b,
  ci.lb = res_mort$ci.lb,
  ci.ub = res_mort$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_mort$vi)
X <- model.matrix(res_mort)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_mort$sigma2) / (sum(res_mort$sigma2) + (res_mort$k-res_mort$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_mort$sigma2 / (sum(res_mort$sigma2) + (res_mort$k-res_mort$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_mort
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formmorted column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formmorted string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_mort <- final_table
#### OTHER ####
dat_oth_sui<- subset(dat_unadj_suicats, outcome == "Other")
res_oth_sui <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_oth_sui,
  method = "REML"
)
summary(res_oth_sui)
exp(cbind(
  OR = res_oth_sui$b,
  ci.lb = res_oth_sui$ci.lb,
  ci.ub = res_oth_sui$ci.ub
))
### I2 calc ###
# total I2
W <- diag(1/res_oth_sui$vi)
X <- model.matrix(res_oth_sui)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Sum of total heterogeneity (between + within)
100 * sum(res_oth_sui$sigma2) / (sum(res_oth_sui$sigma2) + (res_oth_sui$k-res_oth_sui$p)/sum(diag(P)))
# Between (left) and within (right)
100 * res_oth_sui$sigma2 / (sum(res_oth_sui$sigma2) + (res_oth_sui$k-res_oth_sui$p)/sum(diag(P)))
### Leave one out ###
loo <- dat_oth_sui
studies <- unique(loo$study)
# Create results table
loo_results <- data.frame(
  Study = studies,
  OR = NA,
  CI_low = NA,
  CI_high = NA,
  OR_CI = NA   # formoth_suied column
)
for (i in seq_along(studies)) {
  s <- studies[i]
  datS <- loo[loo$study != s, ]
  result.mdS <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    data = datS,
    method = "REML"
  )
  # Extract log estimates
  est  <- result.mdS$beta[1]
  lci  <- result.mdS$ci.lb
  uci  <- result.mdS$ci.ub
  # Convert to OR
  or  <- exp(est)
  or_l <- exp(lci)
  or_u <- exp(uci)
  # Store rounded values
  loo_results$OR[i]      <- round(or, 2)
  loo_results$CI_low[i]  <- round(or_l, 2)
  loo_results$CI_high[i] <- round(or_u, 2)
  # Create formoth_suied string
  loo_results$OR_CI[i] <- paste0(
    round(or, 2),
    " (",
    round(or_l, 2),
    ", ",
    round(or_u, 2),
    ")"
  )
}
final_table <- loo_results[, c("Study", "OR_CI")]
final_oth_sui <- final_table
#### PH x SUI CATS EGGER PLOTS ####
plot_egger <- function(dat, title_name) {
  
  dat$sei <- sqrt(dat$vi)
  
  egger_multi <- rma.mv(
    yi = yi,
    V = vi,
    random = ~ 1 | study/row,
    mods = ~ sei,
    data = dat
  )
  
  # Funnel plot
  funnel(egger_multi,
         yaxis = "sei",
         xlab = "Effect Size",
         ylab = "SE",
         main = title_name,
         shade = c("white", "gray85", "gray75"),
         refline = coef(egger_multi)[1])
  
  # Egger line (correct orientation)
  b0 <- coef(egger_multi)[1]
  b1 <- coef(egger_multi)[2]
  
  x_vals <- seq(min(dat$yi), max(dat$yi), length.out = 100)
  y_vals <- (x_vals - b0) / b1
  
  lines(x_vals, y_vals, col = "red", lwd = 2)
  
  # Egger stats text
  egger_sum <- summary(egger_multi)
  est <- egger_sum$beta[2]
  se  <- egger_sum$se[2]
  p   <- egger_sum$pval[2]
  
  p_text <- ifelse(p < .001, "< .001", paste0("= ", round(p, 3)))
  
  label <- paste0(
    "Egger: b = ", round(est, 2),
    ", p ", p_text
  )
  
  mtext(label, side = 3, line = 0.5, adj = 1, cex = 0.6)
}

png("Egger_plots_sui.png", width = 1000, height = 1300)
par(mfrow = c(3,3))
plot_egger(dat_idea, "Suicidal ideation")
plot_egger(dat_self_harm, "Self-harm")
plot_egger(dat_att, "Suicide attempt")
plot_egger(dat_mort, "Suicide mortality")
plot_egger(dat_oth_sui, "Other suicidality")
dev.off()

png("Egger_plots_sui_all.png", width = 1000, height = 1000)
plot_egger(dat_unadj_suicats, "Suicidality")
dev.off()

#### PH x SUI CATS COMBINED LOO SHEET ####
colnames(final_sui_cats) <- c("Study", "OR (95% CI)")
colnames(final_idea) <- c("Study", "OR (95% CI)")
colnames(final_self_harm) <- c("Study", "OR (95% CI)")
colnames(final_att) <- c("Study", "OR (95% CI)")
colnames(final_mort) <- c("Study", "OR (95% CI)")
colnames(final_oth_sui) <- c("Study", "OR (95% CI)")

write_xlsx(
  list(
    All = final_sui_cats,
    Ideation = final_idea,
    Self_Harm = final_self_harm,
    Attempt = final_att,
    Mortality = final_mort,
    Other = final_oth_sui
  ),
  "LOO_all_results_sui.xlsx")

############################


#### ALL SUICIDE - ADJ  ####
############################
#### Import Table ####
adj_allsui <- read_csv("Meta Files/UP_Adj_PH_Over x All Sui.csv")
View(adj_allsui)
#### ratios ####
dat_ratio <- adj_allsui %>%
  filter(type %in% c("OR","HR","RR","IRR","SMR","MMR","RMST", "ARR", "PR", "RRR")) %>%
  mutate(
    yi = log(effect),
    vi = ((log(upper) - log(lower)) / (2 * 1.96))^2
  )
#### beta/SE ####
dat_beta <- adj_allsui %>%
  filter(type == "beta") %>%     
  mutate(
    yi = beta,                             
    vi = SE^2,                             
    effect_type = "beta"
  )
#### F/partial eta #### 
#MASSI
dat_F <- adj_allsui %>%
  filter(type == "ANCOVA") %>%
  mutate(
    df_error_calc = case_when(
      !is.na(F) & !is.na(eta_p2) & eta_p2 > 0 & eta_p2 < 1 ~
        F * (1 - eta_p2) / eta_p2,
      TRUE ~ NA_real_
    ),
    
    # Partial correlation
    r = case_when(
      !is.na(eta_p2) ~ sqrt(eta_p2),
      !is.na(F) & !is.na(df_error_calc) ~
        sqrt(F / (F + df_error_calc)),
      TRUE ~ NA_real_
    ),
    
    # Approximate effective N 
    # (this to have a general script and in case N is unknown)
    #n_eff = case_when(
    #  !is.na(df_error_calc) ~ df_error_calc + 2,
    #  TRUE ~ NA_real_
    #),
    
    # Here I use the n from the paper
    n_eff = 112,
    
    # r -> SMD -> log(OR)
    yi = (2 * pi / sqrt(3)) *
      r / sqrt(1 - r^2),
    
    # Delta-method variance on log(OR) scale
    vi = (4 * pi^2 / 3) /
      ((n_eff - 3) * (1 - r^2)),
    
    se = sqrt(vi),
    
    OR    = exp(yi),
    OR_lo = exp(yi - 1.96 * se),
    OR_hi = exp(yi + 1.96 * se)
  )
#### combine all effect sizes ####
adj_allsui <- bind_rows(
  dat_ratio,
  dat_beta,
  dat_F
)
View(adj_allsui)
#### ALL CONDS X ALL SUI ####
dat_adj_allsui <- adj_allsui %>% 
  filter(
    !is.na(yi),
    !is.na(vi),
    is.finite(yi),
    is.finite(vi),
    vi > 0
  )
res_all_ad <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_adj_allsui,            
  method = "REML"               
)
summary(res_all_ad)
# transform to odds ratios #
exp(cbind(
  OR = res_all_ad$b,
  ci.lb = res_all_ad$ci.lb,
  ci.ub = res_all_ad$ci.ub
))


#############################
#### SUICIDE CATS - ADJ  ####
#############################
#### Import Table ####
adj_suicat <- read_csv("Meta Files/UP_Adj_PH Over x Sui Cats.csv")
View(adj_suicat)
#### ratios ####
dat_ratio <- adj_suicat %>%
  filter(type %in% c("OR","HR","RR","IRR","SMR","MMR","RMST", "ARR", "PR", "RRR")) %>%
  mutate(
    yi = log(effect),
    vi = ((log(upper) - log(lower)) / (2 * 1.96))^2
  )
#### beta/SE ####
dat_beta <- adj_suicat %>%
  filter(type == "beta") %>%     
  mutate(
    yi = beta,                             
    vi = SE^2,                             
    effect_type = "beta"
  )
#### F/partial eta #### 
#MASSI
dat_F <- adj_allsui %>%
  filter(type == "ANCOVA") %>%
  mutate(
    df_error_calc = case_when(
      !is.na(F) & !is.na(eta_p2) & eta_p2 > 0 & eta_p2 < 1 ~
        F * (1 - eta_p2) / eta_p2,
      TRUE ~ NA_real_
    ),
    
    # Partial correlation
    r = case_when(
      !is.na(eta_p2) ~ sqrt(eta_p2),
      !is.na(F) & !is.na(df_error_calc) ~
        sqrt(F / (F + df_error_calc)),
      TRUE ~ NA_real_
    ),
    
    # Approximate effective N 
    # (this to have a general script and in case N is unknown)
    #n_eff = case_when(
    #  !is.na(df_error_calc) ~ df_error_calc + 2,
    #  TRUE ~ NA_real_
    #),
    
    # Here I use the n from the paper
    n_eff = 112,
    
    # r -> SMD -> log(OR)
    yi = (2 * pi / sqrt(3)) *
      r / sqrt(1 - r^2),
    
    # Delta-method variance on log(OR) scale
    vi = (4 * pi^2 / 3) /
      ((n_eff - 3) * (1 - r^2)),
    
    se = sqrt(vi),
    
    OR    = exp(yi),
    OR_lo = exp(yi - 1.96 * se),
    OR_hi = exp(yi + 1.96 * se)
  )
#### combine all effect sizes ####
adj_suicat <- bind_rows(
  dat_ratio,
  dat_beta,
  dat_F
)
View(adj_suicat)
#### ALL CONDS X ALL SUI ####
dat_adj_suicat <- adj_suicat %>% 
  filter(
    !is.na(yi),
    !is.na(vi),
    is.finite(yi),
    is.finite(vi),
    vi > 0
  )
res_cat_ad <- rma.mv(
  yi,
  vi,
  random = ~ 1 | study/row,
  data = dat_adj_suicat,            
  method = "REML"               
)
summary(res_cat_ad)
# transform to odds ratios #
exp(cbind(
  OR = res_cat_ad$b,
  ci.lb = res_cat_ad$ci.lb,
  ci.ub = res_cat_ad$ci.ub
))