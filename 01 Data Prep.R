library(meta)
library(dplyr)
####################
#### Unadjusted ####
####################
#### Ahn (2010) - incidence/person years - M/F ####
Ahn_data <- data.frame(
  study = c("Ahn (2010)", "Ahn (2010)"),
  sex = c("Male", "Female"),
  cases_exp = c(9.3, 8.3),
  py_exp = c(100000, 100000),
  cases_unexp = c(2.6, 2.1),
  py_unexp = c(100000, 100000)
)
combined_Ahn <- Ahn_data %>%
  group_by(study) %>%
  summarise(
    cases_exp = sum(cases_exp),
    py_exp = sum(py_exp),
    cases_unexp = sum(cases_unexp),
    py_unexp = sum(py_unexp)
  ) %>%
  ungroup()
#### Park (2010) - OR - M/F ####
Park_ratio <- data.frame(
  study = c("Park(2008)", "Park(2008)"),
  group = c("Male", "Female"),
  odds = c(6.531, 3.721),
  lower = c(0.407, 0.335),
  upper = c(104.877, 41.348)
)
Park_ratio <- Park_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Park_combined <- metagen(TE = Park_ratio$logTE,
                         seTE = Park_ratio$SE,
                         studlab = Park_ratio$sex,
                         sm = "OR",
                         commom = TRUE,
                         random = FALSE)
Park_logTE <- Park_combined$TE.fixed
Park_SE <- Park_combined$seTE.fixed

Park_OR <- exp(Park_logTE)
Park_lower <- exp(Park_logTE - 1.96*Park_SE)
Park_upper <- exp(Park_logTE + 1.96*Park_SE)

#### Park (2010) - aOR - M/F ####
Park_ratio_a <- data.frame(
  study = c("Park(2008)", "Park(2008)"),
  group = c("Male", "Female"),
  odds = c(8.916, 1.829),
  lower = c(0.553, 0.108),
  upper = c(143.865, 31.021)
)
Park_ratio_a <- Park_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Park_combined_a <- metagen(TE = Park_ratio_a$logTE,
                           seTE = Park_ratio_a$SE,
                           studlab = Park_ratio_a$sex,
                           sm = "OR",
                           commom = TRUE,
                           random = FALSE)
Park_logTE_a <- Park_combined_a$TE.fixed
Park_SE_a <- Park_combined_a$seTE.fixed

Park_aOR <- exp(Park_logTE_a)
Park_alower <- exp(Park_logTE_a - 1.96*Park_SE_a)
Park_aupper <- exp(Park_logTE_a + 1.96*Park_SE_a)


#### Liu (2019) - OR - sleep dur - ideation ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)", "Liu (2019)"),
  group = c("<6h", "6h", "7h", "8h"),
  odds = c(1.29, 0.91, 0.96, 0.77),
  lower = c(0.96, 0.71, 0.74, 0.57),
  upper = c(1.6, 1.17, 1.26, 1.04)
)

Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)
#### Liu (2019) - OR - sleep dur - NSSI ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)", "Liu (2019)"),
  group = c("<6h", "6h", "7h", "8h"),
  odds = c(1.49, 0.96, 1.11, 0.83),
  lower = c(1.11, 0.73, 0.84, 0.60),
  upper = c(2.00, 1.27, 1.49, 1.15)
)
Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)

#### Liu (2019) - OR - sleep dur - attempt ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)", "Liu (2019)"),
  group = c("<6h", "6h", "7h", "8h"),
  odds = c(1.22, 0.82, 1.37, 1.18),
  lower = c(0.71, 0.49, 0.83, 0.69),
  upper = c(2.11, 1.37, 2.26, 2.03)
)

Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)

#### Liu (2019) - OR - sleep qual - ideation ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)", "Liu (2019)"),
  group = c("good", "fair", "poor", "very poor"),
  odds = c(1.21, 1.51, 2.06, 2.30),
  lower = c(0.89, 1.13, 1.52, 1.59),
  upper = c(1.65, 2.01, 2.80, 3.33)
)
Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)
#### Liu (2019) - OR - sleep qual - NSSI ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)", "Liu (2019)"),
  group = c("good", "fair", "poor", "very poor"),
  odds = c(1.13, 1.63, 2.09, 2.24),
  lower = c(0.82, 1.20, 1.51, 1.51),
  upper = c(1.57, 2.21, 2.90, 3.32)
)
Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)

#### Liu (2019) - OR - sleep qual - attempt ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)", "Liu (2019)"),
  group = c("good", "fair", "poor", "very poor"),
  odds = c(1.21, 1.17, 1.44, 1.45),
  lower = c(0.72, 0.71, 0.83, 0.72),
  upper = c(2.04, 1.95, 2.49, 2.89)
)

Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)
#### Liu (2019) - OR - nightmares - ideation ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)"),
  group = c("once", "several", "once/week"),
  odds = c(1.07, 1.41, 2.03),
  lower = c(0.86, 1.16, 1.56),
  upper = c(1.34, 1.72, 2.65)
)

Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)
#### Liu (2019) - OR - nightmares - NSSI ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)"),
  group = c("once", "several", "once/week"),
  odds = c(1.29, 1.98, 2.67),
  lower = c(1.01, 1.60, 2.01),
  upper = c(1.66, 2.45, 3.55)
)

Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)
#### Liu (2019) - OR - nightmares - attempt ####
Liu_ratio <- data.frame(
  study = c("Liu(2019)", "Liu(2019)","Liu (2019)"),
  group = c("once", "several", "once/week"),
  odds = c(1.32, 1.97, 3.10),
  lower = c(0.84, 1.34, 1.92),
  upper = c(2.05, 2.91, 5.00)
)

Liu_ratio <- Liu_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_combined <- metagen(TE = Liu_ratio$logTE,
                        seTE = Liu_ratio$SE,
                        studlab = Liu_ratio$group,
                        sm = "OR",
                        commom = TRUE,
                        random = FALSE)

Liu_logTE <- Liu_combined$TE.fixed
Liu_SE <- Liu_combined$seTE.fixed

Liu_OR <- exp(Liu_logTE)
Liu_lower <- exp(Liu_logTE - 1.96*Liu_SE)
Liu_upper <- exp(Liu_logTE + 1.96*Liu_SE)
#### Engberg (2015) - OR - M/F ####
Enberg_ratio <- data.frame(
  study = c("Enberg(2015)", "Enberg(2015)"),
  nightmares = c("Female", "Male"),
  odds = c(0.4, 0.8),
  lower = c(0.1, 0.2),
  upper = c(1.4, 2.4)
)

Enberg_ratio <- Enberg_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Enberg_combined <- metagen(TE = Enberg_ratio$logTE,
                           seTE = Enberg_ratio$SE,
                           studlab = Enberg_ratio$sex,
                           sm = "OR",
                           commom = TRUE,
                           random = FALSE)

Enberg_logTE <- Enberg_combined$TE.fixed
Enberg_SE <- Enberg_combined$seTE.fixed

Enberg_OR <- exp(Enberg_logTE)
Enberg_lower <- exp(Enberg_logTE - 1.96*Enberg_SE)
Enberg_upper <- exp(Enberg_logTE + 1.96*Enberg_SE)

#### Lundh (2013) - r - M/F - works? ####
# input values
r <- c(0.40, 0.13)     # correlations (girls, boys)
n <- c(450, 431)      # sample sizes
# Fisher z transformation
z <- atanh(r)
# weights
w <- n - 3
# pooled z
z_pooled <- sum(w * z) / sum(w)
# back-transform to r
r_pooled <- tanh(z_pooled)
r_pooled

#### Kuo (2010) - incidence/person years - curr/prev ####
Kuo_data <- data.frame(
  study = c("Kuo (2010)", "Kuo (2010)"),
  sex = c("Current", "Previous"),
  cases_exp = c(11.0, 8.5),
  py_exp = c(100000, 100000),
  cases_unexp = c(4.3),
  py_unexp = c(100000)
)
combined_Kuo <- Kuo_data %>%
  group_by(study) %>%
  summarise(
    cases_exp = sum(cases_exp),
    py_exp = sum(py_exp),
    cases_unexp = sum(cases_unexp),
    py_unexp = sum(py_unexp)
  ) %>%
  ungroup()

#### Webb (2017) - incidence/person years - M/F ####
Webb_data <- data.frame(
  study = c("Webb (2017)", "Webb (2017)"),
  sex = c("Male", "Female"),
  cases_exp = c(30.1, 47.9),
  py_exp = c(10000, 10000),
  cases_unexp = c(18.5, 28.4),
  py_unexp = c(10000, 10000)
)
combined_Webb <- Webb_data %>%
  group_by(study) %>%
  summarise(
    cases_exp = sum(cases_exp),
    py_exp = sum(py_exp),
    cases_unexp = sum(cases_unexp),
    py_unexp = sum(py_unexp)
  ) %>%
  ungroup()

#### Crow (2008) - OR - M/F - ideation ####
Crow_ratio <- data.frame(
  study = c("Crow(2008)", "Crow(2008)"),
  group = c("Male", "Female"),
  odds = c(0.97, 1.06),
  lower = c(0.78, 0.88),
  upper = c(1.21, 1.26)
)
Crow_ratio <- Crow_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Crow_combined <- metagen(TE = Crow_ratio$logTE,
                         seTE = Crow_ratio$SE,
                         studlab = Crow_ratio$sex,
                         sm = "OR",
                         commom = TRUE,
                         random = FALSE)
Crow_logTE <- Crow_combined$TE.fixed
Crow_SE <- Crow_combined$seTE.fixed

Crow_OR <- exp(Crow_logTE)
Crow_lower <- exp(Crow_logTE - 1.96*Crow_SE)
Crow_upper <- exp(Crow_logTE + 1.96*Crow_SE)
#### Crow (2008) - OR - M/F - attempt ####
Crow_ratio <- data.frame(
  study = c("Crow(2008)", "Crow(2008)"),
  group = c("Male", "Female"),
  odds = c(1.18, 1.28),
  lower = c(0.80, 1.0),
  upper = c(1.76, 1.64)
)
Crow_ratio <- Crow_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Crow_combined <- metagen(TE = Crow_ratio$logTE,
                         seTE = Crow_ratio$SE,
                         studlab = Crow_ratio$sex,
                         sm = "OR",
                         commom = TRUE,
                         random = FALSE)
Crow_logTE <- Crow_combined$TE.fixed
Crow_SE <- Crow_combined$seTE.fixed

Crow_OR <- exp(Crow_logTE)
Crow_lower <- exp(Crow_logTE - 1.96*Crow_SE)
Crow_upper <- exp(Crow_logTE + 1.96*Crow_SE)

#### UPDATED SEARCH #####
#### Pawley (2026) - rev coded OR + combination ####
Pawley_school <- tibble::tibble(
  OR_reported = 0.82,
  CI_lower_reported = 0.78,
  CI_upper_reported = 0.87
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Pawley_school #1.22 (1.15-1.28)

Pawley_noschool <- tibble::tibble(
  OR_reported = 1.00,
  CI_lower_reported = 0.95,
  CI_upper_reported = 1.05
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Pawley_noschool #1.00 (0.952-1.05)

Pawley_ratio <- data.frame(
  study = c("Pawley (2026)", "Pawley (2026)"),
  group = c("School", "No school"),
  odds = c(1.22, 1.00),
  lower = c(1.15, 0.952),
  upper = c(1.28, 1.05)
)
Pawley_ratio <- Pawley_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Pawley_combined <- metagen(TE = Pawley_ratio$logTE,
                            seTE = Pawley_ratio$SE,
                            studlab = Pawley_ratio$sex,
                            sm = "OR",
                            commom = TRUE,
                            random = FALSE)
Pawley_logTE <- Pawley_combined$TE.fixed
Pawley_SE <- Pawley_combined$seTE.fixed

Pawley_OR <- exp(Pawley_logTE)
Pawley_lower <- exp(Pawley_logTE - 1.96*Pawley_SE)
Pawley_upper <- exp(Pawley_logTE + 1.96*Pawley_SE)
#### Wang (2025) - rev coded OR, ideation ####
Wang_idea <- tibble::tibble(
  OR_reported = 0.90,
  CI_lower_reported = 0.85,
  CI_upper_reported = 0.94
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Wang_idea #1.11 (1.06-1.18)
#### Wang (2025) - rev coded OR, SH ####
Wang_SH <- tibble::tibble(
  OR_reported = 0.89,
  CI_lower_reported = 0.84,
  CI_upper_reported = 0.93
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Wang_SH #1.12 (1.08-1.19) 
#### Wang (2025) - rev coded OR, attempt ####
Wang_att <- tibble::tibble(
  OR_reported = 0.93,
  CI_lower_reported = 0.87,
  CI_upper_reported = 0.98
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Wang_att #1.08 (1.02-1.15)
##################
#### Adjusted ####
##################
#### Kuo (2010) - aHR - curr/prev ####
Kuo_ratio_a <- data.frame(
  study = c("Kuo(2010)", "Kuo(2010)"),
  group = c("Previous", "Current"),
  odds = c(1.76, 2.26),
  lower = c(0.9, 1.43),
  upper = c(3.43, 3.58)
)
Kuo_ratio_a <- Kuo_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Kuo_combined_a <- metagen(TE = Kuo_ratio_a$logTE,
                          seTE = Kuo_ratio_a$SE,
                          studlab = Kuo_ratio_a$sex,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)
Kuo_logTE_a <- Kuo_combined_a$TE.fixed
Kuo_SE_a <- Kuo_combined_a$seTE.fixed

Kuo_aHR <- exp(Kuo_logTE_a)
Kuo_alower <- exp(Kuo_logTE_a - 1.96*Kuo_SE_a)
Kuo_aupper <- exp(Kuo_logTE_a + 1.96*Kuo_SE_a)


#### Chen (2024) - aHR - curr/prev ####
Chen_ratio_a <- data.frame(
  study = c("Chen(2024)", "Chen(2024)"),
  group = c("Current", "Previous"),
  odds = c(1.67, 1.72),
  lower = c(1.24, 1.16),
  upper = c(2.25, 2.55)
)
Chen_ratio_a <- Chen_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Chen_combined_a <- metagen(TE = Chen_ratio_a$logTE,
                           seTE = Chen_ratio_a$SE,
                           studlab = Chen_ratio_a$sex,
                           sm = "OR",
                           commom = TRUE,
                           random = FALSE)
Chen_logTE_a <- Chen_combined_a$TE.fixed
Chen_SE_a <- Chen_combined_a$seTE.fixed

Chen_aHR <- exp(Chen_logTE_a)
Chen_alower <- exp(Chen_logTE_a - 1.96*Chen_SE_a)
Chen_aupper <- exp(Chen_logTE_a + 1.96*Chen_SE_a)


#### Richard (2015) - aHR - <12/12-17 ####
Richard_ratio_a <- data.frame(
  study = c("Richard(2015)", "Richard(2015)"),
  group = c("<12", "12-17"),
  odds = c(1.49, 1.57),
  lower = c(1.04, 1.09),
  upper = c(2.14, 2.26)
)
Richard_ratio_a <- Richard_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Richard_combined_a <- metagen(TE = Richard_ratio_a$logTE,
                              seTE = Richard_ratio_a$SE,
                              studlab = Richard_ratio_a$sex,
                              sm = "OR",
                              commom = TRUE,
                              random = FALSE)
Richard_logTE_a <- Richard_combined_a$TE.fixed
Richard_SE_a <- Richard_combined_a$seTE.fixed

Richard_aHR <- exp(Richard_logTE_a)
Richard_alower <- exp(Richard_logTE_a - 1.96*Richard_SE_a)
Richard_aupper <- exp(Richard_logTE_a + 1.96*Richard_SE_a)


#### Luntamo (2014) - aOR - M/F - headache ####
Luntamo_ratio_a <- data.frame(
  study = c("Luntamo(2014)", "Luntamo(2014)"),
  group = c("Male", "Female"),
  odds = c(1.2, 0.6),
  lower = c(0.4, 0.2),
  upper = c(3.6, 2.3)
)

Luntamo_ratio_a <- Luntamo_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Luntamo_combined_a <- metagen(TE = Luntamo_ratio_a$logTE,
                              seTE = Luntamo_ratio_a$SE,
                              studlab = Luntamo_ratio_a$sex,
                              sm = "OR",
                              commom = TRUE,
                              random = FALSE)
Luntamo_logTE_a <- Luntamo_combined_a$TE.fixed
Luntamo_SE_a <- Luntamo_combined_a$seTE.fixed

Luntamo_aOR <- exp(Luntamo_logTE_a)
Luntamo_alower <- exp(Luntamo_logTE_a - 1.96*Luntamo_SE_a)
Luntamo_aupper <- exp(Luntamo_logTE_a + 1.96*Luntamo_SE_a)


#### Luntamo (2014) - aOR - M/F - abdominal ####
Luntamo_ratio_a <- data.frame(
  study = c("Luntamo(2014)", "Luntamo(2014)"),
  group = c("Male", "Female"),
  odds = c(1.6, 1.4),
  lower = c(0.5, 0.5),
  upper = c(4.9, 4.4)
)
Luntamo_ratio_a <- Luntamo_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Luntamo_combined_a <- metagen(TE = Luntamo_ratio_a$logTE,
                              seTE = Luntamo_ratio_a$SE,
                              studlab = Luntamo_ratio_a$sex,
                              sm = "OR",
                              commom = TRUE,
                              random = FALSE)
Luntamo_logTE_a <- Luntamo_combined_a$TE.fixed
Luntamo_SE_a <- Luntamo_combined_a$seTE.fixed

Luntamo_aOR <- exp(Luntamo_logTE_a)
Luntamo_alower <- exp(Luntamo_logTE_a - 1.96*Luntamo_SE_a)
Luntamo_aupper <- exp(Luntamo_logTE_a + 1.96*Luntamo_SE_a)


#### Liu (2019) - aOR - sleep dur - ideation ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)","Liu (2019)", "Liu (2019)"),
  group = c("<6h", "6h", "7h", "8h"),
  odds = c(0.85, 0.74, 0.76, 0.72),
  lower = c(0.58, 0.53, 0.56, 0.52),
  upper = c(1.24, 1.05, 1.03, 1.01)
)

Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)

Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)

#### Liu (2019) - aOR - sleep dur - NSSI ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)","Liu (2019)", "Liu (2019)"),
  group = c("<6h", "6h", "7h", "8h"),
  odds = c(1.32, 1.00, 0.97, 0.86),
  lower = c(0.89, 0.69, 0.69, 0.6),
  upper = c(1.97, 1.45, 1.35, 1.23)
)

Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)

Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)

#### Liu (2019) - aOR - sleep dur - attempt ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)"),
  group = c("<6h", "6h", "7h", "8h"),
  odds = c(1.07, 0.90, 1.36, 1.17),
  lower = c(0.52, 0.46, 0.78, 0.65),
  upper = c(2.20, 1.75, 2.36, 2.09)
)
Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)
Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)
#### Liu (2019) - aOR - sleep qual - ideation ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)","Liu (2019)","Liu (2019)"),
  group = c("good", "fair", "poor", "very poor"),
  odds = c(1.13, 1.21, 1.27, 1.28),
  lower = c(0.81, 0.87, 0.89, 0.84),
  upper = c(1.58, 1.67, 1.80, 1.95)
)

Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)

Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)

#### Liu (2019) - aOR - sleep qual - NSSI ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)","Liu (2019)","Liu (2019)"),
  group = c("good", "fair", "poor", "very poor"),
  odds = c(1.02, 1.23, 1.19, 1.50),
  lower = c(0.71, 0.87, 0.81, 0.95),
  upper = c(1.47, 1.74, 1.73, 2.35)
)

Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)

Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)
#### Liu (2019) - aOR - sleep qual - attempt ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)","Liu (2019)","Liu (2019)"),
  group = c("good", "fair", "poor", "very poor"),
  odds = c(1.19, 1.13, 0.97, 0.94),
  lower = c(0.68, 0.64, 0.52, 0.43),
  upper = c(2.10, 1.98, 1.83, 2.03)
)

Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)

Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)
#### Liu (2019) - aOR - nightmares - ideation ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)","Liu (2019)"),
  group = c("once", "several", "once/week"),
  odds = c(0.95, 1.03, 1.13),
  lower = c(0.75, 0.83, 0.83),
  upper = c(1.21, 1.28, 1.52)
)

Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)

Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)
#### Liu (2019) - aOR - nightmares - NSSI ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)","Liu (2019)"),
  group = c("once", "several", "once/week"),
  odds = c(1.03, 1.31, 1.52),
  lower = c(0.79, 1.04, 1.10),
  upper = c(1.34, 1.66, 2.08)
)

Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)

Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)
#### Liu (2019) - aOR - nightmares - attempt ####
Liu_a_ratio <- data.frame(
  study = c("Liu (2019)", "Liu (2019)","Liu (2019)"),
  group = c("once", "several", "once/week"),
  odds = c(1.26, 1.66, 1.96),
  lower = c(0.78, 1.08, 1.15),
  upper = c(2.03, 2.53, 3.33)
)

Liu_a_ratio <- Liu_a_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Liu_a_combined <- metagen(TE = Liu_a_ratio$logTE,
                          seTE = Liu_a_ratio$SE,
                          studlab = Liu_a_ratio$group,
                          sm = "OR",
                          commom = TRUE,
                          random = FALSE)

Liu_a_logTE <- Liu_a_combined$TE.fixed
Liu_a_SE <- Liu_a_combined$seTE.fixed

Liu_a_OR <- exp(Liu_a_logTE)
Liu_a_lower <- exp(Liu_a_logTE - 1.96*Liu_a_SE)
Liu_a_upper <- exp(Liu_a_logTE + 1.96*Liu_a_SE)
#### Crow (2008) - aOR - M/F - ideation ####
Crow_ratio_a <- data.frame(
  study = c("Crow(2008)", "Crow(2008)"),
  group = c("Male", "Female"),
  odds = c(0.94, 1.02),
  lower = c(0.75, 0.85),
  upper = c(1.19, 1.23)
)

Crow_ratio_a <- Crow_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Crow_combined_a <- metagen(TE = Crow_ratio_a$logTE,
                           seTE = Crow_ratio_a$SE,
                           studlab = Crow_ratio_a$sex,
                           sm = "OR",
                           commom = TRUE,
                           random = FALSE)
Crow_logTE_a <- Crow_combined_a$TE.fixed
Crow_SE_a <- Crow_combined_a$seTE.fixed

Crow_aOR <- exp(Crow_logTE_a)
Crow_alower <- exp(Crow_logTE_a - 1.96*Crow_SE_a)
Crow_aupper <- exp(Crow_logTE_a + 1.96*Crow_SE_a)


#### Crow (2008) - aOR - M/F - attempt ####
Crow_ratio_a <- data.frame(
  study = c("Crow(2008)", "Crow(2008)"),
  group = c("Male", "Female"),
  odds = c(1.16, 1.18),
  lower = c(0.78, 0.92),
  upper = c(1.74, 1.53)
)

Crow_ratio_a <- Crow_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Crow_combined_a <- metagen(TE = Crow_ratio_a$logTE,
                           seTE = Crow_ratio_a$SE,
                           studlab = Crow_ratio_a$sex,
                           sm = "OR",
                           commom = TRUE,
                           random = FALSE)
Crow_logTE_a <- Crow_combined_a$TE.fixed
Crow_SE_a <- Crow_combined_a$seTE.fixed

Crow_aOR <- exp(Crow_logTE_a)
Crow_alower <- exp(Crow_logTE_a - 1.96*Crow_SE_a)
Crow_aupper <- exp(Crow_logTE_a + 1.96*Crow_SE_a)


#### Webb (2008) - aIRR - M/F ####
Webb_ratio_a <- data.frame(
  study = c("Webb(2017)", "Webb(2017)"),
  group = c("Male", "Female"),
  odds = c(1.54, 1.47),
  lower = c(1.46, 1.40),
  upper = c(1.62, 1.55)
)

Webb_ratio_a <- Webb_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Webb_combined_a <- metagen(TE = Webb_ratio_a$logTE,
                           seTE = Webb_ratio_a$SE,
                           studlab = Webb_ratio_a$sex,
                           sm = "OR",
                           commom = TRUE,
                           random = FALSE)
Webb_logTE_a <- Webb_combined_a$TE.fixed
Webb_SE_a <- Webb_combined_a$seTE.fixed

Webb_aOR <- exp(Webb_logTE_a)
Webb_alower <- exp(Webb_logTE_a - 1.96*Webb_SE_a)
Webb_aupper <- exp(Webb_logTE_a + 1.96*Webb_SE_a)


#### Richard (2008) - aHR - <12, 12-17 ####
Richard_ratio_a <- data.frame(
  study = c("Richard(2015)", "Richard(2015)"),
  group = c("<12", "12-17"),
  odds = c(0.95, 1.17),
  lower = c(0.75, 0.96),
  upper = c(1.21, 1.47)
)

Richard_ratio_a <- Richard_ratio_a %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Richard_combined_a <- metagen(TE = Richard_ratio_a$logTE,
                              seTE = Richard_ratio_a$SE,
                              studlab = Richard_ratio_a$sex,
                              sm = "OR",
                              commom = TRUE,
                              random = FALSE)
Richard_logTE_a <- Richard_combined_a$TE.fixed
Richard_SE_a <- Richard_combined_a$seTE.fixed

Richard_aOR <- exp(Richard_logTE_a)
Richard_alower <- exp(Richard_logTE_a - 1.96*Richard_SE_a)
Richard_aupper <- exp(Richard_logTE_a + 1.96*Richard_SE_a)


#### UPDATED SEARCH #####
#### Pawley (2026) - rev coded aOR + combination ####
Pawley_school <- tibble::tibble(
  OR_reported = 0.93,
  CI_lower_reported = 0.87,
  CI_upper_reported = 0.98
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Pawley_school #1.08 (1.02-1.15)

Pawley_noschool <- tibble::tibble(
  OR_reported = 1.01,
  CI_lower_reported = 0.95,
  CI_upper_reported = 1.06
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Pawley_noschool #0.990 (0.943-1.05)

Pawley_ratio <- data.frame(
  study = c("Pawley (2026)", "Pawley (2026)"),
  group = c("School", "No school"),
  odds = c(1.08, 0.990),
  lower = c(1.02, 0.943),
  upper = c(1.15, 1.05)
)
Pawley_ratio <- Pawley_ratio %>%
  mutate(
    logTE = log(odds),
    SE = (log(upper) - log(lower)) / (2*1.96)
  )
Pawley_combined <- metagen(TE = Pawley_ratio$logTE,
                           seTE = Pawley_ratio$SE,
                           studlab = Pawley_ratio$sex,
                           sm = "OR",
                           commom = TRUE,
                           random = FALSE)
Pawley_logTE <- Pawley_combined$TE.fixed
Pawley_SE <- Pawley_combined$seTE.fixed

Pawley_OR <- exp(Pawley_logTE)
Pawley_lower <- exp(Pawley_logTE - 1.96*Pawley_SE)
Pawley_upper <- exp(Pawley_logTE + 1.96*Pawley_SE)

#### Wang (2025) - rev coded aOR, ideation ####
Wang_idea <- tibble::tibble(
  OR_reported = 0.92,
  CI_lower_reported = 0.86,
  CI_upper_reported = 0.98
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Wang_idea #1.09 (1.02-1.16)
#### Wang (2025) - rev coded aOR, SH ####
Wang_SH <- tibble::tibble(
  OR_reported = 0.88,
  CI_lower_reported = 0.81,
  CI_upper_reported = 0.95
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Wang_SH #1.14 (1.05-1.23)
#### Wang (2025) - rev coded aOR, attempt ####
Wang_att <- tibble::tibble(
  OR_reported = 0.93,
  CI_lower_reported = 0.85,
  CI_upper_reported = 1.01
) %>%
  mutate(
    OR = 1 / OR_reported,
    CI_lower = 1 / CI_upper_reported,
    CI_upper = 1 / CI_lower_reported,
    yi = log(OR),
    sei = (log(CI_upper) - log(CI_lower)) / (2 * 1.96),
    vi = sei^2,
    OR_95CI = sprintf("%.2f (%.2f, %.2f)", OR, CI_lower, CI_upper)
  )
Wang_att #1.08 (0.990-1.18)
