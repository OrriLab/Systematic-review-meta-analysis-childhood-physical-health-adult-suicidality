
# ============================================================
# MOVER: Pairwise comparisons of pooled odds ratios
# Zou & Donner (2008)
#
# Assumptions:
# - Zero correlation between effect estimates
# - Input confidence intervals are 95% CIs
# - No correction for multiple comparisons
# ============================================================


# ------------------------------------------------------------
# 1. Load packages
# ------------------------------------------------------------

library(readxl)
library(dplyr)
library(ggplot2)
library(writexl)


# ------------------------------------------------------------
# 2. Import data
# ------------------------------------------------------------

dat <- read_excel("Main Analysis ORs.xlsx")

dat <- dat %>%
  select(Condition, OR, LCI, UCI) %>%
  mutate(
    Condition = as.character(Condition),
    OR = as.numeric(OR),
    LCI = as.numeric(LCI),
    UCI = as.numeric(UCI)
  )

# Check validity of input data
stopifnot(
  nrow(dat) >= 2,
  !anyNA(dat),
  !anyDuplicated(dat$Condition),
  all(is.finite(dat$OR)),
  all(is.finite(dat$LCI)),
  all(is.finite(dat$UCI)),
  all(dat$LCI > 0),
  all(dat$OR > dat$LCI),
  all(dat$UCI > dat$OR)
)

# Order physical conditions by decreasing pooled OR
dat <- dat %>%
  arrange(desc(OR))


# ------------------------------------------------------------
# 3. Define MOVER function
# ------------------------------------------------------------

mover <- function(OR1, LCI1, UCI1,
                  OR2, LCI2, UCI2) {
  
  # Transform estimates to log scale
  theta1 <- log(OR1)
  theta2 <- log(OR2)
  
  L1 <- log(LCI1)
  U1 <- log(UCI1)
  
  L2 <- log(LCI2)
  U2 <- log(UCI2)
  
  # Difference between log-ORs
  D <- theta1 - theta2
  
  # Recover distances from confidence limits
  a <- theta1 - L1
  b <- U2 - theta2
  
  c <- U1 - theta1
  d <- theta2 - L2
  
  # MOVER confidence limits
  # Assuming zero correlation
  lower <- D - sqrt(a^2 + b^2)
  upper <- D + sqrt(c^2 + d^2)
  
  # Approximate standard errors
  z <- qnorm(0.975)
  
  SE1 <- (U1 - L1) / (2 * z)
  SE2 <- (U2 - L2) / (2 * z)
  
  SE_diff <- sqrt(SE1^2 + SE2^2)
  
  # Wald p-value
  p_value <- 2 * pnorm(-abs(D / SE_diff))
  
  # Return results
  data.frame(
    Log_ROR = D,
    ROR = exp(D),
    LCI_MOVER = exp(lower),
    UCI_MOVER = exp(upper),
    p_value = p_value,
    Significant = lower > 0 | upper < 0
  )
}


# ------------------------------------------------------------
# 4. Generate all pairwise comparisons
# ------------------------------------------------------------

pairs <- combn(seq_len(nrow(dat)), 2)

results <- bind_rows(
  lapply(seq_len(ncol(pairs)), function(k) {
    
    i <- pairs[1, k]
    j <- pairs[2, k]
    
    comparison <- mover(
      OR1  = dat$OR[i],
      LCI1 = dat$LCI[i],
      UCI1 = dat$UCI[i],
      
      OR2  = dat$OR[j],
      LCI2 = dat$LCI[j],
      UCI2 = dat$UCI[j]
    )
    
    data.frame(
      Condition1 = dat$Condition[i],
      Condition2 = dat$Condition[j],
      
      OR1 = dat$OR[i],
      LCI1 = dat$LCI[i],
      UCI1 = dat$UCI[i],
      
      OR2 = dat$OR[j],
      LCI2 = dat$LCI[j],
      UCI2 = dat$UCI[j],
      
      comparison
    )
  })
)


# ------------------------------------------------------------
# 5. Format results
# ------------------------------------------------------------

results <- results %>%
  mutate(
    OR1_CI = sprintf(
      "%.2f (%.2f-%.2f)", OR1, LCI1, UCI1
    ),
    
    OR2_CI = sprintf(
      "%.2f (%.2f-%.2f)", OR2, LCI2, UCI2
    ),
    
    ROR_CI = sprintf(
      "%.2f (%.2f-%.2f)",
      ROR, LCI_MOVER, UCI_MOVER
    ),
    
    Significance = ifelse(
      Significant, "Yes", "No"
    )
  )

# View complete results
View(results)
write.csv(results, "MOVER_results.csv", row.names = FALSE)


# Extract significant comparisons only
results_significant <- results %>%
  filter(Significant) %>%
  arrange(desc(ROR))
View(results_significant)


# ------------------------------------------------------------
# 6. Summary of results
# ------------------------------------------------------------

summary_results <- data.frame(
  Number_conditions = nrow(dat),
  
  Number_comparisons = nrow(results),
  
  Significant_comparisons =
    sum(results$Significant),
  
  Non_significant_comparisons =
    sum(!results$Significant),
  
  Percentage_significant =
    100 * mean(results$Significant)
)

print(summary_results)


# ------------------------------------------------------------
# 7. Create simplified results table
# ------------------------------------------------------------

results_simpl <- results %>%
  select(
    Condition1,
    Condition2,
    OR1_CI,
    OR2_CI,
    ROR_CI,
    p_value,
    Significance
  )

View(results_simpl)
write.csv(results_simpl, "MOVER_results_simpl.csv", row.names = FALSE)


# ------------------------------------------------------------
# 8. Create summary for each physical condition
# ------------------------------------------------------------

condition_summary <- bind_rows(
  lapply(dat$Condition, function(x) {
    
    comparisons_x <- results %>%
      filter(Condition1 == x | Condition2 == x)
    
    data.frame(
      Condition = x,
      
      Number_comparisons = nrow(comparisons_x),
      
      Significantly_higher = sum(
        comparisons_x$Significant &
          (
            (comparisons_x$Condition1 == x &
               comparisons_x$ROR > 1) |
              (comparisons_x$Condition2 == x &
                 comparisons_x$ROR < 1)
          )
      ),
      
      Significantly_lower = sum(
        comparisons_x$Significant &
          (
            (comparisons_x$Condition1 == x &
               comparisons_x$ROR < 1) |
              (comparisons_x$Condition2 == x &
                 comparisons_x$ROR > 1)
          )
      ),
      
      Not_significantly_different =
        sum(!comparisons_x$Significant)
    )
  })
)

condition_summary <- dat %>%
  left_join(condition_summary, by = "Condition")

View(condition_summary)
write.csv(condition_summary, "MOVER_summary_by_condition.csv", row.names = FALSE)



# ------------------------------------------------------------
# 9. Prepare data for heatmap
# ------------------------------------------------------------

plot_data <- results %>%
  mutate(
    Condition1 = factor(
      Condition1,
      levels = rev(dat$Condition)
    ),
    
    Condition2 = factor(
      Condition2,
      levels = dat$Condition
    ),
    
    Label = ifelse(Significant, "*", "")
  )


# ------------------------------------------------------------
# 10. Heatmap of ratios of odds ratios
# ------------------------------------------------------------

p1 <- ggplot(
  plot_data,
  aes(x = Condition2, y = Condition1,fill = Log_ROR)) +
  geom_tile(color = "white",linewidth = 0.2) +
  geom_text(aes(label = Label),size = 6) +
  scale_fill_gradient(
    low = "#F7FBFF",
    high = "#08519C",
    name = "Ratio of ORs",
    limits = c(0, max(plot_data$Log_ROR)),
    labels = function(x) sprintf("%.2f", exp(x))
  ) +
  scale_x_discrete(drop = FALSE) +
  scale_y_discrete(drop = FALSE) +
  coord_fixed() +
  labs(x = NULL,y = NULL,caption = "* MOVER 95% CI excludes 1") +
  theme_minimal(base_size = 18) +
  theme(panel.grid = element_blank(),
    axis.text.x = element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      size = 15
    ),
    axis.text.y = element_text(size = 15),
    legend.position = "right"
  )

print(p1)

ggsave(
  "MOVER_heatmap_ROR.pdf",
  plot = p1,
  width = 16,
  height = 16
)

