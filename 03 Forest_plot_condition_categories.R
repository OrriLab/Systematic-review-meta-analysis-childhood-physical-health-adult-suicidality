# Forest plot, disorder categories
library(ggplot2)
library(patchwork)

# ---- Settings ----
font   <- "sans"         # plain sans serif
pt     <- 7.5            # text size in points at final print size
txt    <- pt / .pt       # convert to ggplot mm units
fig_w  <- 7              # two-column width (in)
fig_h  <- 4.6
x_min  <- 0.05; x_max <- 20
col_pt <- "grey10"       # squares, diamond, CIs
col_pi <- "grey75"       # prediction intervals


# ---- Data ----
df <- read.csv("data_forest_condition_categories.csv", stringsAsFactors = FALSE, check.names = FALSE)
df$is_overall <- df$category == "Overall Random Effects"
df$category <- gsub("-", "\u00ad", df$category)
n <- sum(!df$is_overall)
df$y <- ifelse(df$is_overall, 0, (n:1) + 0.6)

f2  <- function(x) sprintf("%.2f", x)
rng <- function(lo, hi) paste0(f2(lo), "\u00ad", f2(hi))
p_num    <- suppressWarnings(as.numeric(sub("<", "", df$p)))
df$q_sig <- grepl("<", df$p) | p_num < 0.05
df$lab_k  <- df$k
df$lab_w  <- sprintf("%.1f", df$weight); df$lab_w[df$is_overall] <- "100"
df$lab_or <- paste0(f2(df$OR), " (", rng(df$LCI, df$UCI), ")")
df$lab_pi <- rng(df$LPI, df$UPI)
df$lab_q    <- paste0(sprintf("%.2f", df$Q), " (", df$df, ")")   # CHANGED: no trailing symbol
df$lab_star <- ifelse(df$q_sig, "*", "")                         # NEW: asterisk in its own column
df$lab_i2 <- sprintf("%.1f", df$i2)
df$face   <- ifelse(df$is_overall, "bold", "plain")
df$pi_lo  <- pmax(df$LPI, x_min)
df$pi_hi  <- pmin(df$UPI, x_max)
cats <- df[!df$is_overall, ]
ov   <- df[df$is_overall, ]

y_head <- n + 1.75
y_lims <- c(-0.7, n + 2.9)
rules  <- list(
  geom_hline(yintercept = y_head - 0.6, linewidth = 0.3),
  geom_hline(yintercept = 0.6, linewidth = 0.3),
  scale_y_continuous(limits = y_lims, expand = c(0, 0))
)
void <- theme_void(base_family = font) + theme(plot.margin = margin(0, 0, 0, 0))

# Text columns helper: one panel of right/left-aligned columns
text_panel <- function(cols) {
  long <- do.call(rbind, lapply(seq_len(nrow(cols)), function(i)
    data.frame(x = cols$x[i], hj = cols$hj[i], y = df$y,
               label = as.character(df[[cols$var[i]]]), face = df$face)))
  ggplot(long) + rules +
    geom_text(aes(x = x, y = y, label = label, fontface = face, hjust = hj),
              size = txt, family = font, lineheight = 0.9) +
    annotate("text", x = cols$x, y = y_head, label = cols$head, hjust = cols$hj,
             vjust = 0.5, fontface = "bold", size = txt, family = font, lineheight = 0.9) +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + void
}

# ---- Left: category, No. of effect sizes ----
p_left <- text_panel(data.frame(
  x = c(0, 0.97), hj = c(0, 1), var = c("category", "lab_k"),
  head = c("Category", "No. of\neffect sizes")))

# ---- Middle: forest ----
arrow_rows <- cats[cats$UPI > x_max, ]
p_mid <- ggplot(df) + rules +
  geom_vline(xintercept = 1, linewidth = 0.3, colour = "grey40", linetype = "dashed") +
  geom_segment(aes(x = pi_lo, xend = pi_hi, y = y, yend = y),
               colour = col_pi, linewidth = 1.6) +
  geom_segment(data = arrow_rows, aes(x = x_max * 0.55, xend = x_max, y = y, yend = y),
               colour = "grey45", linewidth = 0.4,
               arrow = arrow(length = unit(1.4, "mm"), type = "closed")) +
  geom_segment(data = cats, aes(x = LCI, xend = UCI, y = y, yend = y),
               colour = col_pt, linewidth = 0.35) +
  geom_point(data = cats, aes(x = OR, y = y, size = weight), shape = 15, colour = col_pt) +
  geom_polygon(data = data.frame(x = c(ov$LCI, ov$OR, ov$UCI, ov$OR),
                                 y = c(0, 0.3, 0, -0.3)),
               aes(x = x, y = y), fill = col_pt) +
  scale_size_continuous(range = c(0.8, 2.6), guide = "none") +
  scale_x_log10(limits = c(x_min, x_max), breaks = c(0.1, 0.5, 1, 2, 5, 20),
                labels = c("0.1", "0.5", "1", "2", "5", "20"),
                expand = c(0, 0)) +
  labs(x = "Odds ratio (95% CI)", y = NULL) +
  theme_classic(base_size = pt, base_family = font) +
  theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(),
        axis.text.y = element_blank(), axis.line.x = element_line(linewidth = 0.3),
        axis.ticks.x = element_line(linewidth = 0.3),
        axis.text.x = element_text(colour = "black", size = pt),
        axis.title.x = element_text(size = pt),
        plot.margin = margin(0, 4, 0, 4))

# ---- Right: statistics ----
p_right <- text_panel(data.frame(                                   
  x  = c(0.12, 0.41, 0.61, 0.85, 0.853, 1.00), hj = c(1, 1, 1, 1, 0, 1),
  var = c("lab_w", "lab_or", "lab_pi", "lab_q", "lab_star", "lab_i2"),
  head = c("Weight,\n%", "OR (95% CI)", "95% PI", "Q (df)", "", "I\u00b2, %")))

# ---- Combine ----
p <- p_left + p_mid + p_right +
  plot_layout(widths = c(2.1, 2.2, 4.0)) +
  plot_annotation(tag_levels = list(c("", "", "")),
                  theme = theme(plot.margin = margin(4, 4, 4, 4))) &
  theme(plot.tag = element_text(face = "bold", size = 10, family = font),
        plot.tag.position = c(0, 1))
p
ggsave("Figure_2_forest_condition_categories.pdf", p, width = fig_w, height = fig_h,
       device = pdf, useDingbats = FALSE, encoding = "WinAnsi.enc")