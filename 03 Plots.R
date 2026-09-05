#### OVERALL PH CATS X ALL SUI (UNADJUSTED) - FIGURE 2 (A) ####
categories <- c("Asthma","Brain","Cancer","Congenital","Diabetes","HIV",
                "Hormonal","Inflammatory","Injury","Neurological",
                "Pain","Skin","Sleep","Weight","Other","Conditions")

results <- data.frame(
  category = categories,
  yi = NA,
  vi = NA,
  ci.lb = NA,
  ci.ub = NA,
  k = NA
)

results$label <- results$category

results$label <- recode(results$label,
                        "Asthma" = "Asthma",
                        "Brain"= "Brain injuries",
                        "Cancer" = "Cancer",
                        "Congenital" = "Congenital disorders",
                        "Diabetes" = "Diabetes",
                        "HIV" = "HIV",
                        "Hormonal" = "Hormonal disorders",
                        "Inflammatory"= "Inflammatory conditions",
                        "Injury" = "Injuries",
                        "Neurological" = "Neurological conditions",
                        "Pain" = "Pain-related conditions",
                        "Skin" = "Skin conditions",
                        "Sleep" = "Sleep conditions",
                        "Weight" = "Weight-related conditions",
                        "Other" = "Other conditions",
                        "Conditions" = "Conditions (in general)")

for (i in seq_along(categories)) {
  
  dat <- subset(dat_unadj_allsui, category == categories[i])
  
  if (nrow(dat) == 0) next
  
  mod <- try(
    rma.mv(yi, vi, random = ~1 | study/row, data = dat),
    silent = TRUE
  )
  
  if (inherits(mod, "try-error")) {
    mod <- rma.uni(yi, vi, data = dat)
  }
  
  results$yi[i]    <- mod$b[1]
  results$ci.lb[i] <- mod$ci.lb
  results$ci.ub[i] <- mod$ci.ub
  results$vi[i]    <- mod$se^2
  results$k[i]     <- nrow(dat)
}

# Remove empty categories
results <- results[!is.na(results$yi), ]

labels <- paste0(
  results$label,
  " (k = ", results$k, ")"
)

#pdf("category_summary_forest.pdf", width = 9, height = 11)
png("category_summary_forest.png",
    width = 2700,
    height = 3300,
    res = 300)   

par(mar = c(4, 6, 2, 4))
lxlim <- -3.5
uxlim <- 4.5

forest(
  results$yi,
  sei = sqrt(results$vi),
  xlim = c(lxlim, uxlim),
  at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  ylim = c(-2, nrow(results) + 2),
  atransf = exp,
  refline = 0,
  slab = labels,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  psize = 1.2
)

usr <- par("usr")
n <- nrow(results)

# Top horizontal line
top_row <- nrow(results) + 0.5
segments(usr[1], top_row, usr[2], top_row)

# Column headers
text(lxlim, top_row + 0.3, "(A) Category",
     pos = 4, font = 2, cex = 1.2)

text(uxlim, top_row + 0.3, "Odds Ratio [95% CI]",
     pos = 2, font = 2, cex = 0.9)

for (i in seq_len(n)) {
  text(
    usr[2],
    n - i + 1,
    sprintf("%.2f [%.2f, %.2f]",
            exp(results$yi[i]),
            exp(results$ci.lb[i]),
            exp(results$ci.ub[i])),
    pos = 2,
    cex = 0.8
  )
}

segments(usr[1], 0.5, usr[2], 0.5)

addpoly(
  res_all_un,
  row = 0,
  atransf = exp,
  cex = 1,
  mlab = ""
)

text(
  lxlim,
  0,
  paste0("Overall Random Effects (k = ", res_all_un$k, ")"),
  pos = 4,
  font = 2,  
  cex = 0.9
)

text(
  uxlim, 0,
  sprintf("%.2f [%.2f, %.2f]",
          exp(res_all_un$b),
          exp(res_all_un$ci.lb),
          exp(res_all_un$ci.ub)),
  pos = 2,
  cex = 0.9,
  font = 2
)

axis(
  1,
  at = log(c(0.25, 0.5, 1, 1.5, 2, 3, 5, 10, 15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8,
  line = 0
)

dev.off()
#### OVERALL PH CATS X ALL SUI (ADJUSTED) - SUPP FIGURE 1 (A) ####
categories <- c("Asthma","Brain","Cancer","Congenital","HIV",
                "Hormonal","Inflammatory","Injury","Neurological",
                "Pain","Skin","Sleep","Weight","Other","Conditions")

results <- data.frame(
  category = categories,
  yi = NA,
  vi = NA,
  ci.lb = NA,
  ci.ub = NA,
  k = NA
)

results$label <- results$category

results$label <- recode(results$label,
                        "Asthma" = "Asthma",
                        "Brain"= "Brain injuries",
                        "Cancer" = "Cancer",
                        "Congenital" = "Congenital disorders",
                        "HIV" = "HIV",
                        "Hormonal" = "Hormonal disorders",
                        "Inflammatory"= "Inflammatory conditions",
                        "Injury" = "Injuries",
                        "Neurological" = "Neurological conditions",
                        "Pain" = "Pain-related conditions",
                        "Skin" = "Skin conditions",
                        "Sleep" = "Sleep conditions",
                        "Weight" = "Weight-related conditions",
                        "Other" = "Other conditions",
                        "Conditions" = "Conditions (in general)")

for (i in seq_along(categories)) {
  
  dat <- subset(dat_adj_allsui, category == categories[i])
  
  if (nrow(dat) == 0) next
  
  mod <- try(
    rma.mv(yi, vi, random = ~1 | study/row, data = dat),
    silent = TRUE
  )
  
  if (inherits(mod, "try-error")) {
    mod <- rma.uni(yi, vi, data = dat)
  }
  
  results$yi[i]    <- mod$b[1]
  results$ci.lb[i] <- mod$ci.lb
  results$ci.ub[i] <- mod$ci.ub
  results$vi[i]    <- mod$se^2
  results$k[i]     <- nrow(dat)
}

# Remove empty categories
results <- results[!is.na(results$yi), ]

labels <- paste0(
  results$label,
  " (k = ", results$k, ")"
)

#pdf("category_summary_forest_adj.pdf", width = 9, height = 11)
png("category_summary_forest_adj.png",
    width = 2700,
    height = 3300,
    res = 300)   

par(mar = c(4, 6, 2, 4))
lxlim <- -3.5
uxlim <- 4.5

forest(
  results$yi,
  sei = sqrt(results$vi),
  xlim = c(lxlim, uxlim),
  at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  ylim = c(-2, nrow(results) + 2),
  atransf = exp,
  refline = 0,
  slab = labels,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  psize = 1.2
)

usr <- par("usr")
n <- nrow(results)

# Top horizontal line
top_row <- nrow(results) + 0.5
segments(usr[1], top_row, usr[2], top_row)

# Column headers
text(lxlim, top_row + 0.3, "(A) Category",
     pos = 4, font = 2, cex = 1.2)

text(uxlim, top_row + 0.3, "Adjusted Odds Ratio [95% CI]",
     pos = 2, font = 2, cex = 0.9)

for (i in seq_len(n)) {
  text(
    usr[2],
    n - i + 1,
    sprintf("%.2f [%.2f, %.2f]",
            exp(results$yi[i]),
            exp(results$ci.lb[i]),
            exp(results$ci.ub[i])),
    pos = 2,
    cex = 0.8
  )
}

segments(usr[1], 0.5, usr[2], 0.5)

addpoly(
  res_all_ad,
  row = 0,
  atransf = exp,
  cex = 1,
  mlab = ""
)

text(
  lxlim,
  0,
  paste0("Overall Random Effects (k = ", res_all_ad$k, ")"),
  pos = 4,
  font = 2,   
  cex = 0.9
)

text(
  uxlim, 0,
  sprintf("%.2f [%.2f, %.2f]",
          exp(res_all_ad$b),
          exp(res_all_ad$ci.lb),
          exp(res_all_ad$ci.ub)),
  pos = 2,
  cex = 0.9,
  font = 2
)

axis(
  1,
  at = log(c(0.25, 0.5, 1, 1.5, 2, 3, 5, 10, 15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8,
  line = 0
)

dev.off()
#### OVERALL PH X SUI CATS (UNADJUSTED) - FIGURE 2 (B) ####
outcomes <- c("Ideation","Self-harm","Attempt","Mortality","Other")

results <- data.frame(
  outcome = outcomes,
  yi = NA,
  vi = NA,
  ci.lb = NA,
  ci.ub = NA,
  k = NA
)

results$label <- results$outcome

results$label <- recode(results$label,
                        "Ideation" = "Suicidal ideation",
                        "Self-harm"= "Self-harm",
                        "Attempt" = "Suicide attempt",
                        "Mortality" = "Suicide mortality",
                        "Other" = "Other suicidality")

for (i in seq_along(outcomes)) {
  
  dat <- subset(dat_unadj_suicats, outcome == outcomes[i])
  
  if (nrow(dat) == 0) next
  
  mod <- try(
    rma.mv(yi, vi, random = ~1 | study/row, data = dat),
    silent = TRUE
  )
  
  if (inherits(mod, "try-error")) {
    mod <- rma.uni(yi, vi, data = dat)
  }
  
  results$yi[i]    <- mod$b[1]
  results$ci.lb[i] <- mod$ci.lb
  results$ci.ub[i] <- mod$ci.ub
  results$vi[i]    <- mod$se^2
  results$k[i]     <- nrow(dat)
}

# Remove empty categories
results <- results[!is.na(results$yi), ]

labels <- paste0(
  results$label,
  " (k = ", results$k, ")"
)

#pdf("outcome_summary_forest.pdf", width = 9, height = 5)
png("outcome_summary_forest.png",
    width = 2700,
    height = 1500,
    res = 300)   

par(mar = c(4, 6, 2, 4))
lxlim <- -3.5
uxlim <- 4.5

forest(
  results$yi,
  sei = sqrt(results$vi),
  xlim = c(lxlim, uxlim),
  at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  ylim = c(-2, nrow(results) + 2),
  atransf = exp,
  refline = 0,
  slab = labels,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  psize = 1.2
)

usr <- par("usr")
n <- nrow(results)

# Top horizontal line
top_row <- nrow(results) + 0.5
segments(usr[1], top_row, usr[2], top_row)

# Column headers
text(lxlim, top_row + 0.3, "(B) Outcome",
     pos = 4, font = 2, cex = 1.2)

text(uxlim, top_row + 0.3, "Odds Ratio [95% CI]",
     pos = 2, font = 2, cex = 0.9)

for (i in seq_len(n)) {
  text(
    usr[2],
    n - i + 1,
    sprintf("%.2f [%.2f, %.2f]",
            exp(results$yi[i]),
            exp(results$ci.lb[i]),
            exp(results$ci.ub[i])),
    pos = 2,
    cex = 0.8
  )
}

segments(usr[1], 0.5, usr[2], 0.5)

addpoly(
  res_cat_un,
  row = 0,
  atransf = exp,
  cex = 1,
  mlab = ""
)

text(
  lxlim,
  0,
  paste0("Overall Random Effects (k = ", res_cat_un$k, ")"),
  pos = 4,
  font = 2,   
  cex = 0.9
)

text(
  uxlim, 0,
  sprintf("%.2f [%.2f, %.2f]",
          exp(res_cat_un$b),
          exp(res_cat_un$ci.lb),
          exp(res_cat_un$ci.ub)),
  pos = 2,
  cex = 0.9,
  font = 2
)

axis(
  1,
  at = log(c(0.25, 0.5, 1, 1.5, 2, 3, 5, 10, 15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8,
  line = 0
)

dev.off()
#### OVERALL PH X SUI CATS (ADJUSTED) - SUPP FIGURE 1 (B) ####
outcomes <- c("Ideation","Self-harm","Attempt","Mortality","Other")

results <- data.frame(
  outcome = outcomes,
  yi = NA,
  vi = NA,
  ci.lb = NA,
  ci.ub = NA,
  k = NA
)

results$label <- results$outcome

results$label <- recode(results$label,
                        "Ideation" = "Suicidal ideation",
                        "Self-harm"= "Self-harm",
                        "Attempt" = "Suicide attempt",
                        "Mortality" = "Suicide mortality",
                        "Other" = "Other suicidality")

for (i in seq_along(outcomes)) {
  
  dat <- subset(dat_adj_suicat, outcome == outcomes[i])
  
  if (nrow(dat) == 0) next
  
  mod <- try(
    rma.mv(yi, vi, random = ~1 | study/row, data = dat),
    silent = TRUE
  )
  
  if (inherits(mod, "try-error")) {
    mod <- rma.uni(yi, vi, data = dat)
  }
  
  results$yi[i]    <- mod$b[1]
  results$ci.lb[i] <- mod$ci.lb
  results$ci.ub[i] <- mod$ci.ub
  results$vi[i]    <- mod$se^2
  results$k[i]     <- nrow(dat)
}

# Remove empty categories
results <- results[!is.na(results$yi), ]

labels <- paste0(
  results$label,
  " (k = ", results$k, ")"
)

# pdf("outcome_summary_forest_adj.pdf", width = 9, height = 5)
png("outcome_summary_forest_adj.png",
    width = 2700,
    height = 1500,
    res = 300)   

par(mar = c(4, 6, 2, 4))
lxlim <- -3.5
uxlim <- 4.5

forest(
  results$yi,
  sei = sqrt(results$vi),
  xlim = c(lxlim, uxlim),
  at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  ylim = c(-2, nrow(results) + 2),
  atransf = exp,
  refline = 0,
  slab = labels,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  psize = 1.2
)

usr <- par("usr")
n <- nrow(results)

# Top horizontal line
top_row <- nrow(results) + 0.5
segments(usr[1], top_row, usr[2], top_row)

# Column headers
text(lxlim, top_row + 0.3, "(B) Outcome",
     pos = 4, font = 2, cex = 1.2)

text(uxlim, top_row + 0.3, "Adjusted Odds Ratio [95% CI]",
     pos = 2, font = 2, cex = 0.9)

for (i in seq_len(n)) {
  text(
    usr[2],
    n - i + 1,
    sprintf("%.2f [%.2f, %.2f]",
            exp(results$yi[i]),
            exp(results$ci.lb[i]),
            exp(results$ci.ub[i])),
    pos = 2,
    cex = 0.8
  )
}

segments(usr[1], 0.5, usr[2], 0.5)

addpoly(
  res_cat_ad,
  row = 0,
  atransf = exp,
  cex = 1,
  mlab = ""
)

text(
  lxlim,
  0,
  paste0("Overall Random Effects (k = ", res_cat_ad$k, ")"),
  pos = 4,
  font = 2,   
  cex = 0.9
)

text(
  uxlim, 0,
  sprintf("%.2f [%.2f, %.2f]",
          exp(res_cat_ad$b),
          exp(res_cat_ad$ci.lb),
          exp(res_cat_ad$ci.ub)),
  pos = 2,
  cex = 0.9,
  font = 2
)

axis(
  1,
  at = log(c(0.25, 0.5, 1, 1.5, 2, 3, 5, 10, 15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8,
  line = 0
)

dev.off()
#### PH CATS x ALL SUI (UNADJUSTED) - FIGURE 3 (PNG) ####
get_total_height <- function(categories) {
  heights <- sapply(categories, function(name) {
    dat <- subset(dat_unadj_allsui, category == name)
    
    exp_list <- split(dat, dat$exposure)
    exp_names <- names(exp_list)
    
    if (length(exp_names) > 1) {
      total_rows <- 0
      for (exp in exp_names) {
        k <- sum(dat$exposure == exp)
        total_rows <- total_rows + 1 + k + 1
      }
      total_rows + 2
    } else {
      nrow(dat) + 2
    }
  })
  
  ncol <- 2
  nrow_layout <- ceiling(length(categories) / ncol)
  col_ids <- rep(1:ncol, each = nrow_layout)[1:length(categories)]
  col_heights <- split(heights, col_ids)
  
  max(sapply(col_heights, sum))
}

h1 <- get_total_height(cat_groups$part1)
h2 <- get_total_height(cat_groups$part2)

max_height <- max(h1, h2)

make_plot <- function(categories, file_name, total_height_override = NULL) {
  
  heights <- sapply(categories, function(name) {
    dat <- subset(dat_unadj_allsui, category == name)
    
    exp_list <- split(dat, dat$exposure)
    exp_names <- names(exp_list)
    
    if (length(exp_names) > 1) {
      total_rows <- 0
      for (exp in exp_names) {
        k <- sum(dat$exposure == exp)
        total_rows <- total_rows + 1 + k + 1
      }
      total_rows + 2
    } else {
      nrow(dat) + 2
    }
  })
  
  ncol <- 2
  n <- length(categories)
  nrow_layout <- ceiling(n / ncol)
  
  col_ids <- rep(1:ncol, each = nrow_layout)[1:n]
  col_heights <- split(heights, col_ids)
  col_cumsum <- lapply(col_heights, function(h) cumsum(c(0, h)))
  
  total_height <- if (is.null(total_height_override)) {
    max(sapply(col_heights, sum))
  } else {
    total_height_override
  }
  
  row_height <- 0.25
  
  dpi <- 400
  png(file_name,
      width  = 13 * dpi,
      height = total_height * row_height * dpi,
      res = dpi)
  
  first_plot_done <- FALSE
  
  for (i in seq_along(categories)) {
    
    name <- categories[i]
    dat  <- subset(dat_unadj_allsui, category == name)
    
    dat$yi <- as.numeric(dat$yi)
    dat$vi <- as.numeric(dat$vi)
    
    if (nrow(dat) == 0) next
    
    row <- ((i - 1) %% nrow_layout) + 1
    col <- ceiling(i / nrow_layout)
    
    col_width <- 1 / ncol
    x1 <- (col - 1) * col_width
    x2 <- col * col_width
    
    y_positions <- col_cumsum[[col]]
    if (row == length(y_positions)) next
    
    y1 <- y_positions[row] / total_height
    y2 <- y_positions[row + 1] / total_height
    
    if (is.na(y1) || is.na(y2) || y2 <= y1) next
    
    par(fig = c(x1, x2, 1 - y2, 1 - y1), new = first_plot_done)
    
    exp_list  <- split(dat, dat$exposure)
    exp_names <- names(exp_list)
    has_subgroups <- length(exp_names) > 1
    
    model <- try(rma.mv(yi, vi, random = ~1 | study/row, data = dat), silent = TRUE)
    if (inherits(model, "try-error")) model <- rma.uni(yi, vi, data = dat)
    
    dat_ordered <- data.frame()
    rows <- c()
    header_rows <- c()
    
    current_row <- 0
    text_cex <- 0.7
    
    # ===== BUILD ROW STRUCTURE =====
    if (!has_subgroups) {
      
      k <- nrow(dat)
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      dat_ordered <- dat
      current_row <- current_row + 1
      
    } else {
      
      for (exp in exp_names) {
        
        d <- exp_list[[exp]]
        k <- nrow(d)
        
        if (k > 0) {
          
          current_row <- current_row + 1
          header_rows <- c(header_rows, current_row)
          
          for (j in seq_len(k)) {
            current_row <- current_row + 1
            rows <- c(rows, current_row)
          }
          
          # ✅ spacing fix (prevents overlap)
          if (k >= 2) {
            current_row <- current_row + 1
          }
          
          dat_ordered <- rbind(dat_ordered, d)
        }
      }
    }
    
    if (length(rows) == 0) next
    
    n_total <- current_row
    rows_rev   <- n_total - rows + 1
    header_rev <- n_total - header_rows + 1
    
    lowest_row <- min(rows_rev)
    
    y_max  <- max(c(rows_rev, header_rev))
    y_line <- y_max + 0.7
    
    lxlim <- -3.5
    uxlim <- 4.5
    
    par(mar = c(1, 2.5, 1, 2.5))
    
    forest(
      dat_ordered$yi,
      dat_ordered$vi,
      xlim = c(lxlim, uxlim),
      at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
      ylim = c(-2, y_line + 1.5),
      atransf = exp,
      refline = 0,
      rows = rows_rev,
      slab = dat_ordered$study,
      annotate = FALSE,
      header = FALSE,
      xaxt = "n",
      alim = c(log(0.25), log(15)),
      top = 0,
      xlab = "",
      cex = text_cex
    )
    
    first_plot_done <- TRUE
    
    if (row == length(col_heights[[col]])) {
      axis(1,
           at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
           labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
           cex.axis = text_cex)
    }
    
    usr <- par("usr")
    par(xpd = NA)
    segments(usr[1], y_line, usr[2], y_line)
    
    # ===== STUDY TEXT =====
    for (j in seq_len(nrow(dat_ordered))) {
      
      est <- exp(dat_ordered$yi[j])
      se  <- sqrt(dat_ordered$vi[j])
      
      text(uxlim, rows_rev[j],
           sprintf("%.2f [%.2f, %.2f]",
                   est,
                   exp(dat_ordered$yi[j] - 1.96 * se),
                   exp(dat_ordered$yi[j] + 1.96 * se)),
           pos = 2, cex = text_cex)
    }
    
    # ===== SUBGROUPS =====
    if (has_subgroups) {
      
      for (j in seq_along(exp_names)) {
        
        d <- exp_list[[exp_names[j]]]
        k <- nrow(d)
        
        if (k > 0) {
          
          r_header  <- header_rev[j]
          r_studies <- r_header - seq_len(k)
          r_re      <- min(r_studies) - 1
          
          text(lxlim, r_header, exp_names[j],
               pos = 4, font = 2, cex = text_cex)
          
          if (k >= 2) {
            
            mod <- try(rma.mv(yi, vi, random = ~1 | study/row, data = d), silent = TRUE)
            if (inherits(mod, "try-error")) mod <- rma.uni(yi, vi, data = d)
            
            if (!inherits(mod, "try-error")) {
              
              lowest_row <- min(lowest_row, r_re)
              
              addpoly(mod, row = r_re, atransf = exp, efac = 1.4, mlab = "")
              
              text(lxlim, r_re,
                   paste0("Random Effects (k = ", k, ")"),
                   pos = 4, cex = text_cex)
              
              text(uxlim, r_re,
                   sprintf("%.2f [%.2f, %.2f]",
                           exp(mod$b), exp(mod$ci.lb), exp(mod$ci.ub)),
                   pos = 2, cex = text_cex)
            }
          }
        }
      }
    }
    
    re_row_final <- lowest_row - 1
    
    segments(usr[1], re_row_final + 0.5,
             usr[2], re_row_final + 0.5)
    
    addpoly(model, row = re_row_final, atransf = exp, efac = 1.5, mlab = "")
    
    text(lxlim, re_row_final,
         paste0("Random Effects (k = ", nrow(dat_ordered), ")"),
         pos = 4, font = 2, cex = text_cex)
    
    text(uxlim, re_row_final,
         sprintf("%.2f [%.2f, %.2f]",
                 exp(model$b), exp(model$ci.lb), exp(model$ci.ub)),
         pos = 2, font = 2, cex = text_cex)
    
    text(lxlim, y_line + 0.5, name,
         pos = 4, font = 2, cex = text_cex * 1.2)
    
    text(uxlim, y_line + 0.5, "Odds Ratio [95% CI]",
         pos = 2, font = 2, cex = text_cex)
    
    par(xpd = FALSE)
  }
  
  dev.off()
}

categories_all <- c(
  "Asthma","Brain","Cancer","Hormonal","Neurological","Pain","Skin","Other","Injury",
  "HIV","Congenital","Diabetes","Sleep","Inflammatory","Weight","Conditions"
)

cat_groups <- list(
  part1 = categories_all[1:9],
  part2 = categories_all[10:16]
)
make_plot(cat_groups$part1, "Figure3_part1.png", max_height)
make_plot(cat_groups$part2, "Figure3_part2.png", max_height)
#### NEW FIGURE 3 FOR CONDITIONS LIKE ASHTMA W NO SUBHEADINGS ####
library(metafor)

condition <- "Asthma"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

dat <- subset(
  dat_unadj_allsui,
  category == condition
)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(
    yi,
    vi,
    data = dat
  )
}

k <- nrow(dat)

rows <- seq_len(k)

rows_rev <- k:1

pooled_row <- 0

header_row <- k + 1.5

top_line <- k + 1

bottom_line <- - 0.8

row_height <- 0.32

top_padding <- 1.5

bottom_padding <- 1.5

plot_height <- (k + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest.png"),
  width = 6.25 * 400,
  height = plot_height * 400,
  res = 400
)

par(
  mar = c(4, 6, 2, 4),
  xpd = NA
)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat$yi,
  dat$vi,
  xlim = c(lxlim, uxlim),
  alim = c(log(0.25), log(15)),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  ylim = c(-1.5, header_row + 1.5), # first adjusts bottom padding, second adjusts top padding
  slab = dat$study,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  xlab = "",
  cex = 0.75,
  efac = 0.6,
  top = -1
)

usr <- par("usr")

segments(
  usr[1],
  top_line,
  usr[2],
  top_line
)

text(
  lxlim,
  header_row,
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  header_row,
  "Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)

for (j in seq_len(k)) {
  
  se <- sqrt(dat$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      exp(dat$yi[j]),
      exp(dat$yi[j] - 1.96*se),
      exp(dat$yi[j] + 1.96*se)
    ),
    pos = 2,
    cex = 0.75
  )
}

segments(
  usr[1],
  pooled_row + 0.5,
  usr[2],
  pooled_row + 0.5
)

addpoly(
  model,
  row = pooled_row,
  atransf = exp,
  efac = 0.6,
  mlab = ""
)

text(
  lxlim,
  pooled_row,
  paste0(
    "Random Effects (k = ",
    k,
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.75
)

text(
  uxlim,
  pooled_row,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.75
)

axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

dev.off()
#### NEW FIGURE 3 (SLEEP LIKE CATEGORIES W SUBHEADINGS) ####
library(metafor)

condition <- "Congenital"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

dat <- subset(dat_unadj_allsui, category == condition)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(yi, vi, data = dat)
}

exp_list <- split(dat, dat$exposure)
exp_names <- names(exp_list)

has_subgroups <- length(exp_names) > 1

dat_ordered <- data.frame()
rows <- c()
header_rows <- c()

current_row <- 0

if (!has_subgroups) {
  
  k <- nrow(dat)
  
  for (j in seq_len(k)) {
    current_row <- current_row + 1
    rows <- c(rows, current_row)
  }
  
  dat_ordered <- dat
  
} else {
  
  for (exp in exp_names) {
    
    d <- exp_list[[exp]]
    k <- nrow(d)
    
    if (k > 0) {
      
      current_row <- current_row + 1
      header_rows <- c(header_rows, current_row)
      
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      # only add spacing if a random-effects summary exists
      if (k >= 2) {
        current_row <- current_row + 1
      }
      
      dat_ordered <- rbind(dat_ordered, d)
    }
  }
}

n_total <- current_row

rows_rev <- n_total - rows + 1
header_rev <- n_total - header_rows + 1

lowest_row <- min(rows_rev)

y_max <- max(c(rows_rev, header_rev))
y_line <- y_max + 0.5

row_height <- 0.25 # change row height for spacing (maybe .28)
#plot_height <- (y_max + 4) * row_height 
top_padding <- 2
bottom_padding <- 2
row_height <- 0.28

plot_height <- (y_max + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest.png"),
  width = 6.25 * 400, # width for two cols
  height = plot_height * 400,
  res = 400
)

par(mar = c(4, 6, 2, 4),
    xpd = NA)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat_ordered$yi,
  dat_ordered$vi,
  xlim = c(lxlim, uxlim),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  # ylim = c(-2, y_line + 1.5),
  ylim = c(-bottom_padding, y_line + top_padding),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  slab = dat_ordered$study,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  clim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  cex = 0.75, 
  efac = 0.3 #confidence bars
)

usr <- par("usr")
par(xpd = NA)

segments(
  usr[1],
  y_line,
  usr[2],
  y_line
)

text(
  lxlim,
  y_line + 0.3, # heading spacing
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  y_line + 0.3, # heading spacing
  "Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)

for (j in seq_len(nrow(dat_ordered))) {
  
  est <- exp(dat_ordered$yi[j])
  se <- sqrt(dat_ordered$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      est,
      exp(dat_ordered$yi[j] - 1.96 * se),
      exp(dat_ordered$yi[j] + 1.96 * se)
    ),
    pos = 2,
    cex = 0.75
  )
}

if (has_subgroups) {
  
  for (j in seq_along(exp_names)) {
    
    d <- exp_list[[exp_names[j]]]
    k <- nrow(d)
    
    if (k > 0) {
      
      r_header <- header_rev[j]
      r_studies <- r_header - seq_len(k)
      r_re <- min(r_studies) - 1
      
      text(
        lxlim,
        r_header,
        exp_names[j],
        pos = 4,
        font = 2,
        cex = 0.75
      )
      
      if (k >= 2) {
        
        mod <- try(
          rma.mv(
            yi,
            vi,
            random = ~1 | study/row,
            data = d
          ),
          silent = TRUE
        )
        
        if (inherits(mod, "try-error")) {
          mod <- rma.uni(yi, vi, data = d)
        }
        
        addpoly(
          mod,
          row = r_re,
          atransf = exp,
          efac = 0.4, # diamond size
          mlab = ""
        )
        
        text(
          lxlim,
          r_re,
          paste0("Random Effects (k = ", k, ")"),
          pos = 4,
          cex = 0.75
        )
        
        text(
          uxlim,
          r_re,
          sprintf(
            "%.2f [%.2f, %.2f]",
            exp(mod$b),
            exp(mod$ci.lb),
            exp(mod$ci.ub)
          ),
          pos = 2,
          cex = 0.75
        )
      }
    }
  }
}

re_row_final <- lowest_row - 0.8

segments(
  usr[1],
  re_row_final + 0.5,
  usr[2],
  re_row_final + 0.5
)

addpoly(
  model,
  row = re_row_final,
  atransf = exp,
  efac = 0.3, # diamond size
  mlab = ""
)

text(
  lxlim,
  re_row_final,
  paste0(
    "Random Effects (k = ",
    nrow(dat_ordered),
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.8
)

text(
  uxlim,
  re_row_final,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.8
)

axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

par(xpd = FALSE)

dev.off()


#### NEW FIGURE 3 (PAIN, WEIGHT, CONDITIONS) ####
library(metafor)

condition <- "Conditions"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

dat <- subset(dat_unadj_allsui, category == condition)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(yi, vi, data = dat)
}

exp_list <- split(dat, dat$exposure)
exp_names <- names(exp_list)

has_subgroups <- length(exp_names) > 1

dat_ordered <- data.frame()
rows <- c()
header_rows <- c()

current_row <- 0

if (!has_subgroups) {
  
  k <- nrow(dat)
  
  for (j in seq_len(k)) {
    current_row <- current_row + 1
    rows <- c(rows, current_row)
  }
  
  dat_ordered <- dat
  
} else {
  
  for (exp in exp_names) {
    
    d <- exp_list[[exp]]
    k <- nrow(d)
    
    if (k > 0) {
      
      current_row <- current_row + 1
      header_rows <- c(header_rows, current_row)
      
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      # only add spacing if a random-effects summary exists
      if (k >= 2) {
        current_row <- current_row + 1
      }
      
      dat_ordered <- rbind(dat_ordered, d)
    }
  }
}

n_total <- current_row

rows_rev <- n_total - rows + 1
header_rev <- n_total - header_rows + 1

# Track lowest occupied row including subgroup summaries
lowest_row <- min(rows_rev)

if (has_subgroups) {
  lowest_row <- min(
    lowest_row,
    sapply(seq_along(exp_names), function(j) {
      
      d <- exp_list[[exp_names[j]]]
      k <- nrow(d)
      
      if (k >= 2) {
        r_header <- header_rev[j]
        r_studies <- r_header - seq_len(k)
        min(r_studies) - 1
      } else {
        Inf
      }
    })
  )
}
y_max <- max(c(rows_rev, header_rev))
y_line <- y_max + 0.5

row_height <- 0.25 # change row height for spacing (maybe .28)
#plot_height <- (y_max + 4) * row_height 
top_padding <- 2
bottom_padding <- 2.5
row_height <- 0.28

plot_height <- (y_max + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest.png"),
  width = 6.25 * 400, # width for two cols
  height = plot_height * 400,
  res = 400
)

par(mar = c(4, 6, 2, 4),
    xpd = NA)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat_ordered$yi,
  dat_ordered$vi,
  xlim = c(lxlim, uxlim),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  # ylim = c(-2, y_line + 1.5),
  ylim = c(-bottom_padding, y_line + top_padding),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  slab = dat_ordered$study,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  clim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  cex = 0.75, 
  efac = 0.3 #confidence bars
)

usr <- par("usr")
par(xpd = NA)

segments(
  usr[1],
  y_line,
  usr[2],
  y_line
)

text(
  lxlim,
  y_line + 0.3, # heading spacing
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  y_line + 0.3, # heading spacing
  "Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)

for (j in seq_len(nrow(dat_ordered))) {
  
  est <- exp(dat_ordered$yi[j])
  se <- sqrt(dat_ordered$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      est,
      exp(dat_ordered$yi[j] - 1.96 * se),
      exp(dat_ordered$yi[j] + 1.96 * se)
    ),
    pos = 2,
    cex = 0.75
  )
}

if (has_subgroups) {
  
  for (j in seq_along(exp_names)) {
    
    d <- exp_list[[exp_names[j]]]
    k <- nrow(d)
    
    if (k > 0) {
      
      r_header <- header_rev[j]
      r_studies <- r_header - seq_len(k)
      r_re <- min(r_studies) - 1
      
      text(
        lxlim,
        r_header,
        exp_names[j],
        pos = 4,
        font = 2,
        cex = 0.75
      )
      
      if (k >= 2) {
        
        mod <- try(
          rma.mv(
            yi,
            vi,
            random = ~1 | study/row,
            data = d
          ),
          silent = TRUE
        )
        
        if (inherits(mod, "try-error")) {
          mod <- rma.uni(yi, vi, data = d)
        }
        
        addpoly(
          mod,
          row = r_re,
          atransf = exp,
          efac = 0.4, # diamond size
          mlab = ""
        )
        
        text(
          lxlim,
          r_re,
          paste0("Random Effects (k = ", k, ")"),
          pos = 4,
          cex = 0.75
        )
        
        text(
          uxlim,
          r_re,
          sprintf(
            "%.2f [%.2f, %.2f]",
            exp(mod$b),
            exp(mod$ci.lb),
            exp(mod$ci.ub)
          ),
          pos = 2,
          cex = 0.75
        )
      }
    }
  }
}

# Overall random effects row placed safely below everything else
re_row_final <- lowest_row - 1.2

segments(
  usr[1],
  re_row_final + 0.5,
  usr[2],
  re_row_final + 0.5
)

addpoly(
  model,
  row = re_row_final,
  atransf = exp,
  efac = 0.3, # diamond size
  mlab = ""
)

text(
  lxlim,
  re_row_final,
  paste0(
    "Random Effects (k = ",
    nrow(dat_ordered),
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.8
)

text(
  uxlim,
  re_row_final,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.8
)

axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

par(xpd = FALSE)

dev.off()
#### PH CATS x ALL SUI (ADJUSTED) - SUPP FIGURE 2 (PNG) ####
get_total_height <- function(categories) {
  heights <- sapply(categories, function(name) {
    dat <- subset(dat_adj_allsui, category == name)
    
    exp_list <- split(dat, dat$exposure)
    exp_names <- names(exp_list)
    
    if (length(exp_names) > 1) {
      total_rows <- 0
      for (exp in exp_names) {
        k <- sum(dat$exposure == exp)
        total_rows <- total_rows + 1 + k + 1
      }
      total_rows + 2
    } else {
      nrow(dat) + 2
    }
  })
  
  ncol <- 2
  nrow_layout <- ceiling(length(categories) / ncol)
  col_ids <- rep(1:ncol, each = nrow_layout)[1:length(categories)]
  col_heights <- split(heights, col_ids)
  
  max(sapply(col_heights, sum))
}

h1 <- get_total_height(cat_groups$part1)
h2 <- get_total_height(cat_groups$part2)

max_height <- max(h1, h2)

make_plot <- function(categories, file_name, total_height_override = NULL) {
  
  heights <- sapply(categories, function(name) {
    dat <- subset(dat_adj_allsui, category == name)
    
    exp_list <- split(dat, dat$exposure)
    exp_names <- names(exp_list)
    
    if (length(exp_names) > 1) {
      total_rows <- 0
      for (exp in exp_names) {
        k <- sum(dat$exposure == exp)
        total_rows <- total_rows + 1 + k + 1
      }
      total_rows + 2
    } else {
      nrow(dat) + 2
    }
  })
  
  ncol <- 2
  n <- length(categories)
  nrow_layout <- ceiling(n / ncol)
  
  col_ids <- rep(1:ncol, each = nrow_layout)[1:n]
  col_heights <- split(heights, col_ids)
  col_cumsum <- lapply(col_heights, function(h) cumsum(c(0, h)))
  
  total_height <- if (is.null(total_height_override)) {
    max(sapply(col_heights, sum))
  } else {
    total_height_override
  }
  
  row_height <- 0.25
  
  dpi <- 400
  png(file_name,
      width  = 13 * dpi,
      height = total_height * row_height * dpi,
      res = dpi)
  
  first_plot_done <- FALSE
  
  for (i in seq_along(categories)) {
    
    name <- categories[i]
    dat  <- subset(dat_adj_allsui, category == name)
    
    dat$yi <- as.numeric(dat$yi)
    dat$vi <- as.numeric(dat$vi)
    
    if (nrow(dat) == 0) next
    
    row <- ((i - 1) %% nrow_layout) + 1
    col <- ceiling(i / nrow_layout)
    
    col_width <- 1 / ncol
    x1 <- (col - 1) * col_width
    x2 <- col * col_width
    
    y_positions <- col_cumsum[[col]]
    if (row == length(y_positions)) next
    
    y1 <- y_positions[row] / total_height
    y2 <- y_positions[row + 1] / total_height
    
    if (is.na(y1) || is.na(y2) || y2 <= y1) next
    
    par(fig = c(x1, x2, 1 - y2, 1 - y1), new = first_plot_done)
    
    exp_list  <- split(dat, dat$exposure)
    exp_names <- names(exp_list)
    has_subgroups <- length(exp_names) > 1
    
    model <- try(rma.mv(yi, vi, random = ~1 | study/row, data = dat), silent = TRUE)
    if (inherits(model, "try-error")) model <- rma.uni(yi, vi, data = dat)
    
    dat_ordered <- data.frame()
    rows <- c()
    header_rows <- c()
    
    current_row <- 0
    text_cex <- 0.7
    
    # ===== BUILD ROW STRUCTURE =====
    if (!has_subgroups) {
      
      k <- nrow(dat)
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      dat_ordered <- dat
      current_row <- current_row + 1
      
    } else {
      
      for (exp in exp_names) {
        
        d <- exp_list[[exp]]
        k <- nrow(d)
        
        if (k > 0) {
          
          current_row <- current_row + 1
          header_rows <- c(header_rows, current_row)
          
          for (j in seq_len(k)) {
            current_row <- current_row + 1
            rows <- c(rows, current_row)
          }
          
          # ✅ spacing fix (prevents overlap)
          if (k >= 2) {
            current_row <- current_row + 1
          }
          
          dat_ordered <- rbind(dat_ordered, d)
        }
      }
    }
    
    if (length(rows) == 0) next
    
    n_total <- current_row
    rows_rev   <- n_total - rows + 1
    header_rev <- n_total - header_rows + 1
    
    lowest_row <- min(rows_rev)
    
    y_max  <- max(c(rows_rev, header_rev))
    y_line <- y_max + 0.9 # manages top line space
    
    lxlim <- -3.5
    uxlim <- 4.5
    
    par(mar = c(1, 2.5, 1, 2.5))
    
    forest(
      dat_ordered$yi,
      dat_ordered$vi,
      xlim = c(lxlim, uxlim),
      at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
      ylim = c(-2, y_line + 1.5),
      atransf = exp,
      refline = 0,
      rows = rows_rev,
      slab = dat_ordered$study,
      annotate = FALSE,
      header = FALSE,
      xaxt = "n",
      alim = c(log(0.25), log(15)),
      top = 0,
      xlab = "",
      cex = text_cex
    )
    
    first_plot_done <- TRUE
    
    if (row == length(col_heights[[col]])) {
      axis(1,
           at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
           labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
           cex.axis = text_cex)
    }
    
    usr <- par("usr")
    par(xpd = NA)
    segments(usr[1], y_line, usr[2], y_line)
    
    # ===== STUDY TEXT =====
    for (j in seq_len(nrow(dat_ordered))) {
      
      est <- exp(dat_ordered$yi[j])
      se  <- sqrt(dat_ordered$vi[j])
      
      text(uxlim, rows_rev[j],
           sprintf("%.2f [%.2f, %.2f]",
                   est,
                   exp(dat_ordered$yi[j] - 1.96 * se),
                   exp(dat_ordered$yi[j] + 1.96 * se)),
           pos = 2, cex = text_cex)
    }
    
    # ===== SUBGROUPS =====
    if (has_subgroups) {
      
      for (j in seq_along(exp_names)) {
        
        d <- exp_list[[exp_names[j]]]
        k <- nrow(d)
        
        if (k > 0) {
          
          r_header  <- header_rev[j]
          r_studies <- r_header - seq_len(k)
          r_re      <- min(r_studies) - 1
          
          text(lxlim, r_header, exp_names[j],
               pos = 4, font = 2, cex = text_cex)
          
          if (k >= 2) {
            
            mod <- try(rma.mv(yi, vi, random = ~1 | study/row, data = d), silent = TRUE)
            if (inherits(mod, "try-error")) mod <- rma.uni(yi, vi, data = d)
            
            if (!inherits(mod, "try-error")) {
              
              lowest_row <- min(lowest_row, r_re)
              
              addpoly(mod, row = r_re, atransf = exp, efac = 1.4, mlab = "")
              
              text(lxlim, r_re,
                   paste0("Random Effects (k = ", k, ")"),
                   pos = 4, cex = text_cex)
              
              text(uxlim, r_re,
                   sprintf("%.2f [%.2f, %.2f]",
                           exp(mod$b), exp(mod$ci.lb), exp(mod$ci.ub)),
                   pos = 2, cex = text_cex)
            }
          }
        }
      }
    }
    
    re_row_final <- lowest_row - 1
    
    segments(usr[1], re_row_final + 0.6, # adjusts bottom line
             usr[2], re_row_final + 0.6)
    
    addpoly(model, row = re_row_final, atransf = exp, efac = 1.5, mlab = "")
    
    text(lxlim, re_row_final,
         paste0("Random Effects (k = ", nrow(dat_ordered), ")"),
         pos = 4, font = 2, cex = text_cex)
    
    text(uxlim, re_row_final,
         sprintf("%.2f [%.2f, %.2f]",
                 exp(model$b), exp(model$ci.lb), exp(model$ci.ub)),
         pos = 2, font = 2, cex = text_cex)
    
    text(lxlim, y_line + 0.5, name,
         pos = 4, font = 2, cex = text_cex * 1.2)
    
    text(uxlim, y_line + 0.5, "Adjusted Odds Ratio [95% CI]",
         pos = 2, font = 2, cex = text_cex)
    
    par(xpd = FALSE)
  }
  
  dev.off()
}
categories_all <- c(
  "Asthma","Brain","Cancer","Hormonal","Neurological","Pain","Skin","Other","Injury",
  "HIV","Congenital","Sleep","Inflammatory","Weight","Conditions"
)
cat_groups <- list(
  part1 = categories_all[1:9],
  part2 = categories_all[10:16]
)
make_plot(cat_groups$part1, "SuppFig2_part1.png", max_height)
make_plot(cat_groups$part2, "SuppFig2_part2.png", max_height)
#### NEW FIGURE S2 FOR CONDITIONS LIKE ASHTMA W NO SUBHEADINGS + CONDITIONS ####
library(metafor)

condition <- "Conditions"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

dat <- subset(
  dat_adj_allsui,
  category == condition
)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(
    yi,
    vi,
    data = dat
  )
}

k <- nrow(dat)

rows <- seq_len(k)

rows_rev <- k:1

pooled_row <- 0

header_row <- k + 1.5

top_line <- k + 1

bottom_line <- - 0.8

row_height <- 0.32

top_padding <- 1.5

bottom_padding <- 2.5

plot_height <- (k + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_adj.png"),
  width = 6.25 * 400,
  height = plot_height * 400,
  res = 400
)

par(
  mar = c(4, 6, 2, 4),
  xpd = NA
)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat$yi,
  dat$vi,
  xlim = c(lxlim, uxlim),
  alim = c(log(0.25), log(15)),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  ylim = c(-1.5, header_row + 1.5), # first adjusts bottom padding, second adjusts top padding
  slab = dat$study,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  xlab = "",
  cex = 0.75,
  efac = 0.6,
  top = -1
)

usr <- par("usr")

segments(
  usr[1],
  top_line,
  usr[2],
  top_line
)

text(
  lxlim,
  header_row,
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  header_row,
  "Adjusted Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)

for (j in seq_len(k)) {
  
  se <- sqrt(dat$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      exp(dat$yi[j]),
      exp(dat$yi[j] - 1.96*se),
      exp(dat$yi[j] + 1.96*se)
    ),
    pos = 2,
    cex = 0.75
  )
}

segments(
  usr[1],
  pooled_row + 0.5,
  usr[2],
  pooled_row + 0.5
)

addpoly(
  model,
  row = pooled_row,
  atransf = exp,
  efac = 0.6,
  mlab = ""
)

text(
  lxlim,
  pooled_row,
  paste0(
    "Random Effects (k = ",
    k,
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.75
)

text(
  uxlim,
  pooled_row,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.75
)

axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

dev.off()
#### NEW FIGURE S2 (SLEEP LIKE CATEGORIES W SUBHEADINGS) ####
library(metafor)

condition <- "Conditions"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

dat <- subset(dat_adj_allsui, category == condition)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(yi, vi, data = dat)
}

exp_list <- split(dat, dat$exposure)
exp_names <- names(exp_list)

has_subgroups <- length(exp_names) > 1

dat_ordered <- data.frame()
rows <- c()
header_rows <- c()

current_row <- 0

if (!has_subgroups) {
  
  k <- nrow(dat)
  
  for (j in seq_len(k)) {
    current_row <- current_row + 1
    rows <- c(rows, current_row)
  }
  
  dat_ordered <- dat
  
} else {
  
  for (exp in exp_names) {
    
    d <- exp_list[[exp]]
    k <- nrow(d)
    
    if (k > 0) {
      
      current_row <- current_row + 1
      header_rows <- c(header_rows, current_row)
      
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      # only add spacing if a random-effects summary exists
      if (k >= 2) {
        current_row <- current_row + 1
      }
      
      dat_ordered <- rbind(dat_ordered, d)
    }
  }
}

n_total <- current_row

rows_rev <- n_total - rows + 1
header_rev <- n_total - header_rows + 1

lowest_row <- min(rows_rev)

y_max <- max(c(rows_rev, header_rev))
y_line <- y_max + 0.5

row_height <- 0.25 # change row height for spacing (maybe .28)
#plot_height <- (y_max + 4) * row_height 
top_padding <- 2
bottom_padding <- 2
row_height <- 0.28

plot_height <- (y_max + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_adj.png"),
  width = 6.25 * 400, # width for two cols
  height = plot_height * 400,
  res = 400
)

par(mar = c(4, 6, 2, 4),
    xpd = NA)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat_ordered$yi,
  dat_ordered$vi,
  xlim = c(lxlim, uxlim),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  # ylim = c(-2, y_line + 1.5),
  ylim = c(-bottom_padding, y_line + top_padding),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  slab = dat_ordered$study,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  clim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  cex = 0.75, 
  efac = 0.3 #confidence bars
)

usr <- par("usr")
par(xpd = NA)

segments(
  usr[1],
  y_line,
  usr[2],
  y_line
)

text(
  lxlim,
  y_line + 0.3, # heading spacing
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  y_line + 0.3, # heading spacing
  "Adjusted Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)

for (j in seq_len(nrow(dat_ordered))) {
  
  est <- exp(dat_ordered$yi[j])
  se <- sqrt(dat_ordered$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      est,
      exp(dat_ordered$yi[j] - 1.96 * se),
      exp(dat_ordered$yi[j] + 1.96 * se)
    ),
    pos = 2,
    cex = 0.75
  )
}

if (has_subgroups) {
  
  for (j in seq_along(exp_names)) {
    
    d <- exp_list[[exp_names[j]]]
    k <- nrow(d)
    
    if (k > 0) {
      
      r_header <- header_rev[j]
      r_studies <- r_header - seq_len(k)
      r_re <- min(r_studies) - 1
      
      text(
        lxlim,
        r_header,
        exp_names[j],
        pos = 4,
        font = 2,
        cex = 0.75
      )
      
      if (k >= 2) {
        
        mod <- try(
          rma.mv(
            yi,
            vi,
            random = ~1 | study/row,
            data = d
          ),
          silent = TRUE
        )
        
        if (inherits(mod, "try-error")) {
          mod <- rma.uni(yi, vi, data = d)
        }
        
        addpoly(
          mod,
          row = r_re,
          atransf = exp,
          efac = 0.4, # diamond size
          mlab = ""
        )
        
        text(
          lxlim,
          r_re,
          paste0("Random Effects (k = ", k, ")"),
          pos = 4,
          cex = 0.75
        )
        
        text(
          uxlim,
          r_re,
          sprintf(
            "%.2f [%.2f, %.2f]",
            exp(mod$b),
            exp(mod$ci.lb),
            exp(mod$ci.ub)
          ),
          pos = 2,
          cex = 0.75
        )
      }
    }
  }
}

re_row_final <- lowest_row - 0.8

segments(
  usr[1],
  re_row_final + 0.5,
  usr[2],
  re_row_final + 0.5
)

addpoly(
  model,
  row = re_row_final,
  atransf = exp,
  efac = 0.3, # diamond size
  mlab = ""
)

text(
  lxlim,
  re_row_final,
  paste0(
    "Random Effects (k = ",
    nrow(dat_ordered),
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.8
)

text(
  uxlim,
  re_row_final,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.8
)

axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

par(xpd = FALSE)

dev.off()
#### NEW FIGURE S2 (BRAIN, CONGENITAL, PAIN, WEIGHT) ####
library(metafor)

condition <- "Weight"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

dat <- subset(dat_adj_allsui, category == condition)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(yi, vi, data = dat)
}

exp_list <- split(dat, dat$exposure)
exp_names <- names(exp_list)

has_subgroups <- length(exp_names) > 1

dat_ordered <- data.frame()
rows <- c()
header_rows <- c()

current_row <- 0

if (!has_subgroups) {
  
  k <- nrow(dat)
  
  for (j in seq_len(k)) {
    current_row <- current_row + 1
    rows <- c(rows, current_row)
  }
  
  dat_ordered <- dat
  
} else {
  
  for (exp in exp_names) {
    
    d <- exp_list[[exp]]
    k <- nrow(d)
    
    if (k > 0) {
      
      current_row <- current_row + 1
      header_rows <- c(header_rows, current_row)
      
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      # only add spacing if a random-effects summary exists
      if (k >= 2) {
        current_row <- current_row + 1
      }
      
      dat_ordered <- rbind(dat_ordered, d)
    }
  }
}

n_total <- current_row

rows_rev <- n_total - rows + 1
header_rev <- n_total - header_rows + 1

# Track lowest occupied row including subgroup summaries
lowest_row <- min(rows_rev)

if (has_subgroups) {
  lowest_row <- min(
    lowest_row,
    sapply(seq_along(exp_names), function(j) {
      
      d <- exp_list[[exp_names[j]]]
      k <- nrow(d)
      
      if (k >= 2) {
        r_header <- header_rev[j]
        r_studies <- r_header - seq_len(k)
        min(r_studies) - 1
      } else {
        Inf
      }
    })
  )
}
y_max <- max(c(rows_rev, header_rev))
y_line <- y_max + 0.5

row_height <- 0.25 # change row height for spacing (maybe .28)
#plot_height <- (y_max + 4) * row_height 
top_padding <- 2
bottom_padding <- 2.5
row_height <- 0.28

plot_height <- (y_max + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_adj.png"),
  width = 6.25 * 400, # width for two cols
  height = plot_height * 400,
  res = 400
)

par(mar = c(4, 6, 2, 4),
    xpd = NA)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat_ordered$yi,
  dat_ordered$vi,
  xlim = c(lxlim, uxlim),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  # ylim = c(-2, y_line + 1.5),
  ylim = c(-bottom_padding, y_line + top_padding),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  slab = dat_ordered$study,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  clim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  cex = 0.75, 
  efac = 0.3 #confidence bars
)

usr <- par("usr")
par(xpd = NA)

segments(
  usr[1],
  y_line,
  usr[2],
  y_line
)

text(
  lxlim,
  y_line + 0.3, # heading spacing
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  y_line + 0.3, # heading spacing
  "Adjusted Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)

for (j in seq_len(nrow(dat_ordered))) {
  
  est <- exp(dat_ordered$yi[j])
  se <- sqrt(dat_ordered$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      est,
      exp(dat_ordered$yi[j] - 1.96 * se),
      exp(dat_ordered$yi[j] + 1.96 * se)
    ),
    pos = 2,
    cex = 0.75
  )
}

if (has_subgroups) {
  
  for (j in seq_along(exp_names)) {
    
    d <- exp_list[[exp_names[j]]]
    k <- nrow(d)
    
    if (k > 0) {
      
      r_header <- header_rev[j]
      r_studies <- r_header - seq_len(k)
      r_re <- min(r_studies) - 1
      
      text(
        lxlim,
        r_header,
        exp_names[j],
        pos = 4,
        font = 2,
        cex = 0.75
      )
      
      if (k >= 2) {
        
        mod <- try(
          rma.mv(
            yi,
            vi,
            random = ~1 | study/row,
            data = d
          ),
          silent = TRUE
        )
        
        if (inherits(mod, "try-error")) {
          mod <- rma.uni(yi, vi, data = d)
        }
        
        addpoly(
          mod,
          row = r_re,
          atransf = exp,
          efac = 0.4, # diamond size
          mlab = ""
        )
        
        text(
          lxlim,
          r_re,
          paste0("Random Effects (k = ", k, ")"),
          pos = 4,
          cex = 0.75
        )
        
        text(
          uxlim,
          r_re,
          sprintf(
            "%.2f [%.2f, %.2f]",
            exp(mod$b),
            exp(mod$ci.lb),
            exp(mod$ci.ub)
          ),
          pos = 2,
          cex = 0.75
        )
      }
    }
  }
}

# Overall random effects row placed safely below everything else
re_row_final <- lowest_row - 1.2

segments(
  usr[1],
  re_row_final + 0.5,
  usr[2],
  re_row_final + 0.5
)

addpoly(
  model,
  row = re_row_final,
  atransf = exp,
  efac = 0.3, # diamond size
  mlab = ""
)

text(
  lxlim,
  re_row_final,
  paste0(
    "Random Effects (k = ",
    nrow(dat_ordered),
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.8
)

text(
  uxlim,
  re_row_final,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.8
)

axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

par(xpd = FALSE)

dev.off()
#### ALL PH x SUI CATS (UNADJUSTED) - FIGURE 4 ####
make_plot <- function () {
  
  outcomes <- c("Ideation","Self-harm","Attempt","Mortality","Other")
  
  # ===== HEIGHT CALC =====
  heights <- sapply(outcomes, function(name) {
    dat <- subset(dat_unadj_suicats, outcome == name)
    nrow(dat) + 2
  })
  
  ncol <- 2
  n <- length(outcomes)
  nrow_layout <- ceiling(n / ncol)
  
  col_ids <- rep(1:ncol, each = nrow_layout)[1:n]
  col_heights <- split(heights, col_ids)
  col_cumsum <- lapply(col_heights, function(h) cumsum(c(0, h)))
  
  total_height <- max(sapply(col_heights, sum))
  row_height <- 0.25
  
  # pdf("combined_PH_sui_cats.pdf",
  #     width = 13,
  #     height = total_height * row_height)
  
  dpi <- 400
  png("combined_PH_sui_cats.png",
      width  = 13 * dpi,
      height = total_height * row_height * dpi,
      res = dpi)
  
  first_plot_done <- FALSE
  
  for (i in seq_along(outcomes)) {
    
    name <- outcomes[i]
    dat  <- subset(dat_unadj_suicats, outcome == name)
    
    # Fix potential list issues
    dat$yi <- as.numeric(unlist(dat$yi))
    dat$vi <- as.numeric(unlist(dat$vi))
    
    if (nrow(dat) == 0) next
    
    row <- ((i - 1) %% nrow_layout) + 1
    col <- ceiling(i / nrow_layout)
    
    col_width <- 1 / ncol
    x1 <- (col - 1) * col_width
    x2 <- col * col_width
    
    y_positions <- col_cumsum[[col]]
    if (row == length(y_positions)) next
    
    y1 <- y_positions[row] / total_height
    y2 <- y_positions[row + 1] / total_height
    
    if (is.na(y1) || is.na(y2) || y2 <= y1) next
    
    par(fig = c(x1, x2, 1 - y2, 1 - y1), new = first_plot_done)
    
    # ===== MODEL =====
    model <- try(rma.mv(yi, vi, random = ~1 | study/row, data = dat), silent = TRUE)
    if (inherits(model, "try-error")) model <- rma.uni(yi, vi, data = dat)
    
    # ===== ROWS (NO SUBGROUPS) =====
    k <- nrow(dat)
    rows <- seq_len(k)
    dat_ordered <- dat
    n_total <- k + 1
    
    rows_rev <- n_total - rows
    lowest_row <- min(rows_rev)
    
    y_max <- max(rows_rev)
    y_line <- y_max + 0.7
    
    lxlim <- -3.5
    uxlim <- 4.5
    
    par(mar = c(2, 3.5, 1, 3.5))
    text_cex <- 0.7
    
    # ===== FOREST =====
    forest(
      dat_ordered$yi,
      dat_ordered$vi,
      xlim = c(lxlim, uxlim),
      at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
      ylim = c(-2, y_line + 1.5),
      atransf = exp,
      refline = 0,
      rows = rows_rev,
      slab = paste(dat_ordered$study, dat_ordered$exposure, sep = ": "),
      annotate = FALSE,
      header = FALSE,
      xaxt = "n",
      alim = c(log(0.25), log(15)),
      top = 0,
      xlab = "",
      cex = text_cex
    )
    
    first_plot_done <- TRUE
    
    if (row == length(col_heights[[col]])) {
      axis(1,
           at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
           labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
           cex.axis = text_cex)
    }
    
    usr <- par("usr")
    par(xpd = NA)
    
    segments(usr[1], y_line, usr[2], y_line)
    
    # ===== STUDY TEXT =====
    for (j in seq_len(nrow(dat_ordered))) {
      est <- exp(dat_ordered$yi[j])
      se  <- sqrt(dat_ordered$vi[j])
      
      text(uxlim, rows_rev[j],
           sprintf("%.2f [%.2f, %.2f]",
                   est,
                   exp(dat_ordered$yi[j] - 1.96 * se),
                   exp(dat_ordered$yi[j] + 1.96 * se)),
           pos = 2, cex = text_cex)
    }
    
    # ===== OVERALL RE =====
    re_row_final <- lowest_row - 1
    
    segments(usr[1], re_row_final + 0.5,
             usr[2], re_row_final + 0.5)
    
    addpoly(model, row = re_row_final, atransf = exp, efac = 1.5, mlab = "")
    
    text(lxlim, re_row_final,
         paste0("Random Effects (k = ", k, ")"),
         pos = 4, font = 2, cex = text_cex)
    
    text(uxlim, re_row_final,
         sprintf("%.2f [%.2f, %.2f]",
                 exp(model$b), exp(model$ci.lb), exp(model$ci.ub)),
         pos = 2, font = 2, cex = text_cex)
    
    # ===== TITLES =====
    text(lxlim, y_line + 0.5, name,
         pos = 4, font = 2, cex = text_cex * 1.2)
    
    text(uxlim, y_line + 0.5, "Odds Ratio [95% CI]",
         pos = 2, font = 2, cex = text_cex)
    
    par(xpd = FALSE)
  }
  
  dev.off()
}

make_plot()
#### NEW FIGURE 4 ####
outcomes <- c("Ideation","Self-harm","Attempt","Mortality","Other")

condition <- "Mortality"

category_labels <- c(
  "Ideation" = "Suicidal ideation",
  "Self-harm"= "Self-harm",
  "Attempt" = "Suicide attempt",
  "Mortality" = "Suicide mortality",
  "Other" = "Other suicidality"
)

dat <- subset(
  dat_unadj_suicats,
  outcome == condition
)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(
    yi,
    vi,
    data = dat
  )
}

k <- nrow(dat)

rows <- seq_len(k)

rows_rev <- k:1

dat_ordered <- dat

pooled_row <- 0

header_row <- k + 1.5

top_line <- k + 1

bottom_line <- - 0.8

row_height <- 0.32

top_padding <- 1.5

bottom_padding <- 1.5

plot_height <- (k + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_sui.png"),
  width = 8 * 400,
  height = plot_height * 400,
  res = 400
)

par(
  mar = c(4, 6, 2, 4),
  xpd = NA
)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat$yi,
  dat$vi,
  xlim = c(lxlim, uxlim),
  alim = c(log(0.25), log(15)),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  ylim = c(-1.5, header_row + 1.5), # first adjusts bottom padding, second adjusts top padding
  #slab = dat$study,
  slab = paste(dat_ordered$study, dat_ordered$exposure, sep = ": "),
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  xlab = "",
  cex = 0.75,
  efac = 0.6,
  top = -1
)

usr <- par("usr")

segments(
  usr[1],
  top_line,
  usr[2],
  top_line
)

text(
  lxlim,
  header_row,
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  header_row,
  "Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)

for (j in seq_len(k)) {
  
  se <- sqrt(dat$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      exp(dat$yi[j]),
      exp(dat$yi[j] - 1.96*se),
      exp(dat$yi[j] + 1.96*se)
    ),
    pos = 2,
    cex = 0.75
  )
}

segments(
  usr[1],
  pooled_row + 0.5,
  usr[2],
  pooled_row + 0.5
)

addpoly(
  model,
  row = pooled_row,
  atransf = exp,
  efac = 0.6,
  mlab = ""
)

text(
  lxlim,
  pooled_row,
  paste0(
    "Random Effects (k = ",
    k,
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.75
)

text(
  uxlim,
  pooled_row,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.75
)

axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

dev.off()
#### ALL PH x SUI CATS (ADJUSTED) - SUPP FIGURE 3 ####
make_plot <- function () {
  
  outcomes <- c("Ideation","Self-harm","Attempt","Mortality","Other")
  
  # ===== HEIGHT CALC =====
  heights <- sapply(outcomes, function(name) {
    dat <- subset(dat_adj_suicat, outcome == name)
    nrow(dat) + 2
  })
  
  ncol <- 2
  n <- length(outcomes)
  nrow_layout <- ceiling(n / ncol)
  
  col_ids <- rep(1:ncol, each = nrow_layout)[1:n]
  col_heights <- split(heights, col_ids)
  col_cumsum <- lapply(col_heights, function(h) cumsum(c(0, h)))
  
  total_height <- max(sapply(col_heights, sum))
  row_height <- 0.25
  
  #pdf("combined_PH_sui_cats_adj.pdf",
   #   width = 13,
    #  height = total_height * row_height)
  dpi <- 400
  png("combined_PH_sui_cats_adj.png",
      width  = 13 * dpi,
      height = total_height * row_height * dpi,
      res = dpi)
  
  first_plot_done <- FALSE
  
  for (i in seq_along(outcomes)) {
    
    name <- outcomes[i]
    dat  <- subset(dat_adj_suicat, outcome == name)
    
    # Fix potential list issues
    dat$yi <- as.numeric(unlist(dat$yi))
    dat$vi <- as.numeric(unlist(dat$vi))
    
    if (nrow(dat) == 0) next
    
    row <- ((i - 1) %% nrow_layout) + 1
    col <- ceiling(i / nrow_layout)
    
    col_width <- 1 / ncol
    x1 <- (col - 1) * col_width
    x2 <- col * col_width
    
    y_positions <- col_cumsum[[col]]
    if (row == length(y_positions)) next
    
    y1 <- y_positions[row] / total_height
    y2 <- y_positions[row + 1] / total_height
    
    if (is.na(y1) || is.na(y2) || y2 <= y1) next
    
    par(fig = c(x1, x2, 1 - y2, 1 - y1), new = first_plot_done)
    
    # ===== MODEL =====
    model <- try(rma.mv(yi, vi, random = ~1 | study/row, data = dat), silent = TRUE)
    if (inherits(model, "try-error")) model <- rma.uni(yi, vi, data = dat)
    
    # ===== ROWS (NO SUBGROUPS) =====
    k <- nrow(dat)
    rows <- seq_len(k)
    dat_ordered <- dat
    n_total <- k + 1
    
    rows_rev <- n_total - rows
    lowest_row <- min(rows_rev)
    
    y_max <- max(rows_rev)
    y_line <- y_max + 0.7
    
    lxlim <- -3.5
    uxlim <- 4.5
    
    par(mar = c(2, 3.5, 1, 3.5))
    text_cex <- 0.7
    
    # ===== FOREST =====
    forest(
      dat_ordered$yi,
      dat_ordered$vi,
      xlim = c(lxlim, uxlim),
      at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
      ylim = c(-2, y_line + 1.5),
      atransf = exp,
      refline = 0,
      rows = rows_rev,
      slab = paste(dat_ordered$study, dat_ordered$exposure, sep = ": "),
      annotate = FALSE,
      header = FALSE,
      xaxt = "n",
      alim = c(log(0.25), log(15)),
      top = 0,
      xlab = "",
      cex = text_cex
    )
    
    first_plot_done <- TRUE
    
    if (row == length(col_heights[[col]])) {
      axis(1,
           at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
           labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
           cex.axis = text_cex)
    }
    
    usr <- par("usr")
    par(xpd = NA)
    
    segments(usr[1], y_line, usr[2], y_line)
    
    # ===== STUDY TEXT =====
    for (j in seq_len(nrow(dat_ordered))) {
      est <- exp(dat_ordered$yi[j])
      se  <- sqrt(dat_ordered$vi[j])
      
      text(uxlim, rows_rev[j],
           sprintf("%.2f [%.2f, %.2f]",
                   est,
                   exp(dat_ordered$yi[j] - 1.96 * se),
                   exp(dat_ordered$yi[j] + 1.96 * se)),
           pos = 2, cex = text_cex)
    }
    
    # ===== OVERALL RE =====
    re_row_final <- lowest_row - 1
    
    segments(usr[1], re_row_final + 0.5,
             usr[2], re_row_final + 0.5)
    
    addpoly(model, row = re_row_final, atransf = exp, efac = 1.5, mlab = "")
    
    text(lxlim, re_row_final,
         paste0("Random Effects (k = ", k, ")"),
         pos = 4, font = 2, cex = text_cex)
    
    text(uxlim, re_row_final,
         sprintf("%.2f [%.2f, %.2f]",
                 exp(model$b), exp(model$ci.lb), exp(model$ci.ub)),
         pos = 2, font = 2, cex = text_cex)
    
    # ===== TITLES =====
    text(lxlim, y_line + 0.5, name,
         pos = 4, font = 2, cex = text_cex * 1.2)
    
    text(uxlim, y_line + 0.5, "Adjusted Odds Ratio [95% CI]",
         pos = 2, font = 2, cex = text_cex)
    
    par(xpd = FALSE)
  }
  
  dev.off()
}
make_plot()
#### NEW SUPP FIGURE 3 ####
outcomes <- c("Ideation","Self-harm","Attempt","Mortality","Other")

condition <- "Other"

category_labels <- c(
  "Ideation" = "Suicidal ideation",
  "Self-harm"= "Self-harm",
  "Attempt" = "Suicide attempt",
  "Mortality" = "Suicide mortality",
  "Other" = "Other suicidality"
)

dat <- subset(
  dat_adj_suicat,
  outcome == condition
)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(
    yi,
    vi,
    data = dat
  )
}

k <- nrow(dat)

rows <- seq_len(k)

rows_rev <- k:1

dat_ordered <- dat

pooled_row <- 0

header_row <- k + 1.5

top_line <- k + 1

bottom_line <- - 0.8

row_height <- 0.32

top_padding <- 1.5

bottom_padding <- 1.5

plot_height <- (k + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_sui_adj.png"),
  width = 8 * 400,
  height = plot_height * 400,
  res = 400
)

par(
  mar = c(4, 6, 2, 4),
  xpd = NA
)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat$yi,
  dat$vi,
  xlim = c(lxlim, uxlim),
  alim = c(log(0.25), log(15)),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  ylim = c(-1.5, header_row + 1.5), # first adjusts bottom padding, second adjusts top padding
  #slab = dat$study,
  slab = paste(dat_ordered$study, dat_ordered$exposure, sep = ": "),
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  xlab = "",
  cex = 0.75,
  efac = 0.6,
  top = -1
)

usr <- par("usr")

segments(
  usr[1],
  top_line,
  usr[2],
  top_line
)

text(
  lxlim,
  header_row,
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  header_row,
  "Adjusted Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)

for (j in seq_len(k)) {
  
  se <- sqrt(dat$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      exp(dat$yi[j]),
      exp(dat$yi[j] - 1.96*se),
      exp(dat$yi[j] + 1.96*se)
    ),
    pos = 2,
    cex = 0.75
  )
}

segments(
  usr[1],
  pooled_row + 0.5,
  usr[2],
  pooled_row + 0.5
)

addpoly(
  model,
  row = pooled_row,
  atransf = exp,
  efac = 0.6,
  mlab = ""
)

text(
  lxlim,
  pooled_row,
  paste0(
    "Random Effects (k = ",
    k,
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.75
)

text(
  uxlim,
  pooled_row,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.75
)

axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

dev.off()
####
#### PH CATS x ALL SUI (UNADJUSTED): Outcome Strat - SUPP FIGURE 4 (PNG) ####
get_total_height <- function(categories) {
  heights <- sapply(categories, function(name) {
    dat <- subset(dat_unadj_allsui, category == name)
    
    exp_list <- split(dat, dat$exposure)
    exp_names <- names(exp_list)
    
    if (length(exp_names) > 1) {
      total_rows <- 0
      for (exp in exp_names) {
        k <- sum(dat$exposure == exp)
        total_rows <- total_rows + 1 + k + 1
      }
      total_rows + 2
    } else {
      nrow(dat) + 2
    }
  })
  
  ncol <- 2
  nrow_layout <- ceiling(length(categories) / ncol)
  col_ids <- rep(1:ncol, each = nrow_layout)[1:length(categories)]
  col_heights <- split(heights, col_ids)
  
  max(sapply(col_heights, sum))
}

h1 <- get_total_height(cat_groups$part1)
h2 <- get_total_height(cat_groups$part2)

max_height <- max(h1, h2)

make_plot <- function(categories, file_name, total_height_override = NULL) {
  
  out_order <- c("Ideation","Self-harm","Attempt","Mortality","Suicidal behaviours")
  
  heights <- sapply(categories, function(name) {
    dat <- subset(dat_unadj_allsui, category == name)
    
    dat$outcome <- factor(dat$outcome,
                          levels = out_order)
    exp_list <- split(dat, dat$outcome, drop = TRUE)
    exp_names <- names(exp_list)
    
    if (length(exp_names) >= 1) {
      total_rows <- 0
      for (exp in exp_names) {
        k <- sum(dat$outcome == exp)
        total_rows <- total_rows + 1 + k + 1   # header + studies + subgroup RE
      }
      total_rows + 2
    } else {
      nrow(dat) + 2
    }
  })
  
  ncol <- 2
  n <- length(categories)
  nrow_layout <- ceiling(n / ncol)
  col_ids <- rep(1:ncol, each = nrow_layout)[1:n]
  col_heights <- split(heights, col_ids)
  col_cumsum <- lapply(col_heights, function(h) cumsum(c(0, h)))
  
  total_height <- if (is.null(total_height_override)) {
    max(sapply(col_heights, sum))
  } else {
    total_height_override
  }
  
  row_height <- 0.25
  
  dpi <- 400
  png(file_name,
      width  = 13 * dpi,
      height = total_height * row_height * dpi,
      res = dpi)
  
  first_plot_done <- FALSE
  
  for (i in seq_along(categories)) {
    
    name <- categories[i]
    dat  <- subset(dat_unadj_allsui, category == name)
    
    dat$outcome <- factor(dat$outcome,
                          levels = out_order)
    exp_list <- split(dat, dat$outcome, drop = TRUE)
    
    dat$yi <- as.numeric(dat$yi)
    dat$vi <- as.numeric(dat$vi)
    if (nrow(dat) == 0) next
    
    row <- ((i - 1) %% nrow_layout) + 1
    col <- ceiling(i / nrow_layout)
    
    col_width <- 1 / ncol
    x1 <- (col - 1) * col_width
    x2 <- col * col_width
    
    y_positions <- col_cumsum[[col]]
    if (row == length(y_positions)) next
    
    y1 <- y_positions[row] / total_height
    y2 <- y_positions[row + 1] / total_height
    
    if (is.na(y1) || is.na(y2) || y2 <= y1) next
    
    par(fig = c(x1, x2, 1 - y2, 1 - y1), new = first_plot_done)
    
    exp_list  <- split(dat, dat$outcome, drop = TRUE)
    exp_names <- names(exp_list)
    has_subgroups <- length(exp_names) >= 1
    
    model <- try(rma.mv(yi, vi, random = ~1 | study/row, data = dat), silent = TRUE)
    if (inherits(model, "try-error")) model <- rma.uni(yi, vi, data = dat)
    
    dat_ordered <- data.frame()
    rows <- c()
    header_rows <- c()
    
    current_row <- 0
    text_cex <- 0.7
    
    # ===== BUILD ROW STRUCTURE =====
    if (!has_subgroups) {
      
      k <- nrow(dat)
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      dat_ordered <- dat
      current_row <- current_row + 1   # RE row
      
    } else {
      
      for (exp in exp_names) {
        
        d <- exp_list[[exp]]
        k <- nrow(d)
        
        if (k > 0) {
          
          current_row <- current_row + 1
          header_rows <- c(header_rows, current_row)
          
          for (j in seq_len(k)) {
            current_row <- current_row + 1
            rows <- c(rows, current_row)
          }
          
          if (k >= 2 && length(exp_names) > 1) {
            current_row <- current_row + 1
          }
          
          dat_ordered <- rbind(dat_ordered, d)
        }
      }
    }
    
    if (length(rows) == 0) next
    
    n_total <- current_row
    
    rows_rev   <- n_total - rows + 1 
    header_rev <- n_total - header_rows + 1 
    
    
    # ✅ initialize lowest row tracking
    lowest_row <- min(rows_rev)
    
    y_max <- max(c(rows_rev, header_rev))
    y_line <- y_max + 0.7
    
    lxlim <- -3.5
    uxlim <- 4.5
    
    par(mar = c(1, 2.5, 1, 2.5))
    
    # ===== FOREST =====
    forest(
      dat_ordered$yi,
      dat_ordered$vi,
      xlim = c(lxlim, uxlim),
      at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
      ylim = c(-2, y_line + 1.5),
      atransf = exp,
      refline = 0,
      rows = rows_rev,
      slab = paste(dat_ordered$study, dat_ordered$exposure, sep = ": "),
      annotate = FALSE,
      header = FALSE,
      xaxt = "n",
      alim = c(log(0.25), log(15)),
      top = 0,
      xlab = "",
      cex = text_cex
    )
    
    first_plot_done <- TRUE
    
    if (row == length(col_heights[[col]])) {
      axis(1,
           at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
           labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
           cex.axis = text_cex)
    }
    
    usr <- par("usr")
    par(xpd = NA)
    
    segments(usr[1], y_line, usr[2], y_line)
    
    # ===== STUDY TEXT =====
    for (j in seq_len(nrow(dat_ordered))) {
      est <- exp(dat_ordered$yi[j])
      se  <- sqrt(dat_ordered$vi[j])
      
      text(uxlim, rows_rev[j],
           sprintf("%.2f [%.2f, %.2f]",
                   est,
                   exp(dat_ordered$yi[j] - 1.96 * se),
                   exp(dat_ordered$yi[j] + 1.96 * se)),
           pos = 2, cex = text_cex)
    }
    3
    
    # ===== SUBGROUPS =====
    if (has_subgroups) {
      
      for (j in seq_along(exp_names)) {
        
        d <- exp_list[[exp_names[j]]]
        k <- nrow(d)
        
        if (k > 0) {
          
          r_header <- header_rev[j]
          r_studies <- r_header - seq_len(k)
          r_re <- min(r_studies) - 1
          
          text(lxlim, r_header,
               exp_names[j],
               pos = 4, font = 2, cex = text_cex)
          
          if (k >= 2 && length(exp_names) >1) {
            
            mod <- try(rma.mv(yi, vi, random = ~1 | study/row, data = d), silent = TRUE)
            if (inherits(mod, "try-error")) mod <- rma.uni(yi, vi, data = d)
            
            if (!inherits(mod, "try-error")) {
              
              lowest_row <- min(lowest_row, r_re)   # ✅ CRITICAL LINE
              
              addpoly(mod, row = r_re, atransf = exp, efac = 1.4, mlab = "")
              
              text(lxlim, r_re,
                   paste0("Random Effects (k = ", k, ")"),
                   pos = 4, font = 1, cex = text_cex)
              
              text(uxlim, r_re,
                   sprintf("%.2f [%.2f, %.2f]",
                           exp(mod$b), exp(mod$ci.lb), exp(mod$ci.ub)),
                   pos = 2, cex = text_cex)
            }
          }
        }
      }
    }
    
    # ✅ compute AFTER subgroup loop
    re_row_final <- lowest_row - 1
    
    segments(usr[1], re_row_final + 0.5,
             usr[2], re_row_final + 0.5)
    
    # ===== OVERALL RE =====
    k_total <- nrow(dat_ordered)
    
    addpoly(model, row = re_row_final, atransf = exp, efac = 1.5, mlab = "")
    
    text(lxlim, re_row_final,
         paste0("Random Effects (k = ", k_total, ")"),
         pos = 4, font = 2, cex = text_cex)
    
    text(uxlim, re_row_final,
         sprintf("%.2f [%.2f, %.2f]",
                 exp(model$b), exp(model$ci.lb), exp(model$ci.ub)),
         pos = 2, font = 2, cex = text_cex)
    
    # ===== TITLES =====
    text(lxlim, y_line + 0.5, name,
         pos = 4, font = 2, cex = text_cex * 1.2)
    
    text(uxlim, y_line + 0.5, "Odds Ratio [95% CI]",
         pos = 2, font = 2, cex = text_cex)
    
    par(xpd = FALSE)
  }
  
  dev.off()
}
categories_all <- c(
  "Asthma","Brain","Cancer","Hormonal","Neurological","Pain","Skin","Other","Injury",
  "HIV","Congenital","Diabetes","Sleep","Inflammatory","Weight","Conditions"
)

cat_groups <- list(
  part1 = categories_all[1:9],
  part2 = categories_all[10:16]
)
make_plot(cat_groups$part1, "SuppFigure4_part1.png", max_height)
make_plot(cat_groups$part2, "SuppFigure4_part2.png", max_height)
#### NEW FIGURE S4 (OUTCOME SUBHEADINGS, ALL SAME EXP) ####
condition <- "Diabetes"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

outcome_labels <- c(
  "Ideation" = "Suicidal ideation",
  "Self-harm" = "Self-harm",
  "Attempt" = "Suicide attempt",
  "Mortality" = "Suicide mortality",
  "Other" = "Other suicidality"
)

outcome_order <- c(
  "Ideation",
  "Self-harm",
  "Attempt",
  "Mortality",
  "Other"
)

dat <- subset(dat_unadj_suicats, category == condition)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

# Apply desired outcome order
dat$outcome <- factor(
  dat$outcome,
  levels = outcome_order
)

exp_list <- split(dat, dat$outcome, drop = TRUE)
exp_names <- names(exp_list)

has_subgroups <- length(exp_names) > 1


# Overall model
model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(yi, vi, data = dat)
}


# Build plotting order
dat_ordered <- data.frame()
rows <- c()
header_rows <- c()

current_row <- 0

if (!has_subgroups) {
  
  k <- nrow(dat)
  
  for (j in seq_len(k)) {
    current_row <- current_row + 1
    rows <- c(rows, current_row)
  }
  
  dat_ordered <- dat
  
} else {
  
  for (exp in exp_names) {
    
    d <- exp_list[[exp]]
    k <- nrow(d)
    
    if (k > 0) {
      
      current_row <- current_row + 1
      header_rows <- c(header_rows, current_row)
      
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      if (k >= 2) {
        current_row <- current_row + 1
      }
      
      dat_ordered <- rbind(dat_ordered, d)
    }
  }
}

n_total <- current_row

rows_rev <- n_total - rows + 1
header_rev <- n_total - header_rows + 1


# Track lowest occupied row including subgroup summaries
lowest_row <- min(rows_rev)

if (has_subgroups) {
  
  lowest_row <- min(
    lowest_row,
    sapply(seq_along(exp_names), function(j) {
      
      d <- exp_list[[exp_names[j]]]
      k <- nrow(d)
      
      if (k >= 2) {
        
        r_header <- header_rev[j]
        r_studies <- r_header - seq_len(k)
        
        min(r_studies) - 1
        
      } else {
        Inf
      }
    })
  )
}


y_max <- max(c(rows_rev, header_rev))
y_line <- y_max + 0.5


top_padding <- 2
bottom_padding <- 2.5
row_height <- 0.28

plot_height <- (y_max + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_suiout.png"),
  width = 7 * 400,
  height = plot_height * 400,
  res = 400
)

par(
  mar = c(4, 6, 2, 4),
  xpd = NA
)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat_ordered$yi,
  dat_ordered$vi,
  xlim = c(lxlim, uxlim),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  slab = dat_ordered$study,
  ylim = c(-bottom_padding, y_line + top_padding),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  clim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  cex = 0.75,
  efac = 0.3
)

usr <- par("usr")
par(xpd = NA)

# Condition heading
segments(
  usr[1],
  y_line,
  usr[2],
  y_line
)

text(
  lxlim,
  y_line + 0.3,
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  y_line + 0.3,
  "Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)


# Study estimates
for (j in seq_len(nrow(dat_ordered))) {
  
  est <- exp(dat_ordered$yi[j])
  se <- sqrt(dat_ordered$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      est,
      exp(dat_ordered$yi[j] - 1.96 * se),
      exp(dat_ordered$yi[j] + 1.96 * se)
    ),
    pos = 2,
    cex = 0.75
  )
}

# Subgroup headings and subgroup random effects
if (has_subgroups) {
  
  for (j in seq_along(exp_names)) {
    
    d <- exp_list[[exp_names[j]]]
    k <- nrow(d)
    
    if (k > 0) {
      
      r_header <- header_rev[j]
      r_studies <- r_header - seq_len(k)
      r_re <- min(r_studies) - 1
      
      
      text(
        lxlim,
        r_header,
        outcome_labels[exp_names[j]],
        pos = 4,
        font = 2,
        cex = 0.75
      )
      
      
      if (k >= 2) {
        
        mod <- try(
          rma.mv(
            yi,
            vi,
            random = ~1 | study/row,
            data = d
          ),
          silent = TRUE
        )
        
        if (inherits(mod, "try-error")) {
          mod <- rma.uni(yi, vi, data = d)
        }
        
        
        addpoly(
          mod,
          row = r_re,
          atransf = exp,
          efac = 0.4,
          mlab = ""
        )
        
        text(
          lxlim,
          r_re,
          paste0("Random Effects (k = ", k, ")"),
          pos = 4,
          cex = 0.75
        )
        
        text(
          uxlim,
          r_re,
          sprintf(
            "%.2f [%.2f, %.2f]",
            exp(mod$b),
            exp(mod$ci.lb),
            exp(mod$ci.ub)
          ),
          pos = 2,
          cex = 0.75
        )
      }
    }
  }
}


# Overall random effects row
re_row_final <- lowest_row - 1.2

segments(
  usr[1],
  re_row_final + 0.5,
  usr[2],
  re_row_final + 0.5
)

addpoly(
  model,
  row = re_row_final,
  atransf = exp,
  efac = 0.3,
  mlab = ""
)

text(
  lxlim,
  re_row_final,
  paste0(
    "Random Effects (k = ",
    nrow(dat_ordered),
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.8
)

text(
  uxlim,
  re_row_final,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.8
)


axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

par(xpd = FALSE)

dev.off()
#### NEW FIGURE S4 (OUTCOME SUBHEADINGS, DIFF EXP) ####
condition <- "Conditions"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

outcome_labels <- c(
  "Ideation" = "Suicidal ideation",
  "Self-harm" = "Self-harm",
  "Attempt" = "Suicide attempt",
  "Mortality" = "Suicide mortality",
  "Other" = "Other suicidality"
)

outcome_order <- c(
  "Ideation",
  "Self-harm",
  "Attempt",
  "Mortality",
  "Other"
)

dat <- subset(dat_unadj_suicats, category == condition)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

# Apply desired outcome order
dat$outcome <- factor(
  dat$outcome,
  levels = outcome_order
)

exp_list <- split(dat, dat$outcome, drop = TRUE)
exp_names <- names(exp_list)

has_subgroups <- length(exp_names) > 1


# Overall model
model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(yi, vi, data = dat)
}


# Build plotting order
dat_ordered <- data.frame()
rows <- c()
header_rows <- c()

current_row <- 0

if (!has_subgroups) {
  
  k <- nrow(dat)
  
  for (j in seq_len(k)) {
    current_row <- current_row + 1
    rows <- c(rows, current_row)
  }
  
  dat_ordered <- dat
  
} else {
  
  for (exp in exp_names) {
    
    d <- exp_list[[exp]]
    k <- nrow(d)
    
    if (k > 0) {
      
      current_row <- current_row + 1
      header_rows <- c(header_rows, current_row)
      
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      if (k >= 2) {
        current_row <- current_row + 1
      }
      
      dat_ordered <- rbind(dat_ordered, d)
    }
  }
}

n_total <- current_row

rows_rev <- n_total - rows + 1
header_rev <- n_total - header_rows + 1


# Track lowest occupied row including subgroup summaries
lowest_row <- min(rows_rev)

if (has_subgroups) {
  
  lowest_row <- min(
    lowest_row,
    sapply(seq_along(exp_names), function(j) {
      
      d <- exp_list[[exp_names[j]]]
      k <- nrow(d)
      
      if (k >= 2) {
        
        r_header <- header_rev[j]
        r_studies <- r_header - seq_len(k)
        
        min(r_studies) - 1
        
      } else {
        Inf
      }
    })
  )
}


y_max <- max(c(rows_rev, header_rev))
y_line <- y_max + 0.5


top_padding <- 2
bottom_padding <- 2.5
row_height <- 0.28

plot_height <- (y_max + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_suiout.png"),
  width = 7 * 400,
  height = plot_height * 400,
  res = 400
)

par(
  mar = c(4, 6, 2, 4),
  xpd = NA
)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat_ordered$yi,
  dat_ordered$vi,
  xlim = c(lxlim, uxlim),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  slab = paste(dat_ordered$study, dat_ordered$exposure, sep = ": "),
  ylim = c(-bottom_padding, y_line + top_padding),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  clim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  cex = 0.75,
  efac = 0.3
)

usr <- par("usr")
par(xpd = NA)

# Condition heading
segments(
  usr[1],
  y_line,
  usr[2],
  y_line
)

text(
  lxlim,
  y_line + 0.3,
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  y_line + 0.3,
  "Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)


# Study estimates
for (j in seq_len(nrow(dat_ordered))) {
  
  est <- exp(dat_ordered$yi[j])
  se <- sqrt(dat_ordered$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      est,
      exp(dat_ordered$yi[j] - 1.96 * se),
      exp(dat_ordered$yi[j] + 1.96 * se)
    ),
    pos = 2,
    cex = 0.75
  )
}

# Subgroup headings and subgroup random effects
if (has_subgroups) {
  
  for (j in seq_along(exp_names)) {
    
    d <- exp_list[[exp_names[j]]]
    k <- nrow(d)
    
    if (k > 0) {
      
      r_header <- header_rev[j]
      r_studies <- r_header - seq_len(k)
      r_re <- min(r_studies) - 1
      
      
      text(
        lxlim,
        r_header,
        outcome_labels[exp_names[j]],
        pos = 4,
        font = 2,
        cex = 0.75
      )
      
      
      if (k >= 2) {
        
        mod <- try(
          rma.mv(
            yi,
            vi,
            random = ~1 | study/row,
            data = d
          ),
          silent = TRUE
        )
        
        if (inherits(mod, "try-error")) {
          mod <- rma.uni(yi, vi, data = d)
        }
        
        
        addpoly(
          mod,
          row = r_re,
          atransf = exp,
          efac = 0.4,
          mlab = ""
        )
        
        text(
          lxlim,
          r_re,
          paste0("Random Effects (k = ", k, ")"),
          pos = 4,
          cex = 0.75
        )
        
        text(
          uxlim,
          r_re,
          sprintf(
            "%.2f [%.2f, %.2f]",
            exp(mod$b),
            exp(mod$ci.lb),
            exp(mod$ci.ub)
          ),
          pos = 2,
          cex = 0.75
        )
      }
    }
  }
}


# Overall random effects row
re_row_final <- lowest_row - 1.2

segments(
  usr[1],
  re_row_final + 0.5,
  usr[2],
  re_row_final + 0.5
)

addpoly(
  model,
  row = re_row_final,
  atransf = exp,
  efac = 0.3,
  mlab = ""
)

text(
  lxlim,
  re_row_final,
  paste0(
    "Random Effects (k = ",
    nrow(dat_ordered),
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.8
)

text(
  uxlim,
  re_row_final,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.8
)


axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

par(xpd = FALSE)

dev.off()
#### PH CATS x ALL SUI (ADJUSTED): Outcome Strat - SUPP FIGURE 5 (PNG) ####
get_total_height <- function(categories) {
  heights <- sapply(categories, function(name) {
    dat <- subset(dat_adj_allsui, category == name)
    
    exp_list <- split(dat, dat$exposure)
    exp_names <- names(exp_list)
    
    if (length(exp_names) > 1) {
      total_rows <- 0
      for (exp in exp_names) {
        k <- sum(dat$exposure == exp)
        total_rows <- total_rows + 1 + k + 1
      }
      total_rows + 2
    } else {
      nrow(dat) + 2
    }
  })
  
  ncol <- 2
  nrow_layout <- ceiling(length(categories) / ncol)
  col_ids <- rep(1:ncol, each = nrow_layout)[1:length(categories)]
  col_heights <- split(heights, col_ids)
  
  max(sapply(col_heights, sum))
}

h1 <- get_total_height(cat_groups$part1)
h2 <- get_total_height(cat_groups$part2)

max_height <- max(h1, h2)

make_plot <- function(categories, file_name, total_height_override = NULL) {
  
  out_order <- c("Ideation","Self-harm","Attempt","Mortality","Suicidal behaviours")
  
  heights <- sapply(categories, function(name) {
    dat <- subset(dat_adj_allsui, category == name)
    
    dat$outcome <- factor(dat$outcome,
                          levels = out_order)
    exp_list <- split(dat, dat$outcome, drop = TRUE)
    exp_names <- names(exp_list)
    
    if (length(exp_names) >= 1) {
      total_rows <- 0
      for (exp in exp_names) {
        k <- sum(dat$outcome == exp)
        total_rows <- total_rows + 1 + k + 1   # header + studies + subgroup RE
      }
      total_rows + 2
    } else {
      nrow(dat) + 2
    }
  })
  
  ncol <- 2
  n <- length(categories)
  nrow_layout <- ceiling(n / ncol)
  col_ids <- rep(1:ncol, each = nrow_layout)[1:n]
  col_heights <- split(heights, col_ids)
  col_cumsum <- lapply(col_heights, function(h) cumsum(c(0, h)))
  
  total_height <- if (is.null(total_height_override)) {
    max(sapply(col_heights, sum))
  } else {
    total_height_override
  }
  
  row_height <- 0.25
  
  dpi <- 400
  png(file_name,
      width  = 13 * dpi,
      height = total_height * row_height * dpi,
      res = dpi)
  
  first_plot_done <- FALSE
  
  for (i in seq_along(categories)) {
    
    name <- categories[i]
    dat  <- subset(dat_adj_allsui, category == name)
    
    dat$outcome <- factor(dat$outcome,
                          levels = out_order)
    exp_list <- split(dat, dat$outcome, drop = TRUE)
    
    dat$yi <- as.numeric(dat$yi)
    dat$vi <- as.numeric(dat$vi)
    if (nrow(dat) == 0) next
    
    row <- ((i - 1) %% nrow_layout) + 1
    col <- ceiling(i / nrow_layout)
    
    col_width <- 1 / ncol
    x1 <- (col - 1) * col_width
    x2 <- col * col_width
    
    y_positions <- col_cumsum[[col]]
    if (row == length(y_positions)) next
    
    y1 <- y_positions[row] / total_height
    y2 <- y_positions[row + 1] / total_height
    
    if (is.na(y1) || is.na(y2) || y2 <= y1) next
    
    par(fig = c(x1, x2, 1 - y2, 1 - y1), new = first_plot_done)
    
    exp_list  <- split(dat, dat$outcome, drop = TRUE)
    exp_names <- names(exp_list)
    has_subgroups <- length(exp_names) >= 1
    
    model <- try(rma.mv(yi, vi, random = ~1 | study/row, data = dat), silent = TRUE)
    if (inherits(model, "try-error")) model <- rma.uni(yi, vi, data = dat)
    
    dat_ordered <- data.frame()
    rows <- c()
    header_rows <- c()
    
    current_row <- 0
    text_cex <- 0.7
    
    # ===== BUILD ROW STRUCTURE =====
    if (!has_subgroups) {
      
      k <- nrow(dat)
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      dat_ordered <- dat
      current_row <- current_row + 1   # RE row
      
    } else {
      
      for (exp in exp_names) {
        
        d <- exp_list[[exp]]
        k <- nrow(d)
        
        if (k > 0) {
          
          current_row <- current_row + 1
          header_rows <- c(header_rows, current_row)
          
          for (j in seq_len(k)) {
            current_row <- current_row + 1
            rows <- c(rows, current_row)
          }
          
          if (k >= 2 && length(exp_names) > 1) {
            current_row <- current_row + 1
          }
          
          dat_ordered <- rbind(dat_ordered, d)
        }
      }
    }
    
    if (length(rows) == 0) next
    
    n_total <- current_row
    
    rows_rev   <- n_total - rows + 1 
    header_rev <- n_total - header_rows + 1 
    
    
    # ✅ initialize lowest row tracking
    lowest_row <- min(rows_rev)
    
    y_max <- max(c(rows_rev, header_rev))
    y_line <- y_max + 0.7
    
    lxlim <- -3.5
    uxlim <- 4.5
    
    par(mar = c(1, 2.5, 1, 2.5))
    
    # ===== FOREST =====
    forest(
      dat_ordered$yi,
      dat_ordered$vi,
      xlim = c(lxlim, uxlim),
      at   = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
      ylim = c(-2, y_line + 1.5),
      atransf = exp,
      refline = 0,
      rows = rows_rev,
      slab = paste(dat_ordered$study, dat_ordered$exposure, sep = ": "),
      annotate = FALSE,
      header = FALSE,
      xaxt = "n",
      alim = c(log(0.25), log(15)),
      top = 0,
      xlab = "",
      cex = text_cex
    )
    
    first_plot_done <- TRUE
    
    if (row == length(col_heights[[col]])) {
      axis(1,
           at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
           labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
           cex.axis = text_cex)
    }
    
    usr <- par("usr")
    par(xpd = NA)
    
    segments(usr[1], y_line, usr[2], y_line)
    
    # ===== STUDY TEXT =====
    for (j in seq_len(nrow(dat_ordered))) {
      est <- exp(dat_ordered$yi[j])
      se  <- sqrt(dat_ordered$vi[j])
      
      text(uxlim, rows_rev[j],
           sprintf("%.2f [%.2f, %.2f]",
                   est,
                   exp(dat_ordered$yi[j] - 1.96 * se),
                   exp(dat_ordered$yi[j] + 1.96 * se)),
           pos = 2, cex = text_cex)
    }
    3
    
    # ===== SUBGROUPS =====
    if (has_subgroups) {
      
      for (j in seq_along(exp_names)) {
        
        d <- exp_list[[exp_names[j]]]
        k <- nrow(d)
        
        if (k > 0) {
          
          r_header <- header_rev[j]
          r_studies <- r_header - seq_len(k)
          r_re <- min(r_studies) - 1
          
          text(lxlim, r_header,
               exp_names[j],
               pos = 4, font = 2, cex = text_cex)
          
          if (k >= 2 && length(exp_names) >1) {
            
            mod <- try(rma.mv(yi, vi, random = ~1 | study/row, data = d), silent = TRUE)
            if (inherits(mod, "try-error")) mod <- rma.uni(yi, vi, data = d)
            
            if (!inherits(mod, "try-error")) {
              
              lowest_row <- min(lowest_row, r_re)   # ✅ CRITICAL LINE
              
              addpoly(mod, row = r_re, atransf = exp, efac = 1.4, mlab = "")
              
              text(lxlim, r_re,
                   paste0("Random Effects (k = ", k, ")"),
                   pos = 4, font = 1, cex = text_cex)
              
              text(uxlim, r_re,
                   sprintf("%.2f [%.2f, %.2f]",
                           exp(mod$b), exp(mod$ci.lb), exp(mod$ci.ub)),
                   pos = 2, cex = text_cex)
            }
          }
        }
      }
    }
    
    # ✅ compute AFTER subgroup loop
    re_row_final <- lowest_row - 1
    
    segments(usr[1], re_row_final + 0.5,
             usr[2], re_row_final + 0.5)
    
    # ===== OVERALL RE =====
    k_total <- nrow(dat_ordered)
    
    addpoly(model, row = re_row_final, atransf = exp, efac = 1.5, mlab = "")
    
    text(lxlim, re_row_final,
         paste0("Random Effects (k = ", k_total, ")"),
         pos = 4, font = 2, cex = text_cex)
    
    text(uxlim, re_row_final,
         sprintf("%.2f [%.2f, %.2f]",
                 exp(model$b), exp(model$ci.lb), exp(model$ci.ub)),
         pos = 2, font = 2, cex = text_cex)
    
    # ===== TITLES =====
    text(lxlim, y_line + 0.5, name,
         pos = 4, font = 2, cex = text_cex * 1.2)
    
    text(uxlim, y_line + 0.5, "Adjusted Odds Ratio [95% CI]",
         pos = 2, font = 2, cex = text_cex)
    
    par(xpd = FALSE)
  }
  
  dev.off()
}
categories_all <- c(
  "Asthma","Brain","Cancer","Hormonal","Neurological","Pain","Skin","Other","Injury",
  "HIV","Congenital","Sleep","Inflammatory","Weight","Conditions"
)

cat_groups <- list(
  part1 = categories_all[1:9],
  part2 = categories_all[10:16]
)
make_plot(cat_groups$part1, "SuppFigure5_part1.png", max_height)
make_plot(cat_groups$part2, "SuppFigure5_part2.png", max_height)

#### NEW FIGURE S5 (OUTCOME SUBHEADINGS, ALL SAME EXP) ####
condition <- "HIV"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

outcome_labels <- c(
  "Ideation" = "Suicidal ideation",
  "Self-harm" = "Self-harm",
  "Attempt" = "Suicide attempt",
  "Mortality" = "Suicide mortality",
  "Other" = "Other suicidality"
)

outcome_order <- c(
  "Ideation",
  "Self-harm",
  "Attempt",
  "Mortality",
  "Other"
)

dat <- subset(dat_adj_suicat, category == condition)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

# Apply desired outcome order
dat$outcome <- factor(
  dat$outcome,
  levels = outcome_order
)

exp_list <- split(dat, dat$outcome, drop = TRUE)
exp_names <- names(exp_list)

has_subgroups <- length(exp_names) > 1


# Overall model
model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(yi, vi, data = dat)
}


# Build plotting order
dat_ordered <- data.frame()
rows <- c()
header_rows <- c()

current_row <- 0

if (!has_subgroups) {
  
  k <- nrow(dat)
  
  for (j in seq_len(k)) {
    current_row <- current_row + 1
    rows <- c(rows, current_row)
  }
  
  dat_ordered <- dat
  
} else {
  
  for (exp in exp_names) {
    
    d <- exp_list[[exp]]
    k <- nrow(d)
    
    if (k > 0) {
      
      current_row <- current_row + 1
      header_rows <- c(header_rows, current_row)
      
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      if (k >= 2) {
        current_row <- current_row + 1
      }
      
      dat_ordered <- rbind(dat_ordered, d)
    }
  }
}

n_total <- current_row

rows_rev <- n_total - rows + 1
header_rev <- n_total - header_rows + 1


# Track lowest occupied row including subgroup summaries
lowest_row <- min(rows_rev)

if (has_subgroups) {
  
  lowest_row <- min(
    lowest_row,
    sapply(seq_along(exp_names), function(j) {
      
      d <- exp_list[[exp_names[j]]]
      k <- nrow(d)
      
      if (k >= 2) {
        
        r_header <- header_rev[j]
        r_studies <- r_header - seq_len(k)
        
        min(r_studies) - 1
        
      } else {
        Inf
      }
    })
  )
}


y_max <- max(c(rows_rev, header_rev))
y_line <- y_max + 0.5


top_padding <- 2
bottom_padding <- 2.5
row_height <- 0.28

plot_height <- (y_max + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_suiout_adj.png"),
  width = 7 * 400,
  height = plot_height * 400,
  res = 400
)

par(
  mar = c(4, 6, 2, 4),
  xpd = NA
)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat_ordered$yi,
  dat_ordered$vi,
  xlim = c(lxlim, uxlim),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  slab = dat_ordered$study,
  ylim = c(-bottom_padding, y_line + top_padding),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  clim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  cex = 0.75,
  efac = 0.3
)

usr <- par("usr")
par(xpd = NA)

# Condition heading
segments(
  usr[1],
  y_line,
  usr[2],
  y_line
)

text(
  lxlim,
  y_line + 0.3,
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  y_line + 0.3,
  "Adjusted Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)


# Study estimates
for (j in seq_len(nrow(dat_ordered))) {
  
  est <- exp(dat_ordered$yi[j])
  se <- sqrt(dat_ordered$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      est,
      exp(dat_ordered$yi[j] - 1.96 * se),
      exp(dat_ordered$yi[j] + 1.96 * se)
    ),
    pos = 2,
    cex = 0.75
  )
}

# Subgroup headings and subgroup random effects
if (has_subgroups) {
  
  for (j in seq_along(exp_names)) {
    
    d <- exp_list[[exp_names[j]]]
    k <- nrow(d)
    
    if (k > 0) {
      
      r_header <- header_rev[j]
      r_studies <- r_header - seq_len(k)
      r_re <- min(r_studies) - 1
      
      
      text(
        lxlim,
        r_header,
        outcome_labels[exp_names[j]],
        pos = 4,
        font = 2,
        cex = 0.75
      )
      
      
      if (k >= 2) {
        
        mod <- try(
          rma.mv(
            yi,
            vi,
            random = ~1 | study/row,
            data = d
          ),
          silent = TRUE
        )
        
        if (inherits(mod, "try-error")) {
          mod <- rma.uni(yi, vi, data = d)
        }
        
        
        addpoly(
          mod,
          row = r_re,
          atransf = exp,
          efac = 0.4,
          mlab = ""
        )
        
        text(
          lxlim,
          r_re,
          paste0("Random Effects (k = ", k, ")"),
          pos = 4,
          cex = 0.75
        )
        
        text(
          uxlim,
          r_re,
          sprintf(
            "%.2f [%.2f, %.2f]",
            exp(mod$b),
            exp(mod$ci.lb),
            exp(mod$ci.ub)
          ),
          pos = 2,
          cex = 0.75
        )
      }
    }
  }
}


# Overall random effects row
re_row_final <- lowest_row - 1.2

segments(
  usr[1],
  re_row_final + 0.5,
  usr[2],
  re_row_final + 0.5
)

addpoly(
  model,
  row = re_row_final,
  atransf = exp,
  efac = 0.3,
  mlab = ""
)

text(
  lxlim,
  re_row_final,
  paste0(
    "Random Effects (k = ",
    nrow(dat_ordered),
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.8
)

text(
  uxlim,
  re_row_final,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.8
)


axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

par(xpd = FALSE)

dev.off()
#### NEW FIGURE S5 (OUTCOME SUBHEADINGS, DIFF EXP) ####
condition <- "Conditions"

category_labels <- c(
  "Asthma" = "Asthma",
  "Brain" = "Brain injuries",
  "Cancer" = "Cancer",
  "Congenital" = "Congenital disorders",
  "Diabetes" = "Diabetes",
  "HIV" = "HIV",
  "Hormonal" = "Hormonal disorders",
  "Inflammatory" = "Inflammatory conditions",
  "Injury" = "Injuries",
  "Neurological" = "Neurological conditions",
  "Pain" = "Pain-related conditions",
  "Skin" = "Skin conditions",
  "Sleep" = "Sleep conditions",
  "Weight" = "Weight-related conditions",
  "Other" = "Other conditions",
  "Conditions" = "Conditions (in general)"
)

outcome_labels <- c(
  "Ideation" = "Suicidal ideation",
  "Self-harm" = "Self-harm",
  "Attempt" = "Suicide attempt",
  "Mortality" = "Suicide mortality",
  "Other" = "Other suicidality"
)

outcome_order <- c(
  "Ideation",
  "Self-harm",
  "Attempt",
  "Mortality",
  "Other"
)

dat <- subset(dat_adj_suicat, category == condition)

dat$yi <- as.numeric(dat$yi)
dat$vi <- as.numeric(dat$vi)

# Apply desired outcome order
dat$outcome <- factor(
  dat$outcome,
  levels = outcome_order
)

exp_list <- split(dat, dat$outcome, drop = TRUE)
exp_names <- names(exp_list)

has_subgroups <- length(exp_names) > 1


# Overall model
model <- try(
  rma.mv(
    yi,
    vi,
    random = ~1 | study/row,
    data = dat
  ),
  silent = TRUE
)

if (inherits(model, "try-error")) {
  model <- rma.uni(yi, vi, data = dat)
}


# Build plotting order
dat_ordered <- data.frame()
rows <- c()
header_rows <- c()

current_row <- 0

if (!has_subgroups) {
  
  k <- nrow(dat)
  
  for (j in seq_len(k)) {
    current_row <- current_row + 1
    rows <- c(rows, current_row)
  }
  
  dat_ordered <- dat
  
} else {
  
  for (exp in exp_names) {
    
    d <- exp_list[[exp]]
    k <- nrow(d)
    
    if (k > 0) {
      
      current_row <- current_row + 1
      header_rows <- c(header_rows, current_row)
      
      for (j in seq_len(k)) {
        current_row <- current_row + 1
        rows <- c(rows, current_row)
      }
      
      if (k >= 2) {
        current_row <- current_row + 1
      }
      
      dat_ordered <- rbind(dat_ordered, d)
    }
  }
}

n_total <- current_row

rows_rev <- n_total - rows + 1
header_rev <- n_total - header_rows + 1


# Track lowest occupied row including subgroup summaries
lowest_row <- min(rows_rev)

if (has_subgroups) {
  
  lowest_row <- min(
    lowest_row,
    sapply(seq_along(exp_names), function(j) {
      
      d <- exp_list[[exp_names[j]]]
      k <- nrow(d)
      
      if (k >= 2) {
        
        r_header <- header_rev[j]
        r_studies <- r_header - seq_len(k)
        
        min(r_studies) - 1
        
      } else {
        Inf
      }
    })
  )
}


y_max <- max(c(rows_rev, header_rev))
y_line <- y_max + 0.5


top_padding <- 2
bottom_padding <- 2.5
row_height <- 0.28

plot_height <- (y_max + top_padding + bottom_padding) * row_height

png(
  paste0(condition, "_forest_suiout_adj.png"),
  width = 7 * 400,
  height = plot_height * 400,
  res = 400
)

par(
  mar = c(4, 6, 2, 4),
  xpd = NA
)

lxlim <- -3.5
uxlim <- 4.5

forest(
  dat_ordered$yi,
  dat_ordered$vi,
  xlim = c(lxlim, uxlim),
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  slab = paste(dat_ordered$study, dat_ordered$exposure, sep = ": "),
  ylim = c(-bottom_padding, y_line + top_padding),
  atransf = exp,
  refline = 0,
  rows = rows_rev,
  annotate = FALSE,
  header = FALSE,
  xaxt = "n",
  alim = c(log(0.25), log(15)),
  clim = c(log(0.25), log(15)),
  top = 0,
  xlab = "",
  cex = 0.75,
  efac = 0.3
)

usr <- par("usr")
par(xpd = NA)

# Condition heading
segments(
  usr[1],
  y_line,
  usr[2],
  y_line
)

text(
  lxlim,
  y_line + 0.3,
  category_labels[condition],
  pos = 4,
  font = 2,
  cex = 1
)

text(
  uxlim,
  y_line + 0.3,
  "Adjusted Odds Ratio [95% CI]",
  pos = 2,
  font = 2,
  cex = 0.85
)


# Study estimates
for (j in seq_len(nrow(dat_ordered))) {
  
  est <- exp(dat_ordered$yi[j])
  se <- sqrt(dat_ordered$vi[j])
  
  text(
    uxlim,
    rows_rev[j],
    sprintf(
      "%.2f [%.2f, %.2f]",
      est,
      exp(dat_ordered$yi[j] - 1.96 * se),
      exp(dat_ordered$yi[j] + 1.96 * se)
    ),
    pos = 2,
    cex = 0.75
  )
}

# Subgroup headings and subgroup random effects
if (has_subgroups) {
  
  for (j in seq_along(exp_names)) {
    
    d <- exp_list[[exp_names[j]]]
    k <- nrow(d)
    
    if (k > 0) {
      
      r_header <- header_rev[j]
      r_studies <- r_header - seq_len(k)
      r_re <- min(r_studies) - 1
      
      
      text(
        lxlim,
        r_header,
        outcome_labels[exp_names[j]],
        pos = 4,
        font = 2,
        cex = 0.75
      )
      
      
      if (k >= 2) {
        
        mod <- try(
          rma.mv(
            yi,
            vi,
            random = ~1 | study/row,
            data = d
          ),
          silent = TRUE
        )
        
        if (inherits(mod, "try-error")) {
          mod <- rma.uni(yi, vi, data = d)
        }
        
        
        addpoly(
          mod,
          row = r_re,
          atransf = exp,
          efac = 0.4,
          mlab = ""
        )
        
        text(
          lxlim,
          r_re,
          paste0("Random Effects (k = ", k, ")"),
          pos = 4,
          cex = 0.75
        )
        
        text(
          uxlim,
          r_re,
          sprintf(
            "%.2f [%.2f, %.2f]",
            exp(mod$b),
            exp(mod$ci.lb),
            exp(mod$ci.ub)
          ),
          pos = 2,
          cex = 0.75
        )
      }
    }
  }
}


# Overall random effects row
re_row_final <- lowest_row - 1.2

segments(
  usr[1],
  re_row_final + 0.5,
  usr[2],
  re_row_final + 0.5
)

addpoly(
  model,
  row = re_row_final,
  atransf = exp,
  efac = 0.3,
  mlab = ""
)

text(
  lxlim,
  re_row_final,
  paste0(
    "Random Effects (k = ",
    nrow(dat_ordered),
    ")"
  ),
  pos = 4,
  font = 2,
  cex = 0.8
)

text(
  uxlim,
  re_row_final,
  sprintf(
    "%.2f [%.2f, %.2f]",
    exp(model$b),
    exp(model$ci.lb),
    exp(model$ci.ub)
  ),
  pos = 2,
  font = 2,
  cex = 0.8
)


axis(
  1,
  at = log(c(0.25,0.5,1,1.5,2,3,5,10,15)),
  labels = c("0.25","0.5","1","1.5","2","3","5","10","15"),
  cex.axis = 0.8
)

par(xpd = FALSE)

dev.off()



