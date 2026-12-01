library(tidyverse)

INPUT_CSV <- "growth_data.csv"
OUTPUT_PNG <- "growth_plot.png"

GROUP_ORDER <- c("Control", "Pesticide")

COLOURS <- c(
  "Control" = "blue",
  "Pesticide" = "orange" 
)

FIGURE_SIZE <- c(11, 7) 
DPI <- 300

SHOW_INDIVIDUALS <- TRUE
INDIVIDUAL_ALPHA <- 0.15

ERROR_BAR_WIDTH <- 5


load_data <- function(filename) {
  
  df <- read.csv(filename)
  
  required_columns <- c("group", 
                        "individual", 
                        "time", 
                        "length")
  
  missing <- setdiff(required_columns, names(df))
  
  if (length(missing) > 0) {
    stop(
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ")
      )
    )
  }
  
  df <- df %>%
    arrange(group, individual, time)
  
  return(df)
}


calculate_summary <- function(df) {
  
  summary <- df %>%
    group_by(group, time) %>%
    summarise(
      mean = mean(length, na.rm = TRUE),
      sd = sd(length, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    )
  
  summary$sem <- summary$sd / sqrt(summary$n) 
  
  return(summary)
}


plot_growth <- function(df, summary) {
  
  for (g in GROUP_ORDER) {
    if (!any(df$group == g)) {
     cat("Warning: No data for group '", g, "'\n", sep = "")
    }
  }
  
  df <- df %>% 
    filter(group %in% GROUP_ORDER)
    
  summary <- summary %>% 
    filter(group %in% GROUP_ORDER)
  
  df$group <- factor(df$group, levels = GROUP_ORDER)
  summary$group <- factor(summary$group, levels = GROUP_ORDER)
  
  df$line_id <- interaction(df$group, df$individual)
  
  if (SHOW_INDIVIDUALS) {
    p <- ggplot() +
      geom_line(
        data = df,
        aes(x = time, y = length, colour = group), 
        alpha = INDIVIDUAL_ALPHA,
        linewidth = 0.5,
        show.legend = FALSE
      ) +
    geom_errorbar(
      data = summary,
      aes(x = time, ymin = mean - sem, ymax = mean + sem, colour = group),
      width = ERROR_BAR_WIDTH,
      linewidth = 0.5
    ) +
    geom_line(
      data = summary,
      aes(x = time, y = mean, colour = group),
      linewidth = 1
    ) +
    geom_point(
      data = summary,
      aes(x = time, y = mean, colour = group),
      size = 1.5
    ) +
    labs(
      title = "Growth: Control vs Pesticide",
      x = "Time (days)",
      y = "Length (mm)",
      colour = NULL
    ) +
    theme_bw(base_size = 13) +
    theme(panel.grid = element_line(colour = "grey90"))
}
  
  ggsave(
    OUTPUT_PNG,
    plot = p,
    width = FIGURE_SIZE[1],
    height = FIGURE_SIZE[2],
    dpi = DPI
  )
  
  print(p)
}
  
results <- function() {
df <- load_data(INPUT_CSV)
  
  cat("Loaded", nrow(df), "measurements\n")
  
  cat("\nGroups:\n")
  print(table(df$group))
  
  summary <- calculate_summary(df)
  
  cat("\nSummary statistics:\n")
  print(summary)
  
  plot_growth(df, summary)
  
  cat("\nFigure saved to:", OUTPUT_PNG, "\n")
}

results()