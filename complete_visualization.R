options(repos = c(CRAN = "https://cloud.r-project.org"))

required_packages <- c("readxl", "ggplot2", "dplyr", "tidyr", "reshape2", "gridExtra")

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, quiet = TRUE)
    library(pkg, character.only = TRUE)
  }
}

output_dir <- "c:/HnS/BlinkitRproject/plots"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("✓ Created output directory:", output_dir, "\n")
}

data_file <- "c:/HnS/BlinkitRproject/BlinkIT Grocery Data.xlsx"

cat("\n--- LOADING DATA ---\n")

if (!file.exists(data_file)) {
  stop("Error: File not found at ", data_file)
}

tryCatch({
  data <- readxl::read_excel(data_file)
  cat("✓ Successfully loaded:", data_file, "\n")
  cat("  Dimensions:", nrow(data), "rows x", ncol(data), "columns\n")
}, error = function(e) {
  stop("Error loading file: ", e$message)
})

cat("\nFirst 5 rows of data:\n")
print(head(data, 5))

cat("\n--- DATA CLEANING ---\n")

cat("Missing values before cleaning:\n")
missing_before <- colSums(is.na(data))
print(missing_before[missing_before > 0])

data <- data[rowSums(is.na(data)) != ncol(data), ]

for (col in colnames(data)) {
  if (is.numeric(data[[col]])) {
    data[[col]][is.na(data[[col]])] <- median(data[[col]], na.rm = TRUE)
  } else {
    data[[col]][is.na(data[[col]])] <- "Unknown"
  }
}

cat("✓ Data cleaning completed\n")
cat("  Final dimensions:", nrow(data), "rows x", ncol(data), "columns\n")

cat("\n--- COLUMN TYPE DETECTION ---\n")

numerical_cols <- names(data)[sapply(data, is.numeric)]
categorical_cols <- names(data)[!sapply(data, is.numeric)]

cat("Numerical columns:", length(numerical_cols), "\n")
if (length(numerical_cols) > 0) {
  cat("  ", paste(numerical_cols, collapse = ", "), "\n")
}

cat("Categorical columns:", length(categorical_cols), "\n")
if (length(categorical_cols) > 0) {
  cat("  ", paste(categorical_cols, collapse = ", "), "\n")
}

cat("\n--- DATA PREPARATION FOR VISUALIZATION ---\n")

data <- data %>%
  mutate(across(where(is.character), as.factor))

cat("✓ Data prepared for visualization\n")

cat("\n--- GENERATING PLOTS ---\n")

if (length(numerical_cols) > 0) {
  cat("1. Generating Histogram...\n")
  
  hist_col <- numerical_cols[1]
  
  p_hist <- ggplot(data, aes(x = !!sym(hist_col))) +
    geom_histogram(fill = "#3498db", color = "black", alpha = 0.7) +
    labs(
      title = paste("Distribution of", hist_col),
      x = hist_col,
      y = "Frequency",
      subtitle = "Histogram showing frequency distribution"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "01_histogram.png"),
    plot = p_hist,
    width = 10,
    height = 6,
    dpi = 300
  )
  cat("   ✓ Saved: 01_histogram.png\n")
} else {
  cat("   ⚠ Skipped: No numerical columns found\n")
}

if (length(numerical_cols) > 0) {
  cat("2. Generating Density Plot...\n")
  
  density_col <- numerical_cols[1]
  
  p_density <- ggplot(data, aes(x = !!sym(density_col))) +
    geom_density(fill = "#2ecc71", alpha = 0.6, color = "#27ae60") +
    labs(
      title = paste("Density Plot of", density_col),
      x = density_col,
      y = "Density",
      subtitle = "Smooth probability density distribution"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "02_density.png"),
    plot = p_density,
    width = 10,
    height = 6,
    dpi = 300
  )
  cat("   ✓ Saved: 02_density.png\n")
} else {
  cat("   ⚠ Skipped: No numerical columns found\n")
}

if (length(numerical_cols) > 0 && length(categorical_cols) > 0) {
  cat("3. Generating Boxplot...\n")
  
  num_col <- numerical_cols[1]
  cat_col <- categorical_cols[1]
  
  if (nlevels(data[[cat_col]]) > 10) {
    data_plot <- data %>%
      filter(!!sym(cat_col) %in% names(head(sort(table(data[[cat_col]]), decreasing = TRUE), 10)))
  } else {
    data_plot <- data
  }
  
  p_box <- ggplot(data_plot, aes(x = !!sym(cat_col), y = !!sym(num_col))) +
    geom_boxplot(fill = "#e74c3c", alpha = 0.7, color = "#c0392b") +
    labs(
      title = paste(num_col, "by", cat_col),
      x = cat_col,
      y = num_col,
      subtitle = "Boxplot showing distribution across categories"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "03_boxplot.png"),
    plot = p_box,
    width = 12,
    height = 7,
    dpi = 300
  )
  cat("   ✓ Saved: 03_boxplot.png\n")
} else {
  cat("   ⚠ Skipped: Need both numerical and categorical columns\n")
}

if (length(numerical_cols) >= 2) {
  cat("4. Generating Scatter Plot...\n")
  
  x_col <- numerical_cols[1]
  y_col <- numerical_cols[2]
  
  p_scatter <- ggplot(data, aes(x = !!sym(x_col), y = !!sym(y_col))) +
    geom_point(size = 3, alpha = 0.6, color = "#f39c12") +
    geom_smooth(method = "lm", se = TRUE, color = "#e67e22", alpha = 0.2) +
    labs(
      title = paste(x_col, "vs", y_col),
      x = x_col,
      y = y_col,
      subtitle = "Scatter plot with linear trend line"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "04_scatter.png"),
    plot = p_scatter,
    width = 10,
    height = 7,
    dpi = 300
  )
  cat("   ✓ Saved: 04_scatter.png\n")
} else {
  cat("   ⚠ Skipped: Need at least 2 numerical columns\n")
}

if (length(categorical_cols) > 0) {
  cat("5. Generating Bar Chart...\n")
  
  bar_col <- categorical_cols[1]
  
  data_plot <- data %>%
    group_by(!!sym(bar_col)) %>%
    summarise(count = n(), .groups = 'drop') %>%
    arrange(desc(count))
  
  if (nrow(data_plot) > 10) {
    data_plot <- head(data_plot, 10)
  }
  
  p_bar <- ggplot(data_plot, aes(x = reorder(!!sym(bar_col), -count), y = count)) +
    geom_bar(stat = "identity", fill = "#9b59b6", alpha = 0.8, color = "#8e44ad") +
    labs(
      title = paste("Frequency Distribution of", bar_col),
      x = bar_col,
      y = "Count",
      subtitle = "Bar chart showing category frequencies"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "05_bar_chart.png"),
    plot = p_bar,
    width = 12,
    height = 7,
    dpi = 300
  )
  cat("   ✓ Saved: 05_bar_chart.png\n")
} else {
  cat("   ⚠ Skipped: No categorical columns found\n")
}

if (length(categorical_cols) > 0) {
  cat("6. Generating Pie Chart...\n")
  
  pie_col <- categorical_cols[1]
  
  data_pie <- data %>%
    group_by(!!sym(pie_col)) %>%
    summarise(count = n(), .groups = 'drop') %>%
    arrange(desc(count)) %>%
    slice_head(n = 8)
  
  data_pie <- data_pie %>%
    mutate(
      percentage = round(count / sum(count) * 100, 1),
      label = paste0(!!sym(pie_col), "\n(", percentage, "%)")
    )
  
  p_pie <- ggplot(data_pie, aes(x = "", y = count, fill = !!sym(pie_col))) +
    geom_bar(stat = "identity", width = 1, color = "white", linewidth = 1.2) +
    coord_polar(theta = "y") +
    labs(
      title = paste("Distribution of", pie_col),
      subtitle = "Pie chart showing category proportions"
    ) +
    theme_minimal() +
    theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      axis.title = element_blank(),
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50"),
      legend.position = "right"
    )
  
  ggsave(
    filename = file.path(output_dir, "06_pie_chart.png"),
    plot = p_pie,
    width = 10,
    height = 8,
    dpi = 300
  )
  cat("   ✓ Saved: 06_pie_chart.png\n")
} else {
  cat("   ⚠ Skipped: No categorical columns found\n")
}

if (length(numerical_cols) > 0 && length(categorical_cols) > 0) {
  cat("7. Generating Violin Plot...\n")
  
  num_col <- numerical_cols[1]
  cat_col <- categorical_cols[1]
  
  if (nlevels(data[[cat_col]]) > 10) {
    data_plot <- data %>%
      filter(!!sym(cat_col) %in% names(head(sort(table(data[[cat_col]]), decreasing = TRUE), 10)))
  } else {
    data_plot <- data
  }
  
  p_violin <- ggplot(data_plot, aes(x = !!sym(cat_col), y = !!sym(num_col), fill = !!sym(cat_col))) +
    geom_violin(alpha = 0.6) +
    geom_boxplot(width = 0.2, alpha = 0.8) +
    labs(
      title = paste("Distribution Comparison:", num_col, "by", cat_col),
      x = cat_col,
      y = num_col,
      subtitle = "Violin plot with boxplot overlay"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "none",
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "07_violin_plot.png"),
    plot = p_violin,
    width = 12,
    height = 7,
    dpi = 300
  )
  cat("   ✓ Saved: 07_violin_plot.png\n")
} else {
  cat("   ⚠ Skipped: Need both numerical and categorical columns\n")
}

if (length(categorical_cols) >= 2) {
  cat("8. Generating Grouped Bar Chart...\n")
  
  cat_col_1 <- categorical_cols[1]
  cat_col_2 <- categorical_cols[2]
  
  data_grouped <- data %>%
    group_by(!!sym(cat_col_1), !!sym(cat_col_2)) %>%
    summarise(count = n(), .groups = 'drop')
  
  cat_1_top <- names(head(sort(table(data[[cat_col_1]]), decreasing = TRUE), 6))
  cat_2_top <- names(head(sort(table(data[[cat_col_2]]), decreasing = TRUE), 6))
  
  data_grouped <- data_grouped %>%
    filter(!!sym(cat_col_1) %in% cat_1_top & !!sym(cat_col_2) %in% cat_2_top)
  
  p_grouped <- ggplot(data_grouped, aes(x = !!sym(cat_col_1), y = count, fill = !!sym(cat_col_2))) +
    geom_bar(stat = "identity", position = "dodge", color = "black", alpha = 0.8) +
    labs(
      title = paste("Comparison of", cat_col_2, "across", cat_col_1),
      x = cat_col_1,
      y = "Count",
      fill = cat_col_2,
      subtitle = "Grouped bar chart for multi-category comparison"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "08_grouped_bar.png"),
    plot = p_grouped,
    width = 12,
    height = 7,
    dpi = 300
  )
  cat("   ✓ Saved: 08_grouped_bar.png\n")
} else if (length(categorical_cols) >= 1 && length(numerical_cols) >= 1) {
  cat("8. Generating Grouped Bar Chart (Numeric by Category)...\n")
  
  num_col <- numerical_cols[1]
  cat_col <- categorical_cols[1]
  
  data_grouped <- data %>%
    group_by(!!sym(cat_col)) %>%
    summarise(
      mean_val = mean(!!sym(num_col), na.rm = TRUE),
      sd_val = sd(!!sym(num_col), na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    arrange(desc(mean_val)) %>%
    slice_head(n = 10)
  
  p_grouped <- ggplot(data_grouped, aes(x = reorder(!!sym(cat_col), mean_val), y = mean_val, fill = !!sym(cat_col))) +
    geom_bar(stat = "identity", alpha = 0.8, color = "black") +
    geom_errorbar(aes(ymin = mean_val - sd_val, ymax = mean_val + sd_val), width = 0.2) +
    labs(
      title = paste("Mean", num_col, "by", cat_col),
      x = cat_col,
      y = paste("Mean", num_col),
      subtitle = "Bar chart with error bars"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "none",
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "08_grouped_bar.png"),
    plot = p_grouped,
    width = 12,
    height = 7,
    dpi = 300
  )
  cat("   ✓ Saved: 08_grouped_bar.png\n")
} else {
  cat("   ⚠ Skipped: Need at least 2 categorical columns (or 1 categorical + 1 numerical)\n")
}

if (length(numerical_cols) >= 2) {
  cat("9. Generating Heatmap (Correlation Matrix)...\n")
  
  corr_data <- data[, numerical_cols] %>%
    cor(use = "complete.obs")
  
  corr_melted <- melt(corr_data)
  
  p_heatmap <- ggplot(corr_melted, aes(x = Var1, y = Var2, fill = value)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = round(value, 2)), color = "black", size = 3) +
    scale_fill_gradient2(
      low = "#3498db",
      mid = "white",
      high = "#e74c3c",
      midpoint = 0,
      limits = c(-1, 1),
      name = "Correlation"
    ) +
    labs(
      title = "Correlation Matrix Heatmap",
      x = "Variables",
      y = "Variables",
      subtitle = "Pearson correlation coefficients"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
      axis.text.y = element_text(hjust = 1),
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "09_heatmap.png"),
    plot = p_heatmap,
    width = 10,
    height = 8,
    dpi = 300
  )
  cat("   ✓ Saved: 09_heatmap.png\n")
} else {
  cat("   ⚠ Skipped: Need at least 2 numerical columns\n")
}

if (length(numerical_cols) >= 1 && nrow(data) > 1) {
  cat("10. Generating Line Plot (Trend Analysis)...\n")
  
  num_col <- numerical_cols[1]
  
  plot_data <- data %>%
    mutate(row_index = row_number()) %>%
    select(row_index, !!sym(num_col))
  
  if (nrow(plot_data) > 500) {
    plot_data <- plot_data %>%
      mutate(row_bin = cut(row_index, breaks = 100)) %>%
      group_by(row_bin) %>%
      summarise(
        row_index = mean(row_index),
        !!sym(num_col) := mean(!!sym(num_col), na.rm = TRUE),
        .groups = 'drop'
      )
  }
  
  p_line <- ggplot(plot_data, aes(x = row_index, y = !!sym(num_col))) +
    geom_line(color = "#1abc9c", linewidth = 1, alpha = 0.7) +
    geom_point(color = "#16a085", size = 2, alpha = 0.6) +
    geom_smooth(method = "loess", se = TRUE, color = "#e74c3c", alpha = 0.2) +
    labs(
      title = paste("Trend Analysis of", num_col),
      x = "Sequence",
      y = num_col,
      subtitle = "Line plot with LOESS smoothing curve"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50")
    )
  
  ggsave(
    filename = file.path(output_dir, "10_line_plot.png"),
    plot = p_line,
    width = 12,
    height = 6,
    dpi = 300
  )
  cat("   ✓ Saved: 10_line_plot.png\n")
} else {
  cat("   ⚠ Skipped: Need numerical data for trend analysis\n")
}

cat("\n--- SUMMARY STATISTICS ---\n")

cat("\nDataset Overview:\n")
cat("  Total Rows:", nrow(data), "\n")
cat("  Total Columns:", ncol(data), "\n")

cat("\nNumerical Summary:\n")
if (length(numerical_cols) > 0) {
  print(summary(data[, numerical_cols]))
} else {
  cat("  No numerical columns found\n")
}

cat("\nCategorical Summary:\n")
if (length(categorical_cols) > 0) {
  for (col in categorical_cols) {
    cat("  ", col, ":", nlevels(data[[col]]), "levels\n")
  }
} else {
  cat("  No categorical columns found\n")
}

cat("\n")
cat("╔════════════════════════════════════════════════════════════════════╗\n")
cat("║                                                                    ║\n")
cat("║        ✓ All plots generated successfully!                         ║\n")
cat("║        ✓ Output folder:", output_dir, "\n")
cat("║                                                                    ║\n")
cat("╚════════════════════════════════════════════════════════════════════╝\n")

cat("\nGenerated Files:\n")
generated_files <- list.files(output_dir, pattern = "\\.png$")
if (length(generated_files) > 0) {
  for (i in seq_along(generated_files)) {
    cat("  ", i, ". ", generated_files[i], "\n", sep = "")
  }
} else {
  cat("  No PNG files found\n")
}

cat("\nScript execution completed at:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
