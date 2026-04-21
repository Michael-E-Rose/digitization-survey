library(broom)
library(dotwhisker)
library(dplyr)
library(ggpattern)
library(haven)
library(RcppTOML)
library(stargazer)
library(tools)

################
# PREPARATIONS #
################

source("./intermediary/utils.R")  # provides functions not defined here

create_model_df <- function(model) {
  model_df <- bind_rows(
    tidy(model, conf.int = TRUE, conf.level = 0.90),
  ) %>%
    mutate(
      estimate = estimate * 100,
      conf.low = conf.low * 100,
      conf.high = conf.high * 100
    ) %>%
    mutate(
      color = ifelse(p.value < 0.1, "#ffc080", "#B0B0B0"),
      term = gsub("^Region", "", term),
      term = gsub("`", "", term)
    ) %>%
    mutate(term = factor(term, levels = rev(unique(term))))
  
  return(model_df)
}

make_coef_plot <- function(model_df, file_path, language = "de") {
  # Set labels
  y_label <- "Geschätze Änderung der Wahrscheinlichkeit (in %)"
  x_label <- "Merkmal"
  if (language == "en") {
    y_label <- "Estimated Change in Probability (%)"
    x_label <- "Characteristic"
  }

  # Make plot
  p <- ggplot(model_df, aes(x = term, y = estimate, color = color)) +
    geom_point(position = position_dodge(width = 0.5), size = 3) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                  position = position_dodge(width = 0.5), width = 0.2) +
    geom_hline(yintercept = 0, linetype = "dotted", color = "black", linewidth = 0.5) +
    scale_color_manual(
      values = c("#ffc080" = "#ffc080"),
      breaks = NULL
    ) +
    labs(x = x_label, y = y_label) +
    theme_minimal() +
    coord_flip()
  
  # Save plot
  file_ext <- tools::file_ext(file_path)
  ggsave(file_path, plot = p, device = file_ext, height = 6, width = 5, dpi = 300)
}

# Load configuration
config <- RcppTOML::parseTOML("config.toml")
source_file <- config$directories$input_file
figures_dir <- config$directories$figures_dir
tables_dir <- config$directories$tables_dir

# Read data
data <- read_and_preprocess_data(source_file)

# Response variables
dep_vars <- c("Sicherheitsupdates", "Bankkonto")

# Read English translation
translations <- read.csv("intermediary/translations.csv")
translation_map <- setNames(translations$en, translations$term)


################
# DESCRIPTIVES #
################

# Descriptive bars
for (plot_var in dep_vars) {
  print(plot_var)
  # Compute re-weighted shares
  shares <- calculate_weighted_shares(data, plot_var)

  # Set colors and patterns
  colors <- c("Ja" = "#6c9c30", "Weiß nicht" = "#636463", "Nein" = "#b7182e")
  patterns <- c("Ja" = "circle", "Weiß nicht" = "none", "Nein" = "stripe")

  # Make German bar plot
  fname <- file.path(figures_dir, paste0("de_bar-", plot_var, ".pdf"))
  make_bar_plot(shares, colors, patterns, plot_var, fname)

  # Make English bar plot
  german_levels <- attr(shares$response, "levels")
  print(german_levels)
  english_labels <- c("Yes", "Don't know", "No")
  shares <- shares %>%
    mutate(response = factor(response,
                             levels = german_levels,
                             labels = english_labels))
  colors <- setNames(colors[german_levels], english_labels)
  patterns <- setNames(patterns[german_levels], english_labels)
  fname <- file.path(figures_dir, paste0("en_bar-", plot_var, ".pdf"))
  make_bar_plot(shares, colors, patterns, plot_var, fname, language = "en")
}


###############
# REGRESSIONS #
###############
controls = c("Frau", "`Alter < 40`", "`Kinder im HH`", "Migrationshintergrund",
             "Abitur", "Berufstätig", "`HH-Einkommen > 3k€`", "Stadt",
             "`Verfolgt Trends`", "`eID aktiviert`")

for (col in dep_vars) {
  # Yes model (normal)
  data$Yes <- ifelse(data[[col]] == 1, 1, 0)
  f1 <- paste("Yes", paste(controls, collapse = " + "), sep=" ~ ")
  model1 <- lm(f1, data = data, weights = Gewicht)
  f1_r <- paste(f1, "Region", sep = " + ")
  model1_r <- lm(f1_r, data = data, weights = Gewicht)
  
  # No model
  data$No <- ifelse(data[[col]] == 2, 1, 0)
  f2 <- paste("No", paste(controls, collapse = " + "), sep=" ~ ")
  model2 <- lm(f2, data = data, weights = Gewicht)
  f2_r <- paste(f2, "Region", sep = " + ")
  model2_r <- lm(f2_r, data = data, weights = Gewicht)

  # Don't know model
  data$`Don't know` <- ifelse(data[[col]] == 3, 1, 0)
  f3 <- paste("`Don't know`", paste(controls, collapse = " + "), sep=" ~ ")
  model3 <- lm(f3, data = data, weights = Gewicht)
  f3_r <- paste(f3, "Region", sep = " + ")
  model3_r <- lm(f3_r, data = data, weights = Gewicht)
  
  # Make coefplots
  model_df <- create_model_df(model1)
  model_df <- model_df %>% filter(term != "(Intercept)")
  fname <- file.path(figures_dir, paste0("de_coefplot-", col, ".pdf"))
  make_coef_plot(model_df, fname)
  model_df <- model_df %>%
    mutate(term = recode(term, !!!translation_map))
  fname <- file.path(figures_dir, paste0("en_coefplot-", col, ".pdf"))
  make_coef_plot(model_df, fname, language = "en")

  # Write table
  model1 <- rename_model_terms(model1, translation_map)
  model1_r <- rename_model_terms(model1_r, translation_map)
  model2 <- rename_model_terms(model2, translation_map)
  model2_r <- rename_model_terms(model2_r, translation_map)
  model3 <- rename_model_terms(model3, translation_map)
  model3_r <- rename_model_terms(model3_r, translation_map)
  fname <- file.path(tables_dir, paste0("reg-", col ,".tex"))
  stargazer(model1, model1_r, model2, model2_r, model3, model3_r,
            float = FALSE, out = fname, header = FALSE,
            keep = c(names(model3$coefficients), "Constant"),
            dep.var.caption = c("Answer is:"),
            omit.stat = c("f", "ser"), omit.table.layout = "n",
            add.lines = list(c("Region FE", rep(c("", "\\checkmark"), length.out = 6))))
}
