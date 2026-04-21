library(broom)
library(dotwhisker)
library(dplyr)
library(ggpattern)
library(haven)
library(RcppTOML)
library(stargazer)

################
# PREPARATIONS #
################

source("./intermediary/utils.R")  # provides functions not defined here

# Load configuration
config <- RcppTOML::parseTOML("config.toml")
source_file <- config$directories$input_file
figures_dir <- config$directories$figures_dir
tables_dir <- config$directories$tables_dir

# Read data
data <- read_and_preprocess_data(source_file)
# data <- data %>% filter(Jura != 1)

# Response variables
contract_columns <- c("Zeitungsabo", "Mobilfunkvertrag")
binary_columns <- c("Einverständniserklärung")
mapping <- c("Ja" = 1, "Nein" = 2, "Weiß nicht" = 3)
data <- data %>%
  mutate(  # Common "don't know"
    across(all_of(contract_columns), ~ {
      new_values <- ifelse(`Weiss nicht/ k. A.` == 1, 3, ifelse(. == 0, 2, .))
      attr(new_values, "labels") <- mapping
      new_values
    })
  ) %>%
  mutate(
    across(all_of(binary_columns), ~ {
      out <- .
      attr(out, "labels") <- mapping
      out
    })
  )

# Read English translation
translations <- read.csv("intermediary/translations.csv")
translation_map <- setNames(translations$en, translations$term)

# Define correct answers
correct_yes <- c("Zeitungsabo","Mobilfunkvertrag")
correct_no <- c("Einverständniserklärung")


################
# DESCRIPTIVES #
################

# Correlations
trend_eid <- cor(data$`Verfolgt Trends`, data$`eID aktiviert`, use = "complete.obs", method = "pearson")
print(paste("Pearson correlation between follows trends and eID activated:", round(trend_eid, 3)))

# Descriptive bars
for (plot_var in c(binary_columns, contract_columns)) {
  # Compute re-weighted shares
  shares <- calculate_weighted_shares(data, plot_var)

  # Set colors and patterns
  if (plot_var %in% correct_yes) {
    colors <- c("Ja" = "#6c9c30", "Weiß nicht" = "#636463", "Nein" = "#b7182e")
    patterns <- c("Ja" = "circle", "Weiß nicht" = "none", "Nein" = "stripe")
  } else if (plot_var %in% correct_no) {
    colors <- c("Ja" = "#b7182e", "Weiß nicht" = "#636463", "Nein" = "#6c9c30")
    patterns <- c("Ja" = "stripe", "Weiß nicht" = "none", "Nein" = "circle")
  }

  # Make German bar plot
  fname <- file.path(figures_dir, paste0("de_bar-", plot_var, ".pdf"))
  make_bar_plot(shares, colors, patterns, plot_var, fname)

  # Make English bar plot
  german_levels <- attr(shares$response, "levels")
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

# Bar plot for all contracts
contracts_labels <- c("Ja" = 1, "Weiß nicht" = 3, "Nein" = 2)
data <- data %>%
  mutate(
    Contracts = case_when(
      Zeitungsabo == 3 | Mobilfunkvertrag == 3 | Arbeitsvertrag == 3 | Mietvertrag == 3 ~ 3,
      Zeitungsabo == 1 & Mobilfunkvertrag == 1 & Arbeitsvertrag == 2 & Mietvertrag == 2 ~ 1,
      TRUE ~ 2
    )
  )
attr(data$Contracts, "labels") <- contracts_labels
shares <- calculate_weighted_shares(data, "Contracts")

data <- data %>%
  mutate(
    alwaysyes = case_when(
      Zeitungsabo == 1 | Mobilfunkvertrag == 1 | Arbeitsvertrag == 1 | Mietvertrag == 1 ~ 1,
      TRUE ~ 0
    )
  )


###############
# REGRESSIONS #
###############

controls_full = c("Region", "Land", "Frau", "`Alter < 40`", "`Kinder im HH`",
                  "Migrationshintergrund", "Abitur", "Berufstätig",
                  "`HH-Einkommen < 2k€`", "`Verfolgt Trends`", "`eID aktiviert`")
controls_empl = c(controls_full, c("`Jur. Hintergrund`", "Verwaltungstätigkeit"))

for (col in c(binary_columns, contract_columns)) {
  # Code response variable
  data$Yes <- ifelse(data[[col]] == 1, 1, 0)
  data$No <- ifelse(data[[col]] == 2, 1, 0)

  # Positive regressions
  f_yes <- as.formula(paste("Yes", paste(controls_full, collapse = " + "), sep=" ~ "))
  ols_model_yes <- lm(f_yes, data = data, weights = Gewicht)
  logit_model_yes <- glm(f_yes, data = data, weights = Gewicht, family = binomial(link = ))
  f_yes_e <- as.formula(paste("Yes", paste(controls_empl, collapse = " + "), sep=" ~ "))
  ols_model_yes_e <- lm(f_yes_e, data = data, weights = Gewicht)
  logit_model_yes_e <- glm(f_yes_e, data = data, weights = Gewicht, family = binomial(link = ))

  # Negative regressions
  f_no <- as.formula(paste("No", paste(controls_full, collapse = " + "), sep=" ~ "))
  ols_model_no <- lm(f_no, data = data, weights = Gewicht)
  logit_model_no <- lm(f_no, data = data, weights = Gewicht)
  f_no_e <- as.formula(paste("No", paste(controls_empl, collapse = " + "), sep=" ~ "))
  ols_model_no_e <- lm(f_no_e, data = data, weights = Gewicht)
  logit_model_no_e <- glm(f_no, data = data, weights = Gewicht, family = binomial(link = "logit"))

  # Arrange models
  if (col %in% correct_yes) {
    ols_models = list(ols_model_yes, ols_model_yes_e, ols_model_no, ols_model_no_e)
    logit_models = list(logit_model_yes, logit_model_yes_e, logit_model_no, logit_model_no_e)
  } else {
    ols_models = list(ols_model_no, ols_model_no_e, ols_model_yes, ols_model_yes_e)
    logit_models = list(logit_model_no, logit_model_no_e, logit_model_yes, logit_model_yes_e)
  }

  # Combine models for coefplot
  ols_model_df <- create_model_df(ols_models[[1]], ols_models[[2]], "Alle Antworten", "Nur Berufstätige",
                                  horizontal = col %in% binary_columns)
  ols_model_df <- ols_model_df %>%
    filter(term != "(Intercept)") %>%
    mutate(model = factor(model, levels = if (col %in% binary_columns) unique(model) else rev(unique(model))))

  # Make German plot
  fname <- file.path(figures_dir, paste0("de_coefplot-", col, ".pdf"))
  make_coef_plot(ols_model_df, fname, horizontal = col %in% binary_columns)

  # Make English plot
  ols_model_df <- ols_model_df %>%
    mutate(term = recode(term, !!!translation_map),
           model = recode(model,
                          "Alle Antworten" = "All Responses",
                          "Nur Berufstätige" = "Employed only"))
  fname <- file.path(figures_dir, paste0("en_coefplot-", col, ".pdf"))
  make_coef_plot(ols_model_df, fname, horizontal = col %in% binary_columns,
                 language = "en")

  # Write table
  ols_models <- lapply(ols_models, function(ols_model) rename_model_terms(ols_model, translation_map))
  fname <- file.path(tables_dir, paste0("ols-", col ,".tex"))
  stargazer(ols_models,
            float = FALSE, out = fname, header = FALSE,
            dep.var.caption = c("Answer is:"),
            omit.stat = c("f", "ser"), omit.table.layout = "n")
  logit_models <- lapply(logit_models, function(logit_model) rename_model_terms(logit_model, translation_map))
  fname <- file.path(tables_dir, paste0("logit-", col ,".tex"))
  stargazer(logit_models,
            float = FALSE, out = fname, header = FALSE,
            dep.var.caption = c("Answer is:"),
            omit.stat = c("f", "ser"), omit.table.layout = "n")
}
