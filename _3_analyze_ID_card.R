library(broom)
library(dotwhisker)
library(dplyr)
library(geodata)
library(ggpattern)
library(ggplot2)
library(haven)
library(RcppTOML)
library(sf)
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

# Read English translation
translations <- read.csv("intermediary/translations.csv")
translation_map <- setNames(translations$en, translations$term)


################
# DESCRIPTIVES #
################

# Correlation
law_admin <- cor(data$Verwaltungstätigkeit, data$`Jur. Hintergrund`, use = "complete.obs", method = "pearson")
print(paste("Pearson correlation between admin tasks and law background:", round(law_admin, 3)))
eid_trends <- cor(data$`eID aktiviert`, data$`Verfolgt Trends`, use = "complete.obs", method = "pearson")
print(paste("Pearson correlation between activated eID and 'follows trends':", round(eid_trends, 3)))

# German barplot
share <- calculate_weighted_shares(data, "Personalausweis")
colors <- c("Ja" = "#6c9c30", "Kenne ich nicht" = "#636463", "Nein" = "#b7182e")
patterns <- c("Ja" = "circle", "Kenne ich nicht" = "none", "Nein" = "stripe")
fname <- file.path(figures_dir, "de_bar-Personalausweis.eps")
make_bar_plot(share, colors, patterns, plot_var, fname, height = 4, width = 3.5)

# English barplot
german_levels <- attr(share$response, "levels")
english_labels <- c("Yes", "Unfamiliar with it", "No")
share <- share %>%
  mutate(response = factor(response,
                           levels = german_levels,
                           labels = english_labels))
colors <- setNames(colors[german_levels], english_labels)
patterns <- setNames(patterns[german_levels], english_labels)
fname <- file.path(figures_dir, "en_bar-Personalausweis.pdf")
make_bar_plot(share, colors, patterns, plot_var, fname, language = "en")

# German map
map_data <- data %>%
  group_by(Bundesland) %>%
  summarize(value = weighted.mean(`eID aktiviert`, w = Gewicht))
map_data$value <- map_data$value * 100
overview <- data %>%
  group_by(Bundesland) %>%
  summarize(weighted_n = sum(Gewicht)) %>%
  left_join(map_data, by = "Bundesland") %>%
  arrange(desc(value))
print(overview)
print(map_data %>% arrange(desc(value)))
germany_sf <- gadm(country = "DEU", level = 1, path = tempdir())
germany_sf <- st_as_sf(germany_sf)
germany_sf <- germany_sf %>%
  left_join(map_data, by = c("NAME_1" = "Bundesland"))
map <- ggplot(germany_sf) +
  geom_sf(aes(fill = value)) +
  scale_fill_viridis_c(
    expand = c(0,0),
    option = "inferno",
    limits = c(min(map_data$value), max(map_data$value)),
    breaks = c(min(map_data$value), pretty(range(map_data$value), n = 2), max(map_data$value)), 
    labels = scales::label_number(accuracy = 0.1)
  ) +
  theme_minimal() +
  labs(fill = "Anteil Ja (in %)") +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  ) +
  coord_sf(expand = FALSE)
fname <- file.path(figures_dir, "de_map-Personalausweis.eps")
ggsave(fname, plot = map, device = "eps")

###############
# REGRESSIONS #
###############

# Formulas
formula1 <- c("Stadt", "Frau", "`Alter > 65`", "`Kinder im HH`", "Migrationshintergrund",
              "Abitur", "Berufstätig", "`HH-Einkommen > 3k€`", "Region", "`Verfolgt Trends`")
formula2 <- c(formula1, c("Verwaltungstätigkeit", "`Jur. Hintergrund`"))

# TABLES
# Run models
f <- paste('`eID aktiviert`', paste(formula1, collapse = " + "), sep=" ~ ")
m1 <- lm(as.formula(f), data = data, weights = Gewicht)
f <- paste('`eID aktiviert`', paste(formula2, collapse = " + "), sep=" ~ ")
m2 <- lm(as.formula(f), data = data, weights = Gewicht)

m1 <- rename_model_terms(m1)
m2 <- rename_model_terms(m2)

# Write table
fname <- file.path(tables_dir, "reg-Personalausweis.tex")
stargazer(m1, m2,
          float = FALSE, out = fname, header = FALSE,
          dep.var.labels = "eID aktiviert", dep.var.caption = "",
          omit.stat = c("f", "ser"), omit.table.layout = "n")

# COEFPLOTS
# Combine data
model_df <- create_model_df(m1, m2, "Alle Antworten", "Nur Berufstätige")
model_df <- model_df %>% filter(term != "(Intercept)")

# Make German plot
fname <- file.path(figures_dir, "de_coefplot-Personalausweis.eps")
make_coef_plot(model_df, fname, horizontal = FALSE)

# Make English plot
model_df <- model_df %>%
  mutate(term = recode(term, !!!translation_map),
         model = recode(model,
                        "Alle Antworten" = "All Responses",
                        "Nur Berufstätige" = "Employed only"))
fname <- file.path(figures_dir, "en_coefplot-Personalausweis.pdf")
make_coef_plot(model_df, fname, horizontal = TRUE, language = "en")
