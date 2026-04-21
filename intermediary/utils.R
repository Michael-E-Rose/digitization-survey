library(tools)


calculate_weighted_shares <- function(data, plot_var, order = c(1, 3, 2), weight_var = "Gewicht") {
  # Extract labels
  label_map <- attr(data[[plot_var]], "labels")
  labels <- names(label_map)[match(order, unname(label_map))]

  # Create shares
  shares <- data %>%
    group_by(response = !!sym(plot_var)) %>%
    summarize(
      weighted_count = sum(!!sym(weight_var), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      response = factor(response, levels = order, labels = labels),
      share = 100 * weighted_count / sum(weighted_count)
    )

  return(shares)
}

create_model_df <- function(model1, model2, label1 = "Model 1", label2 = "Model 2", horizontal = FALSE) {
  model_df <- bind_rows(
    tidy(model1, conf.int = TRUE, conf.level = 0.90) %>% mutate(model = label1),
    tidy(model2, conf.int = TRUE, conf.level = 0.90) %>% mutate(model = label2)
  ) %>%
    mutate(
      estimate = estimate * 100,
      conf.low = conf.low * 100,
      conf.high = conf.high * 100,
      model = factor(model, levels = c(label1, label2))
    ) %>%
    mutate(
      color = case_when(
        model == label1 & p.value < 0.1 ~ "blue",
        model == label2 & p.value < 0.1 ~ "red",
        model == label1 ~ "#B0B0B0",
        model == label2 ~ "#B1B1B1"
      ),
      term = gsub("^Region", "", term),
      term = gsub("`", "", term)
    ) %>%
    mutate(term = factor(term, levels = if (horizontal) unique(term) else rev(unique(term))))

  return(model_df)
}

make_bar_plot <- function(shares, colors, patterns, plot_var, file_path, height = 4, width = 6, language = "de") {
  # Set labels
  y_label <- "Anteil der Antworten (in %)"
  if (language == "en") {
    y_label <- "Share of Responses (%)"
  }

  # Create bar plot
  p <- ggplot(shares, aes(x = response, y = share, fill = response, pattern = response)) +
    geom_bar_pattern(
      stat = "identity",
      pattern_fill = "#d9d9d9",
      pattern_size = 0.01,
      pattern_density = 0.3
    ) +
    scale_fill_manual(values = colors) +
    scale_pattern_manual(values = patterns) +
    labs(x = NULL, y = y_label) +
    theme_minimal() +
    theme(
      legend.position = "none",
      panel.grid.major.x = element_blank(),
      panel.grid.minor.y = element_blank(),
      axis.text.x = element_text(face = "bold", color = "black", size = 16),
      axis.text.y = element_text(size = 12),
      axis.title.y = element_text(size = 18),
      axis.title.x = element_text(size = 18)
    ) +
    scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, by = 5),
      expand = c(0, 0)
    )

  # Save plot
  file_ext <- tools::file_ext(file_path)
  ggsave(file_path, plot = p, device = file_ext, height = height, width = width)
}

make_coef_plot <- function(model_df, file_path, horizontal = FALSE, language = "de") {
  # Set labels
  y_label <- "Geschätze Änderung der Wahrscheinlichkeit (in %)"
  x_label <- "Merkmal"
  legend_title <- "Modell:"
  if (language == "en") {
    y_label <- "Estimated Change in Probability (%)"
    x_label <- "Characteristic"
    legend_title <- "Model:"
  }
  legend_labels <- unique(model_df$model[model_df$color %in% c("blue", "red")])

  # Make plot
  p <- ggplot(model_df, aes(x = term, y = estimate, color = color, group = model)) +
    geom_point(position = position_dodge(width = 0.5), size = 3) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                  position = position_dodge(width = 0.5), width = 0.2) +
    geom_hline(yintercept = 0, linetype = "dotted", color = "black", linewidth = 0.5) +
    labs(x = x_label, y = y_label, color = legend_title) +
    scale_color_manual(
      values = c("blue" = "blue", "red" = "red"),
      labels = legend_labels,
      breaks = c("blue", "red")
    ) +
    theme_minimal() +
    theme(
      legend.position = "top",
      legend.background = element_rect(fill = "white", color = "black", linewidth = 0.25),
      legend.text = element_text(size = 8),
      legend.title = element_text(size = 9)
    )

  # Flip plot or tilt labels
  if (horizontal) {
    p <- p + theme(axis.text.x = element_text(angle = 45, hjust = 1))
    width = 9
  } else {
    p <- p + coord_flip()
    width = 5
  }

  # Save plot
  file_ext <- tools::file_ext(file_path)
  ggsave(file_path, plot = p, device = file_ext, height = 6, width = width, dpi = 300)
}

read_and_preprocess_data <- function(file_path) {
  # Read data
  data <- read_sav(file_path)

  # Label the columns
  labels <- sapply(data, function(col) attr(col, "label"))
  colnames(data) <- ifelse(!is.na(labels) & labels != "", labels, colnames(data))
  data <- data %>%
    rename(
      Einverständniserklärung = 1,
      Sicherheitsupdates = 2,
      Kontaktierung = 3,
      Bankkonto = 4,
      Personalausweis = 10,
      Jura = 11,
      Verwaltung = 12,
      Einkommen = 25,
      Trends = 29,
      Region = 30
    )
  
  # Fix typo in value labels: "Weiss nicht" -> "Weiß nicht"
  data <- data %>%
    mutate(across(everything(), function(col) {
      lbl <- attr(col, "labels")
      if (!is.null(lbl)) {
        names(lbl) <- gsub("Weiss nicht", "Wei\u00df nicht", names(lbl))
        attr(col, "labels") <- lbl
      }
      col
    }))

  # Replace some values
  region_levels <- attr(data$Region, "labels")
  region_labels <- gsub(" \\(.*\\)", "", names(region_levels))
  land_levels <- attr(data$Bundesland, "labels")
  land_labels <- gsub("³", "ü", names(land_levels))
  data <- data %>%
    mutate(
      `Kinder im HH` = ifelse(`Kinder im HH bis 15 Jahre` == 5, 0, 1),
      Bundesland = factor(Bundesland, levels = land_levels, labels = land_labels),
      Region = factor(Region, levels = region_levels, labels = region_labels),
      Ausländer = ifelse(`deutsche Staatsangeh÷rigkeit` == 1, 0, 1)
    )
  
  # Sort factors
  data <- data %>%
    mutate(
      Region = factor(Region, levels = sort(levels(Region))),
      Bundesland = factor(Bundesland, levels = sort(levels(Bundesland)))
    )
  
  # Generate variables
  data <- data %>%
    mutate(
      Migrationshintergrund = ifelse(Migrationshintergrund == 1, 1, 0),
      Ledig = ifelse(Familienstand %in% c(1, 4), 1, 0),
      `Verfolgt Trends` = ifelse(Trends == 1, 1, 0),
      Frau = ifelse(Geschlecht == 2, 1, 0),
      Land = ifelse(`Ortsgr÷sse` %in% c(1, 2), 1, 0),
      Stadt = ifelse(`Ortsgr÷sse` %in% c(4, 5), 1, 0),
      Abitur = ifelse(`Schulbildung Befragter` %in% c(4, 5), 1, 0),
      Mieter = ifelse(`Wohnverhõltnis` == 3, 1, 0),
      `HH-Einkommen < 2k€` = ifelse(Einkommen %in% c(1, 2, 3, 4), 1, 0),
      `HH-Einkommen > 3k€` = ifelse(Einkommen %in% c(7, 8, 9, 10), 1, 0),
      `In Ausbildung` = ifelse(`Berufstõtigkeit Befragter` %in% c(6, 7), 1, 0),
      Berufstätig = ifelse(`Berufstõtigkeit Befragter` %in% c(1, 2), 1, 0),
      `Alter < 40` = ifelse(Alter < 40, 1, 0),
      `Alter > 65` = ifelse(Alter > 65, 1, 0),
      `eID aktiviert` = ifelse(Personalausweis == 1, 1, 0),
      `Jur. Hintergrund` = ifelse(Jura == 2, 0, Jura),
      Verwaltungstätigkeit = ifelse(Verwaltung == 2, 0, Verwaltung),
    )

  return(data)
}

rename_model_terms <- function(model, translation_map = NULL) {
  # Clean term labels
  terms <- attr(model$terms, "term.labels")
  cleaned_terms <- gsub("`", "", gsub("^Region", "", terms))
  if (!is.null(translation_map)) {
    translated_terms <- recode(cleaned_terms, !!!translation_map)
  } else {
    translated_terms <- cleaned_terms
  }
  attr(model$terms, "term.labels") <- translated_terms

  # Clean coefficient names
  coef_names <- names(model$coefficients)
  cleaned_coef_names <- gsub("`", "", gsub("^Region", "", coef_names))
  if (!is.null(translation_map)) {
    translated_coef_names <- recode(cleaned_coef_names, !!!translation_map)
  } else {
    translated_coef_names <- cleaned_coef_names
  }
  names(model$coefficients) <- translated_coef_names

  # Update column names in the model matrix
  colnames(model$model) <- gsub("`", "", gsub("^Region", "", colnames(model$model)))
  return(model)
}
