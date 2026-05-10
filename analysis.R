# ============================================================
# Environmental Innovation Analysis
# Final reproducible pipeline for the term paper
# ============================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(Hmisc)
  library(corrplot)
  library(broom)
  library(lmtest)
  library(sandwich)
  library(car)
  library(MASS)
  library(flextable)
  library(gt)
})

# ------------------------------------------------------------
# Helpers
# ------------------------------------------------------------

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)

first_existing_path <- function(paths) {
  existing <- paths[file.exists(paths)]
  if (length(existing) == 0) {
    return(NA_character_)
  }
  existing[[1]]
}

safe_write_docx <- function(ft, path) {
  tryCatch(
    {
      save_as_docx(ft, path = path)
      message("Saved: ", path)
    },
    error = function(e) {
      warning("Could not save DOCX file ", path, ": ", e$message)
    }
  )
}

sig_stars <- function(p) {
  ifelse(
    p < 0.001, "***",
    ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))
  )
}

format_coef <- function(est, se, p) {
  sprintf("%.3f (%.3f)%s", est, se, sig_stars(p))
}

extract_robust_coefs <- function(model) {
  robust <- coeftest(model, vcov. = vcovHC(model, type = "HC3"))
  tibble(
    term = rownames(robust),
    estimate = robust[, 1],
    std.error = robust[, 2],
    statistic = robust[, 3],
    p.value = robust[, 4],
    formatted = format_coef(robust[, 1], robust[, 2], robust[, 4])
  )
}

build_model_table <- function(model_a, model_b, variable_order, labels, caption, out_stem) {
  coefs_a <- extract_robust_coefs(model_a) %>%
    dplyr::select(term, Model1 = formatted)

  coefs_b <- extract_robust_coefs(model_b) %>%
    dplyr::select(term, Model2 = formatted)

  table_df <- full_join(coefs_a, coefs_b, by = "term") %>%
    filter(term %in% variable_order) %>%
    mutate(term = factor(term, levels = variable_order)) %>%
    arrange(term)

  table_df$Variable <- unname(labels[as.character(table_df$term)])
  table_df <- table_df %>% dplyr::select(Variable, Model1, Model2)

  summary_rows <- tibble(
    Variable = c("N", "R²", "Adjusted R²", "ΔR²", "F-statistic"),
    Model1 = c(
      as.character(nobs(model_a)),
      sprintf("%.3f", summary(model_a)$r.squared),
      sprintf("%.3f", summary(model_a)$adj.r.squared),
      "",
      sprintf("%.2f", summary(model_a)$fstatistic[1])
    ),
    Model2 = c(
      as.character(nobs(model_b)),
      sprintf("%.3f", summary(model_b)$r.squared),
      sprintf("%.3f", summary(model_b)$adj.r.squared),
      sprintf("%.3f", summary(model_b)$r.squared - summary(model_a)$r.squared),
      sprintf("%.2f", summary(model_b)$fstatistic[1])
    )
  )

  final_table <- bind_rows(table_df, summary_rows)

  ft <- flextable(final_table) %>%
    autofit() %>%
    theme_booktabs() %>%
    align(j = 2:3, align = "center", part = "all") %>%
    set_caption(caption)

  safe_write_docx(ft, file.path(project_dir, paste0(out_stem, ".docx")))
  write_csv(final_table, file.path(project_dir, paste0(out_stem, ".csv")))

  final_table
}

# ------------------------------------------------------------
# Data loading
# ------------------------------------------------------------

analysis_dataset_path <- first_existing_path(c(
  file.path(project_dir, "final_analysis_dataset.csv"),
  "C:/Users/Enayat Hussain/Downloads/final_analysis_dataset.csv"
))

full_dataset_path <- first_existing_path(c(
  file.path(project_dir, "final_data_with_all_controls.csv"),
  "C:/Users/Enayat Hussain/Downloads/final_data_with_all_controls.csv"
))

if (is.na(analysis_dataset_path) && is.na(full_dataset_path)) {
  stop(
    "Could not find either 'final_analysis_dataset.csv' or ",
    "'final_data_with_all_controls.csv'. Place one of them in the project folder ",
    "or in Downloads."
  )
}

if (!is.na(analysis_dataset_path)) {
  final_data <- read_csv(analysis_dataset_path, show_col_types = FALSE)
  message("Loaded analysis dataset: ", analysis_dataset_path)
} else {
  raw_data <- read_csv(full_dataset_path, show_col_types = FALSE)
  message("Loaded raw dataset: ", full_dataset_path)

  final_data <- raw_data %>%
    mutate(
      startup_age = jahr - gr_jahr,
      firm_size = bes_l + bes_m + bes_h,
      team_dummy = if_else(team == "ja", 1, 0),
      pd_dummy = if_else(pd == "ja", 1, 0),
      rd_activity = if_else(fue == "ja, kontinuierlich", 1, 0),
      education = case_when(
        abschluss == "kein Abschluss" ~ 0,
        abschluss == "Lehre/Fachschule" ~ 1,
        abschluss == "Meister/Beamter/Berufsakademie" ~ 2,
        abschluss == "Hochschule" ~ 3,
        TRUE ~ NA_real_
      ),
      industry = case_when(
        branche %in% c("HTW", "NTW") ~ "Manufacturing",
        branche %in% c("Software", "wissDL") ~ "Knowledge Services",
        branche %in% c("KDL", "uebr_uDL", "TDL", "STW") ~ "Other Services",
        branche == "Handel" ~ "Trade",
        TRUE ~ "Other"
      )
    ) %>%
    dplyr::select(
      openness, conscientiousness,
      breadth_score, quality_score,
      startup_age, firm_size, team_dummy, education,
      rd_activity, pd_dummy, industry
    )

  write_csv(final_data, file.path(project_dir, "final_analysis_dataset.csv"))
  message("Saved reconstructed analysis dataset to project folder.")
}

# ------------------------------------------------------------
# Data preparation
# ------------------------------------------------------------

required_vars <- c(
  "breadth_score", "quality_score", "openness", "conscientiousness",
  "startup_age", "firm_size", "team_dummy", "education",
  "rd_activity", "pd_dummy", "industry"
)

missing_vars <- setdiff(required_vars, names(final_data))
if (length(missing_vars) > 0) {
  stop("Missing required variables: ", paste(missing_vars, collapse = ", "))
}

final_data <- final_data %>%
  mutate(
    across(
      c(
        breadth_score, quality_score, openness, conscientiousness,
        startup_age, firm_size, team_dummy, education,
        rd_activity, pd_dummy
      ),
      as.numeric
    ),
    industry = factor(
      industry,
      levels = c("Trade", "Knowledge Services", "Manufacturing", "Other Services", "Other")
    )
  )

# Use one consistent complete-case sample for all reported analyses.
# The term paper reports N = 1,419 after complete-case filtering.
analysis_data <- final_data %>%
  dplyr::select(all_of(required_vars)) %>%
  na.omit() %>%
  mutate(
    openness_c = openness - mean(openness, na.rm = TRUE)
  )

message("Final complete-case sample size: ", nrow(analysis_data))
if (nrow(analysis_data) != 1419) {
  warning(
    "The reconstructed sample size is ", nrow(analysis_data),
    ", but the term paper reports N = 1,419. Check the source dataset and filtering."
  )
}

# ------------------------------------------------------------
# Table 1: Descriptive statistics
# ------------------------------------------------------------

table1_vars <- c(
  "breadth_score", "quality_score", "openness", "conscientiousness",
  "startup_age", "firm_size", "team_dummy", "education",
  "rd_activity", "pd_dummy"
)

table1 <- map_dfr(table1_vars, function(v) {
  vec <- analysis_data[[v]]
  tibble(
    Variable = v,
    N = sum(!is.na(vec)),
    Mean = mean(vec, na.rm = TRUE),
    SD = sd(vec, na.rm = TRUE),
    Min = min(vec, na.rm = TRUE),
    Max = max(vec, na.rm = TRUE)
  )
}) %>%
  mutate(
    Variable = dplyr::recode(
      Variable,
      breadth_score = "Environmental Innovation Breadth",
      quality_score = "Environmental Innovation Quality",
      openness = "Openness to Experience",
      conscientiousness = "Conscientiousness",
      startup_age = "Startup Age (years)",
      firm_size = "Firm Size (employees)",
      team_dummy = "Team-based Startup (1 = Yes)",
      education = "Founder Education (0-3)",
      rd_activity = "R&D Activity (1 = Yes)",
      pd_dummy = "Product Innovation (1 = Yes)"
    ),
    Group = case_when(
      Variable %in% c("Environmental Innovation Breadth", "Environmental Innovation Quality") ~ "Dependent Variables",
      Variable %in% c("Openness to Experience", "Conscientiousness") ~ "Independent Variables",
      TRUE ~ "Control Variables"
    )
  ) %>%
  relocate(Group, Variable) %>%
  mutate(across(c(Mean, SD, Min, Max), ~ round(.x, 2)))

write_csv(table1, file.path(project_dir, "Table1_Descriptives.csv"))

table1_gt <- table1 %>%
  gt(groupname_col = "Group") %>%
  tab_header(
    title = md("**Table 1. Descriptive Statistics**"),
    subtitle = md(paste0("*N = ", nrow(analysis_data), "*"))
  ) %>%
  fmt_number(columns = c(N, Mean, SD, Min, Max), decimals = 2)

tryCatch(
  {
    gtsave(table1_gt, file.path(project_dir, "Table1_Descriptives.png"))
    message("Saved: Table1_Descriptives.png")
  },
  error = function(e) {
    warning("Could not save Table1 PNG: ", e$message)
  }
)

# ------------------------------------------------------------
# Table 2: Correlation matrix
# ------------------------------------------------------------

cor_vars <- analysis_data %>%
  dplyr::select(
    openness, conscientiousness, breadth_score, quality_score,
    startup_age, firm_size, team_dummy, education, rd_activity, pd_dummy
  )

cor_result <- rcorr(as.matrix(cor_vars), type = "pearson")
correlations <- cor_result$r
p_values <- cor_result$P

create_cor_table <- function(cor_mat, p_mat) {
  n <- nrow(cor_mat)
  result <- matrix("", n, n)

  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i > j) {
        result[i, j] <- paste0(sprintf("%.2f", cor_mat[i, j]), sig_stars(p_mat[i, j]))
      } else if (i == j) {
        result[i, j] <- "—"
      }
    }
  }

  variable_labels <- c(
    "1. Openness", "2. Conscientiousness", "3. Breadth", "4. Quality",
    "5. Startup age", "6. Firm size", "7. Team (0/1)",
    "8. Education (0-3)", "9. R&D activity (0/1)", "10. Product innovation (0/1)"
  )

  data.frame(
    Variable = variable_labels,
    `1` = result[, 1], `2` = result[, 2], `3` = result[, 3], `4` = result[, 4],
    `5` = result[, 5], `6` = result[, 6], `7` = result[, 7], `8` = result[, 8],
    `9` = result[, 9], `10` = result[, 10],
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

cor_table <- create_cor_table(correlations, p_values)
write_csv(cor_table, file.path(project_dir, "Table2_Correlations.csv"))

png(file.path(project_dir, "Correlation_Plot.png"), width = 900, height = 900)
corrplot(
  correlations,
  method = "color",
  type = "lower",
  addCoef.col = "black",
  number.cex = 0.7,
  tl.col = "black",
  tl.srt = 45,
  tl.cex = 0.9,
  diag = FALSE,
  mar = c(0, 0, 2, 0)
)
dev.off()

# ------------------------------------------------------------
# H1: Openness -> Environmental Innovation Breadth
# ------------------------------------------------------------

model1_h1 <- lm(
  breadth_score ~ conscientiousness + firm_size + team_dummy +
    education + rd_activity + pd_dummy + industry,
  data = analysis_data
)

model2_h1 <- lm(
  breadth_score ~ conscientiousness + openness_c + firm_size +
    team_dummy + education + rd_activity + pd_dummy + industry,
  data = analysis_data
)

png(file.path(project_dir, "Model2_H1_QQplot.png"), width = 900, height = 700)
qqnorm(residuals(model2_h1))
qqline(residuals(model2_h1), col = "red", lwd = 2)
title("Q-Q Plot of H1 Model 2 Residuals")
dev.off()

png(file.path(project_dir, "Model2_H1_Residuals_vs_Fitted.png"), width = 900, height = 700)
plot(model2_h1, which = 1)
title("Residuals vs Fitted Values - H1 Model 2")
dev.off()

order_vars_h1 <- c(
  "conscientiousness",
  "firm_size",
  "team_dummy",
  "education",
  "rd_activity",
  "pd_dummy",
  "industryManufacturing",
  "industryKnowledge Services",
  "industryOther Services",
  "industryOther",
  "openness_c"
)

labels_h1 <- c(
  conscientiousness = "Conscientiousness",
  firm_size = "Firm size",
  team_dummy = "Team (0/1)",
  education = "Education (0-3)",
  rd_activity = "R&D activity (0/1)",
  pd_dummy = "Product innovation (0/1)",
  industryManufacturing = "Industry: Manufacturing",
  `industryKnowledge Services` = "Industry: Knowledge Services",
  `industryOther Services` = "Industry: Other Services",
  industryOther = "Industry: Other",
  openness_c = "Openness (centered)"
)

table3_final <- build_model_table(
  model1_h1,
  model2_h1,
  order_vars_h1,
  labels_h1,
  "Table 3. Hierarchical OLS Regression Results - H1: Openness -> Environmental Innovation Breadth",
  "Table3_H1_Results"
)

# ------------------------------------------------------------
# H2: Conscientiousness -> Environmental Innovation Quality
# ------------------------------------------------------------

model1_h2 <- lm(
  quality_score ~ breadth_score + openness + firm_size + team_dummy +
    education + rd_activity + pd_dummy + industry,
  data = analysis_data
)

model2_h2 <- lm(
  quality_score ~ breadth_score + openness + conscientiousness +
    firm_size + team_dummy + education + rd_activity + pd_dummy + industry,
  data = analysis_data
)

order_vars_h2 <- c(
  "breadth_score",
  "openness",
  "conscientiousness",
  "firm_size",
  "team_dummy",
  "education",
  "rd_activity",
  "pd_dummy",
  "industryManufacturing",
  "industryKnowledge Services",
  "industryOther Services",
  "industryOther"
)

labels_h2 <- c(
  breadth_score = "Breadth (control)",
  openness = "Openness",
  conscientiousness = "Conscientiousness",
  firm_size = "Firm size",
  team_dummy = "Team (0/1)",
  education = "Education (0-3)",
  rd_activity = "R&D activity (0/1)",
  pd_dummy = "Product innovation (0/1)",
  industryManufacturing = "Industry: Manufacturing",
  `industryKnowledge Services` = "Industry: Knowledge Services",
  `industryOther Services` = "Industry: Other Services",
  industryOther = "Industry: Other"
)

table4_final <- build_model_table(
  model1_h2,
  model2_h2,
  order_vars_h2,
  labels_h2,
  "Table 4. Hierarchical OLS Regression Results - H2: Conscientiousness -> Environmental Innovation Quality",
  "Table4_H2_Results"
)

png(file.path(project_dir, "Model2_H2_QQplot.png"), width = 900, height = 700)
qqnorm(residuals(model2_h2))
qqline(residuals(model2_h2), col = "red", lwd = 2)
title("Q-Q Plot of H2 Model 2 Residuals")
dev.off()

png(file.path(project_dir, "Model2_H2_Residuals_vs_Fitted.png"), width = 900, height = 700)
plot(model2_h2, which = 1)
title("Residuals vs Fitted Values - H2 Model 2")
dev.off()

# ------------------------------------------------------------
# Robustness checks
# ------------------------------------------------------------

ols_h1_row <- extract_robust_coefs(model2_h1) %>% filter(term == "openness_c")
ols_h2_row <- extract_robust_coefs(model2_h2) %>% filter(term == "conscientiousness")

pois_h1 <- glm(
  breadth_score ~ conscientiousness + openness + firm_size +
    team_dummy + education + rd_activity + pd_dummy + industry,
  family = poisson,
  data = analysis_data
)

disp_h1 <- sum(residuals(pois_h1, type = "pearson")^2) / pois_h1$df.residual
if (disp_h1 > 1.5) {
  robust_h1_model <- glm.nb(
    breadth_score ~ conscientiousness + openness + firm_size +
      team_dummy + education + rd_activity + pd_dummy + industry,
    data = analysis_data
  )
  robust_h1_type <- "Negative Binomial"
} else {
  robust_h1_model <- pois_h1
  robust_h1_type <- "Poisson"
}

pois_h2 <- glm(
  quality_score ~ conscientiousness + breadth_score + openness +
    firm_size + team_dummy + education + rd_activity + pd_dummy + industry,
  family = poisson,
  data = analysis_data
)

disp_h2 <- sum(residuals(pois_h2, type = "pearson")^2) / pois_h2$df.residual
if (disp_h2 > 1.5) {
  robust_h2_model <- glm.nb(
    quality_score ~ conscientiousness + breadth_score + openness +
      firm_size + team_dummy + education + rd_activity + pd_dummy + industry,
    data = analysis_data
  )
  robust_h2_type <- "Negative Binomial"
} else {
  robust_h2_model <- pois_h2
  robust_h2_type <- "Poisson"
}

robust_h1_row <- tidy(robust_h1_model) %>% filter(term == "openness")
robust_h2_row <- tidy(robust_h2_model) %>% filter(term == "conscientiousness")

robustness_table <- tibble(
  Hypothesis = c("H1: Openness -> Breadth", "H2: Conscientiousness -> Quality"),
  OLS = c(
    sprintf("b = %.3f, p = %.3f", ols_h1_row$estimate, ols_h1_row$p.value),
    sprintf("b = %.3f, p = %.3f", ols_h2_row$estimate, ols_h2_row$p.value)
  ),
  Alternative = c(
    sprintf("%s: b = %.3f, p = %.3f", robust_h1_type, robust_h1_row$estimate, robust_h1_row$p.value),
    sprintf("%s: b = %.3f, p = %.3f", robust_h2_type, robust_h2_row$estimate, robust_h2_row$p.value)
  ),
  Consistent = c(
    ifelse(sign(ols_h1_row$estimate) == sign(robust_h1_row$estimate), "Yes", "No"),
    ifelse(sign(ols_h2_row$estimate) == sign(robust_h2_row$estimate), "Yes", "No")
  )
)

write_csv(robustness_table, file.path(project_dir, "Robustness_Comparison.csv"))

# ------------------------------------------------------------
# Console summary
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("Analysis completed successfully.\n")
cat("Project folder:", project_dir, "\n")
cat("Final complete-case sample size:", nrow(analysis_data), "\n")
cat("H1 openness estimate (robust OLS):", sprintf("%.3f", ols_h1_row$estimate), "\n")
cat("H2 conscientiousness estimate (robust OLS):", sprintf("%.3f", ols_h2_row$estimate), "\n")
cat("Files created:\n")
cat(" - final_analysis_dataset.csv (if reconstructed)\n")
cat(" - Table1_Descriptives.csv\n")
cat(" - Table2_Correlations.csv\n")
cat(" - Table3_H1_Results.csv/.docx\n")
cat(" - Table4_H2_Results.csv/.docx\n")
cat(" - Correlation_Plot.png\n")
cat(" - Model2_H1_QQplot.png\n")
cat(" - Model2_H1_Residuals_vs_Fitted.png\n")
cat(" - Model2_H2_QQplot.png\n")
cat(" - Model2_H2_Residuals_vs_Fitted.png\n")
cat(" - Robustness_Comparison.csv\n")
cat("============================================================\n")
