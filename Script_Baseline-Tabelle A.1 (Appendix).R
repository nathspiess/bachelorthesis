#Script to create Baseline-Tabelle A.1 (Appendix)

#load script "Script_Syntax_BalanceTests.R

d <- databasis_balancetests
names(d)
class(d$income)

# Pakete
library(dplyr)
library(tidyr)
library(stringr)
library(gt)

# Einstellungen / Variablenliste
# -----------------------------
# Welche Variablen sollen in die Tabelle?
num_vars  <- c("age", "education_level", "political_interest", 
               "votingfrequency", "income", "job_situation", 
               "self-placement (left-right)")
bin_vars  <- c("gender")   # binärer Faktor (erste Level = Referenz, z.B. "male")
cat_vars  <- c("party")    # kategorial > 2 Stufen
var_labels <- c(
  "age" = "Age",
  "education_level" = "Education Level",
  "political_interest" = "Political Interest",
  "votingfrequency" = "Voting Frequency",
  "income" = "Income",
  "job_situation" = "Job Situation",
  "self-placement (left-right)" = "Ideological self-placement (left-right)",
  "gender" = "Gender (pct. {lvl})",
  "party"  = "{lvl}"
)


# Gruppierung als Faktor (0/1 -> Control/Treatment; bei dir ggf. schon so)
d <- d %>%
  mutate(treatment = factor(treatment, levels = sort(unique(treatment)),
                            labels = c("Control","Treatment")))

# Helfer: Standardfehler
se <- function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))

# -----------------------------
# 1) Numerische Variablen: Mittel + SE
# -----------------------------
num_tab <- if (length(num_vars)) {
  d %>%
    select(all_of(c("treatment", num_vars))) %>%
    pivot_longer(-treatment, names_to = "var", values_to = "val") %>%
    group_by(var, treatment) %>%
    summarise(mean = mean(val, na.rm = TRUE),
              se   = se(val), .groups = "drop") %>%
    mutate(row = var_labels[var] %||% var,
           kind = "num")
} else tibble()

# -----------------------------
# 2) Binäre Faktoren: Prozent (Referenzlevel) + SE
# -----------------------------
bin_tab <- if (length(bin_vars)) {
  tmp <- d %>%
    select(treatment, all_of(bin_vars)) %>%
    pivot_longer(-treatment, names_to = "var", values_to = "val") %>%
    mutate(val = as.factor(val)) %>%
    group_by(var) %>%
    mutate(ref = levels(val)[1]) %>%   # Referenzlevel je Variable merken
    ungroup() %>%
    mutate(ind = as.integer(val == ref))
  
  tmp %>%
    group_by(var, treatment) %>%
    summarise(
      p   = mean(ind, na.rm = TRUE),
      n   = sum(!is.na(ind)),
      ref = dplyr::first(ref),         # <-- ref in die Aggregation mitnehmen
      .groups = "drop"
    ) %>%
    mutate(
      se   = sqrt(p * (1 - p) / n),
      mean = 100 * p,
      row  = str_replace(var_labels[var] %||% var, "\\{lvl\\}", ref),
      kind = "bin"
    ) %>%
    select(row, treatment, mean, se, kind)
} else tibble()
# -----------------------------
# 3) Kategoriale Variablen: Prozent je Kategorie + SE
# -----------------------------
cat_tab <- if (length(cat_vars)) {
  d %>%
    select(all_of(c("treatment", cat_vars))) %>%
    pivot_longer(-treatment, names_to = "var", values_to = "val") %>%
    mutate(val = factor(val)) %>%
    group_by(var, treatment, val) %>%
    summarise(n_cat = sum(!is.na(val)), .groups = "drop_last") %>%
    # n pro Gruppe:
    left_join(d %>% group_by(treatment) %>% summarise(n = n()), by = "treatment") %>%
    ungroup() %>%
    mutate(p  = n_cat / n,
           se = sqrt(p * (1 - p) / n),
           row = str_replace(var_labels[var] %||% var, "\\{lvl\\}", as.character(val)),
           mean = 100 * p,
           se   = 100 * se,
           kind = "cat") %>%
    select(var, treatment, mean, se, row, kind)
} else tibble()

# -----------------------------
# 4) Zusammenführen und ins breite Format
# -----------------------------
all_tab <- bind_rows(num_tab, bin_tab, cat_tab) %>%
  select(row, treatment, mean, se, kind) %>%
  mutate(
    # Rundungen wie im Beispiel: Mittel/Prozent 1 Nachkommastelle, SE 3 Nachkommastellen
    mean_fmt = ifelse(kind == "num",
                      sprintf("%.1f", mean),      # numerisch: Mittel
                      sprintf("%.1f", mean)),     # Prozent ebenfalls 1 Stelle
    se_fmt   = sprintf("%.3f", se)
  ) %>%
  select(row, treatment, mean_fmt, se_fmt) %>%
  pivot_wider(names_from = treatment,
              values_from = c(mean_fmt, se_fmt),
              names_sep = "___") %>%
  # Spalten schöner benennen
  rename(
    `Control_%/Mean`   = `mean_fmt___Control`,
    `Control_se`       = `se_fmt___Control`,
    `Treatment_%/Mean` = `mean_fmt___Treatment`,
    `Treatment_se`     = `se_fmt___Treatment`
  )

# N pro Gruppe (unten als eigene Zeile)
n_row <- d %>%
  count(treatment) %>%
  pivot_wider(names_from = treatment, values_from = n) %>%
  mutate(row = "N") %>%
  transmute(
    row,
    `Control_%/Mean`   = as.character(Control),
    `Control_se`       = "",
    `Treatment_%/Mean` = as.character(Treatment),
    `Treatment_se`     = ""
  )

final_tab <- bind_rows(all_tab, n_row)

# -----------------------------
# 5) Hübsch formatiert 
# -----------------------------

library(knitr)
library(kableExtra)
library(dplyr)

# falls die Spaltenreihenfolge nicht schon so ist:
final_tab_ltx <- final_tab %>%
  select(row, `Control_%/Mean`, `Control_se`, `Treatment_%/Mean`, `Treatment_se`)

kbl(
  final_tab_ltx,
  format    = "latex",
  booktabs  = TRUE,
  align     = c("l","r","r","r","r"),
  col.names = c("Variable", "% / Mean", "SE", "% / Mean", "SE"),
  caption   = "Respondents included in the experiments: Voters of the 7 major parties"
) %>%
  add_header_above(c(" " = 1, "Control" = 2, "Treatment" = 2)) %>%
  kable_styling(latex_options = c("hold_position"), position = "center", font_size = 11) %>%
  footnote(
    general = "\\footnotesize \\textit{Note.} Means for numeric variables and percentages for factors; values shown with standard errors (SE).",
    threeparttable = TRUE,
    escape = FALSE
  )
