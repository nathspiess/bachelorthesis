library(broom)
library(tidyverse)
library(dplyr)
library(readxl)
library(tidyr)
library(stringr)

getwd()
data <- read_xlsx("/Volumes/Macintosh HD - Data/Bachelor Thesis 2025/R-Scripts_Repository/databasis_congr.xlsx")

colnames(data) <- c("ID", "Treatment", "Need for Reform", "Low-Income Workers", "Asset Management Costs")

data <- data %>%
  mutate(Treatment = recode(Treatment,
                            `0` = 1,
                            `1` = 0))

df_long <- data %>%
  pivot_longer(
    cols = c(`Need for Reform`, `Low-Income Workers`, `Asset Management Costs`),
    names_to = "issue",
    values_to = "congruence"
  )

df_avg <- df_long %>%
  group_by(ID, Treatment) %>%
  summarise(
    issue = "Average All Three",
    congruence = mean(congruence, na.rm = TRUE),
    .groups = "drop"
  )

df_combined <- bind_rows(df_long, df_avg)

#Daten zuerst visuell anschauen
df_avg <- df_avg %>%
  mutate(Treatment = recode(Treatment,
                            `0` = 1,
                            `1` = 0))
library(ggplot2)

ggplot(df_avg, aes(x = as.factor(Treatment), y = congruence)) +
  geom_boxplot(fill = "lightblue", alpha = 0.6) +
  geom_jitter(width = 0.1, alpha = 0.4) +
  labs(x = "Treatment", y = "Party Congruence") +
  theme_minimal                                                 #in diesem Plot sieht man, dass sich die aggregierten Mittelwerte in der Kontroll- und Treatment Gruppe unterscheiden, nun muss getestet werden, ob dieser Effekt statistisch signifikant ist. 

t.test(congruence ~ Treatment, data = df_avg)

t_result_avg <- t.test(congruence ~ Treatment, data = df_avg) #prüft, ob sich die Mittelwerte der Variable congruence signifikant zwischen den zwei Gruppen (Treatment = 0 vs. 1) unterscheiden.

df_all <- tidy(t_result_avg) %>%
  mutate(
    issue = "Average All Three",
    N = nrow(df_avg)
  ) %>%
  select(issue, estimate, statistic, parameter, p.value, conf.low, conf.high, N)

results_issues<- df_long %>%
  group_by(issue) %>%
  nest() %>%                            
  # 2) Innerhalb jeder Liste zugleich:
  #    - N berechnen
  #    - t-test durchführenf
  #    - tidy() auf das Ergebnis anwenden
  mutate(
    N     = map_dbl(data, ~ sum(!is.na(.x$congruence) & !is.na(.x$Treatment))),
    test  = map(data, ~ t.test(congruence ~ Treatment,
                               data      = .x,
                               var.equal = FALSE)),
    tid   = map(test, tidy)
  ) %>%
  unnest(tid) %>%
  select(issue, N, estimate, statistic, parameter, p.value, conf.low, conf.high)

final_table <- bind_rows(df_all, results_issues)

results_pretty <- final_table %>%
  mutate(
    diff    = as.character(round(estimate * 100, 1)),
    se_diff = paste0("(", round((estimate / statistic) * 100, 1), ")"),
    N       = as.character(N),  # falls N numerisch ist
    p.value = round(p.value, 5)
  ) %>%
  select(issue, diff, se_diff, N, p.value)

results_wide <- results_pretty %>%
  mutate(across(c(diff, se_diff, p.value, N), as.character)) %>%
  pivot_longer(cols = c(diff, se_diff, p.value, N), names_to = "type", values_to = "value") %>%
  pivot_wider(names_from = issue, values_from = value)

library(knitr)
library(kableExtra)

kable(results_wide,
      format = "latex",
      booktabs = TRUE,
      caption = "Differences of Means Tests by Experiments",
      col.names = c("", "Average All Three", "Need for Reform", "Low-Income Workers", "Asset Management Costs")) %>%
  footnote(general = "Values are differences in means, standard errors in parentheses, and sample sizes below.")

#Nun Tabelle in Latex noch anpassen gemäss Beispiel Table 5

# Für das Ergebnis in einer Tabelle mit Balken

library(xtable)

summary_df <- df_combined %>% 
  group_by(Treatment, issue) %>%
  summarise(
    mean_congruence = mean(congruence) *100,
    se = sd(congruence)/ sqrt(n()) *100,
    .groups = "drop"
  ) %>%
  mutate(
    lower = mean_congruence - 1.96 * se,
    upper = mean_congruence + 1.96 * se
  )

print(summary_df)
summary_df$Treatment <- factor(summary_df$Treatment, levels = c(0, 1), labels = c("Control", "Treatment"))
summary_df$issue <- factor(summary_df$issue, levels = c("Average All Three","Need for Reform","Low-Income Workers","Asset Management Costs"))

install.packages("extrafont")
extrafont::font_import()      # Dauert einige Minuten
extrafont::loadfonts(device = "pdf")

ggplot(summary_df, aes(x = issue, y = mean_congruence, fill = Treatment)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = lower, ymax = upper),
                position = position_dodge(width = 0.8), width = 0.2) +
  labs(
    title = "Policy Congruence by Issue and Treatment Group",
    x = "Issue",
    y = "Percent Congruence with Party Position"
  ) +
  scale_fill_manual(values = c("gray60", "lightblue"),  # z.B. Treatment = grau, Control = schwarz
                    name = "Group",
                    labels = c("Treatment", "Control")) +
  theme_minimal(base_size = 14) +
  theme(
    axis.title.y = element_text(size = 12),
    axis.title.x  = element_text(size = 12),
    plot.title = element_text(size = 13),
    text = element_text(family = "Times New Roman"),
    theme(aspect.ratio = 0.6)
    
  )

