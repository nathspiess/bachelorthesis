#Skript für Table S1.3 Effect of Party Cues by Party and Issue (Supporting Information, Brader et al., 2020)

install.packages("tidyverse")
install.packages("kableExtra")
library(readxl)
library(tidyverse)
library(dplyr)
library(tidyr)
library(stringr)
library(knitr)
library(kableExtra)
library(stargazer)

getwd()
setwd("/Volumes/Macintosh HD - Data/Bachelor Thesis 2025/Data_Survey")
data <- read_xlsx("databasis_effects.xlsx")

colnames(data) <- c("ID", "treatment","party", "Need for Reform", "Low-Income Workers", "Asset Management Costs")

data$`Need for Reform`[data$`Need for Reform` == 1] <- 100
data$`Low-Income Workers`[data$`Low-Income Workers` == 1] <- 100
data$`Asset Management Costs`[data$`Asset Management Costs` == 1] <- 100

data <- data %>%
  mutate(treatment = recode(treatment,
                            `0` = 1,
                            `1` = 0))

data$party <- as.factor(data$party)
data$party <- relevel(data$party, ref = "Die Mitte")  # Die Mitte als Referenz

data$Congr_All3 <- rowMeans(data[, c("Need for Reform", "Low-Income Workers", "Asset Management Costs")], na.rm = TRUE)

model_all <- lm(Congr_All3 ~ party * treatment, data = data)
model_Reform <- lm(`Need for Reform` ~ party * treatment, data = data)
model_LowIncomeWorkers <- lm(`Low-Income Workers` ~ party * treatment, data = data)
model_Costs <- lm(`Asset Management Costs` ~ party * treatment, data = data)

summary(model_all)

stargazer(model_all, model_Reform, model_LowIncomeWorkers, model_Costs,
          type = "latex",
          title = "Effect of Party Cues by Party and Issue",
          column.labels = c("All 3", "Need for Reform", "Low-Income Workers", "Asset Management Costs"),
          column.separate = c(1, 1, 1, 1),
          keep.stat = c("n", "rsq"),
          dep.var.caption = "",         # entfernt "Dependent variable:"
          dep.var.labels.include = FALSE,  # keine extra Label-Zeile
          covariate.labels = c("Treatment",
                               "SVP", "EVP", "FDP", "GLP", "Grüne", "SP",
                               "SVPxTreat", "EVPxTreat", "FDPxTreat", "GLPxTreat", "GrünexTreat", "SPxTreat",
                               "Constant"
          ),
          notes = "Dependent variable is congruence with one's preferred party's position (0–100).",
          digits = 3)
## Achtung: in latex folgende packages anfügen: \usepackage{tabularx} und \usepackage[margin=2.5cm]{geometry}
# und dann \begin{tabular}{@{\extracolsep{5pt}}lcccc} ersetzen mit \begin{tabularx}{\textwidth}{XXXXX}, Achtung wieder schliessen mit: \end{tabularx}


#Anstatt vier verschiedene Modelle rechnen, nur eines rechnen (ENTWURF - nicht sicher, ob korrekt, nicht fertig)
#Skript laden bis  zeile 32

data$`Need for Reform`[data$`Need for Reform` == 100] <- 1
data$`Low-Income Workers`[data$`Low-Income Workers` == 100] <- 1
data$`Asset Management Costs`[data$`Asset Management Costs` == 100] <- 1

data_long <- data %>%
  pivot_longer(
    cols = c(`Need for Reform`, `Low-Income Workers`, `Asset Management Costs`),
    names_to = "issue",
    values_to = "congruence"
  )

model_all <- glm(congruence ~ party * treatment, data = data_long, family = binomial)

summary(model_all)

#ATEs berechnen
install.packages("mvtnorm")
install.packages("emmeans")
library(emmeans)

get_em_table <- function(model, thema) {
  emmeans(model, pairwise ~ treatment | party) %>%
    .$contrasts %>%
    as.data.frame() %>%
    mutate(
      stars = case_when(
        p.value < 0.01 ~ "**",
        p.value < 0.05 ~ "*",
        TRUE ~ ""
      ),
      cell = sprintf("%.1f%s\n(%.1f)", estimate, stars, SE),
      Thema = thema
    ) %>%
    select(party, Thema, cell)
}

em_all <- bind_rows(
  get_em_table(model_all, "All 3"),
  get_em_table(model_Reform, "Need for Reform"),
  get_em_table(model_LowIncomeWorkers, "Low-Income Workers"),
  get_em_table(model_Costs, "Asset Management Costs")
)

table_wide <- em_all %>%
  pivot_wider(names_from = Thema, values_from = cell)


library(knitr)
library(kableExtra)

kable(table_wide, format = "latex", booktabs = TRUE, escape = FALSE,
      caption = "Marginal Effects of Party Cues by Party and Issue") %>%
  kable_styling(latex_options = c("hold_position", "striped")) %>%
  add_header_above(c(" " = 1, "Issue" = 4)) %>%
  footnote(general = "Note: Table displays the ATE for all three experiments by party. Standard errors in parentheses. **p < .01; *p < .05.")



