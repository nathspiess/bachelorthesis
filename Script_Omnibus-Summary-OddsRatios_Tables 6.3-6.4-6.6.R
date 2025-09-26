#OMNIBUS TESTS OF MODEL COEFFICIENTS (table 6.3) + MODEL SUMMARY (table 6.4) + ODDS RATIOS (table 6.6)

library(readxl)
library(broom)
library(tidyverse)
library(gtsummary)
library(dplyr)
library(readxl)
library(tidyr)
library(stringr)
library(stargazer) #don't forget to cite!!

data <- read_xlsx("/Volumes/Macintosh HD - Data/Bachelor Thesis 2025/Data_Survey/df_h2testing.xlsx") #Df mit allen 102 Respondents, die ich im Experiment ausgewertet habe (H1)

#create dataframe to code the knowledge-questions

spalten <- c("id", "random", "Q446638", "Q363023", "Q446640", "Q495322", "Q495323", "Q495341", "Q495342", "Q495343", "Q495344")
alte_labels <- attributes(data)$variable.labels
print(alte_labels)
neue_labels <- alte_labels[c(1,9,18,19,20,21,22,49,50,53,56)]
antworten <- data %>%
  dplyr::select(all_of(spalten))
attributes(antworten)$variable.labels <- neue_labels

rm(alte_labels, neue_labels, spalten)

colnames(antworten) <- c("id", "treatment", "pension_benefits", "convertion_rate",
                         "pension", "assets", "insured_salary", "age", "sex", "education_level", "income")

antworten <- antworten %>% 
  mutate(treatment = recode(treatment, "2" = 0, "1" = 1))

antworten$age <- 2025 - antworten$age  #age in years umwandeln

antworten$education_level <- dplyr::recode(antworten$education_level,
                                           "Keine" = 1,
                                           "Obligatorische Schule" = 2,
                                           "Berufslehre, Berufsschule oder Berufsmittelschule" = 3,
                                           "Matura, Berufsmatura" = 4,
                                           "Höhere Fach-/Berufsausbildung (z.B. eidg. Fachausweis, Meisterdiplom)" = 5,
                                           "Fachhochschule, Pädagogische Hochschule" = 6,
                                           "Universität / ETH"= 7)

unique(antworten$income)
table(antworten[, 10]) # 8 haben keine Angabe gemacht
antworten$income <- dplyr::recode(antworten$income,
                                  "weniger als CHF 2'000"= 1,
                                  "CHF 2'000 - CHF 3'999" = 2,
                                  "CHF 4'000 - CHF 5'999" = 3,
                                  "CHF 6'000 - CHF 7'999" = 4,
                                  "CHF 8'000 - CHF 9'999" = 5,
                                  "CHF 10'000 oder mehr" = 6) # "keine Angabe" wird nun automatisch in NA verwandelt

richtige_antworten <- list(
  "pension_benefits" = "Das Obligatorium betrifft diejenigen, die in die 2. Säule einzahlen müssen.",
  "convertion_rate" = "Für das obligatorische und überobligatorische Guthaben können unterschiedliche Umwandlungssätze gelten.",
  "pension" = "Wer heute in Rente geht, erhält im Durchschnitt bereits mehr Geld aus der 2. Säule (BVG) als aus der 1. Säule (AHV).",
  "assets" = "Das Pensionskassenguthaben gehört zu meinem eigenen Vermögen bzw. ist mein Erspartes.",
  "insured_salary" = "Es gibt einen Unterschied zwischen dem mit dem Arbeitgeber vereinbarten Bruttolohn und dem versicherten Lohn in der 2. Säule."
)

#Codierung
antworten$pension_benefits <- ifelse(antworten$pension_benefits == "Das Obligatorium betrifft diejenigen, die in die 2. Säule einzahlen müssen.", 1, 0)
antworten$convertion_rate <- ifelse(antworten$convertion_rate == "Für das obligatorische und überobligatorische Guthaben können unterschiedliche Umwandlungssätze gelten.", 1, 0)
antworten$pension <- ifelse(antworten$pension == "Wer heute in Rente geht, erhält im Durchschnitt bereits mehr Geld aus der 2. Säule (BVG) als aus der 1. Säule (AHV).", 1, 0)
antworten$assets <- ifelse(antworten$assets == "Das Pensionskassenguthaben gehört zu meinem eigenen Vermögen bzw. ist mein Erspartes.", 1, 0)
antworten$insured_salary <- ifelse(antworten$insured_salary == "Es gibt einen Unterschied zwischen dem mit dem Arbeitgeber vereinbarten Bruttolohn und dem versicherten Lohn in der 2. Säule.", 1, 0)

#Index für issue-specific understanding
#--------------------------------------------------------

antworten$knowledge_index <- rowSums(antworten[, c("pension_benefits", "convertion_rate","pension", "assets", "insured_salary")], na.rm = TRUE)

antworten$knowledge_prop <- rowMeans(antworten[, c("pension_benefits", "convertion_rate","pension", "assets", "insured_salary")], na.rm = TRUE)


#Nun muss ich eine Spalte mit der abhängigen Variabel "party_congruence" haben, dafür das dataset "databasis_congr.xlsx" laden
#-------------------------------------------------------------------------------------------------------------------------------------------------
df_congr <- read_xlsx("/Volumes/Macintosh HD - Data/Bachelor Thesis 2025/R-Scripts_Repository/databasis_congr.xlsx")

colnames(df_congr) <- c("id", "Treatment", "Need_for_Reform", "LowIncome_Workers", "Asset_Management_Costs")

identical(df_congr$id, antworten$id) #muss TRUE ergeben für den nächsten Schritt
identical(df_congr$Treatment, antworten$treatment)

antworten <- merge(
  antworten,
  df_congr[, c("id","Need_for_Reform", "LowIncome_Workers", "Asset_Management_Costs")],
  by = "id",
  all.x = TRUE
)

antworten <- transform(
  antworten,
  treatment = factor(treatment, levels = c(0,1), labels = c("Control","Treatment")),
  knowledge_c = scale(knowledge_prop, center = TRUE, scale = FALSE)
)

data <- antworten %>%
  dplyr::select(id, treatment, age, sex, education_level, income, knowledge_prop, knowledge_c, Need_for_Reform, LowIncome_Workers, Asset_Management_Costs)
colnames(data) <- c("id", "treatment", "age", "sex", "education_level", "income", "knowledge_prop", "knowledge_c","policy_congruence_NFR", "policy_congruence_LIW", "policy_congruence_AMC")
data <- na.omit(data)

model_Costs <- glm(policy_congruence_AMC ~ treatment + knowledge_prop + treatment * knowledge_prop + age + sex +
                     education_level + income,
                   data = data, family = binomial)
model_lowIncome <- glm(LowIncome_Workers ~ treatment + knowledge_c + treatment * knowledge_c  + age + sex +
                         education_level + income,
                       data = antworten, family = binomial)
model_reform <- glm(Need_for_Reform ~ treatment + knowledge_c + treatment * knowledge_c + age + sex +
                      education_level + income,
                    data = antworten, family = binomial)


#Signifikanz des Regressionsmodelles anhand von Omnibus-Test testen -------- (table 6.3 in paper)
#-------------------------------------------------------------------------------------------------------------------

modelchi_l <- model_lowIncome$null.deviance - model_lowIncome$deviance
chidf_l <- model_lowIncome$df.null - model_lowIncome$df.residual
chisqp_l <- 1-pchisq(modelchi_l, chidf_l)

modelchi_c <- model_Costs$null.deviance - model_Costs$deviance
chidf_c <- model_Costs$df.null - model_Costs$df.residual
chisqp_c <- 1-pchisq(modelchi_c, chidf_c)

modelchi_r <- model_reform$null.deviance - model_reform$deviance
chidf_r  <- model_reform$df.null - model_reform$df.residual
chisqp_r  <- 1-pchisq(modelchi_r, chidf_r)

m  <- model_lowIncome          # Vollmodell

mf     <- model.frame(m)                       # genau die Zeilen des Vollmodells
resp   <- names(mf)[1]                         # Name der abhängigen Variablen
form0  <- as.formula(paste(resp, "~ 1"))

m0 <- glm(form0, family = binomial, data = mf) # Nullmodell auf *gleichem* N
anova(m0, m, test = "Chisq")   

omnibus <- function(m){
  LR <- m$null.deviance - m$deviance
  df <- m$df.null - m$df.residual
  p  <- pchisq(LR, df, lower.tail = FALSE)
  m0 <- update(m, . ~ 1)
  R2 <- 1 - as.numeric(logLik(m)) / as.numeric(logLik(m0))
  data.frame(
    LR_chisq = LR, df = df, p_value = p,
    McFadden_R2 = R2,
    AIC = AIC(m),
    row.names = NULL
  )
}

models <- list(
  "Need for Reform"        = model_reform,
  "Low Income Workers"     = model_lowIncome,
  "Asset Management Costs" = model_Costs
)

do.call(rbind, lapply(models, omnibus))

library(dplyr)

omnibus_row <- function(m, label){
  LR <- m$null.deviance - m$deviance          # χ²
  df <- m$df.null - m$df.residual             # Freiheitsgrade
  p  <- pchisq(LR, df, lower.tail = FALSE)    # p-Wert
  tibble(
    Modell        = label,
    `Chi-Quadrat` = round(LR, 3),
    df            = df,
    `Sig.`        = ifelse(p < .001, "< .001", sprintf("%.3f", p))
  )
}

tab_omnibus <- bind_rows(
  omnibus_row(model_reform,    "Need for Reform"),
  omnibus_row(model_lowIncome, "Low Income Workers"),
  omnibus_row(model_Costs,     "Asset Management Costs")
)

tab_omnibus

knitr::kable(tab_omnibus, booktabs = TRUE,  caption = "Omnibus-Tests der Modellkoeffizienten")


library(knitr)
library(kableExtra)

latex_tab <- kbl(
  tab_omnibus,
  format  = "latex",
  booktabs = TRUE,
  caption = "Omnibus-Tests der Modellkoeffizienten",
  label   = "tab:omnibus",
  align   = "lccc"          # Spaltenausrichtung optional anpassen
) |>
  kable_styling(latex_options = c("hold_position","striped"))

cat(latex_tab)                             
writeLines(latex_tab, "omnibus_table.tex") # -> Datei speichern

#Gütemasse (Pseudo R-Quadrate anstatt die -2LogLikelihood-Werte) ---- table 6.4 Model Summary
#-------------------------------------------------------------------------------------------------------------------
n <- length(model_Costs$residuals)                                    #92 Residuen weil 92 Beobachtungen
R2cs_costs <- 1-exp((model_Costs$deviance - model_Costs$null.deviance)/n)   #das Cox & Snell R-Quadrat (Achtung die Werte gehen nur von 0-0.75 also sind tendenziell kleiner als die R-Quadrat Werte)
R2n_costs <- R2cs_costs/(1-exp(-(model_Costs$null.deviance/n)))

R2cs_li <- 1-exp((model_lowIncome$deviance - model_lowIncome$null.deviance)/n)   
R2n_li <- R2cs_li/(1-exp(-(model_lowIncome$null.deviance/n)))

R2cs_r <- 1-exp((model_reform$deviance - model_reform$null.deviance)/n)   
R2n_r <- R2cs_r/(1-exp(-(model_reform$null.deviance/n)))

logLik(model_Costs)
ll_costs <- -2*logLik(model_Costs)

logLik(model_lowIncome)
ll_li <- -2*logLik(model_lowIncome)

logLik(model_reform)
ll_r <- -2*logLik(model_reform)

library(sjPlot)

tab_models <- tibble(
  Model = c("AMC", "LIW"),
  `-2 Log-Likelihood` = c(ll_costs, ll_li),
  `Cox & Snell R²`    = c(R2cs_costs, R2cs_li),
  `Nagelkerke R²`     = c(R2n_costs, R2n_li)
)

tab_models

library(gt)

tab_models %>%
  gt() %>%
  tab_header(title = "Model Summary") %>%
  fmt_number(columns = 2:4, decimals = 3)

library(knitr)
library(kableExtra)
latex_tab <- kbl(
  tab_models,
  format  = "latex",
  booktabs = TRUE,
  caption = "Model Summary",
  label   = "tab:omnibus",
  align   = "lccc"          # Spaltenausrichtung optional anpassen
) |>
  kable_styling(latex_options = c("hold_position","striped"))
cat(latex_tab)                             

#Odds Ratios mit Signifikanzsternchen ---- table 6.6 in paper -----
#-------------------------------------------------------------------------------------
library(rms)
rmsmodel <- lrm(policy_congruence_AMC ~ treatment + knowledge_prop + knowledge_prop * treatment + age + sex + education_level + income,
                data = data, x=TRUE, y=TRUE)
rmsmodel
round(exp(coef(rmsmodel)),3)

library(broom)

tab_or <- tidy(model_Costs, conf.int = TRUE, exponentiate = TRUE) |>
  dplyr::mutate(
    change_in_odds_pct = (estimate - 1) * 100
  ) |>
  dplyr::select(term,
                OR = estimate,
                conf.low, conf.high,
                p.value,
                change_in_odds_pct)

tab_or

#Tabelle erstellen
library(dplyr)
library(purrr)
library(tidyr)

mods <- list(
  "AMC" = model_Costs,
  "LIW"     = model_lowIncome,
  "NFR"        = model_reform
)

# ---- Helferfunktionen ----
or_term <- function(mod, term, delta = 1){
  b  <- coef(mod)[term]; V <- vcov(mod)
  est <- b * delta
  se  <- sqrt(V[term, term]) * abs(delta)
  tibble(OR = exp(est),
         lo = exp(est - 1.96 * se),
         hi = exp(est + 1.96 * se))
}

or_treat_given_k <- function(mod, k){
  t <- "treatmentTreatment"
  i <- "knowledge_prop:treatmentTreatment"
  b <- coef(mod); V <- vcov(mod)
  est <- b[t] + k*b[i]
  var <- V[t,t] + (k^2)*V[i,i] + 2*k*V[t,i]
  se  <- sqrt(var)
  tibble(row = sprintf("Treatment, if knowledge = %.2f", k),
         OR = exp(est),
         lo = exp(est - 1.96*se),
         hi = exp(est + 1.96*se))
}

# ---- zentrale Build-Funktion ----
build_table <- function(mods){
  kvec <- c(-0.5, -0.25, 0, 0.25, 0.5)  # feste Werte
  
  bind_rows(
    or_term(mod, "knowledge_prop", 0.20) |> mutate(row = "Knowledge (+0.20)"),
    or_term(mod, "treatmentTreatment", 1) |> mutate(row = "Treatment (at mean knowledge)"),
    or_term(mod, "income", 1) |> mutate(row = "Income (+1 step)"),
    or_term(mod, "education_level", 1) |> mutate(row = "Education (+1)"),
    or_term(mod, "age", 10) |> mutate(row = "Age (+10)"),
    or_term(mod, "sexweiblich", 1) |> mutate(row = "Female (vs male)"),
    map_dfr(kvec, ~ or_treat_given_k(mod, .x))
  ) |>
    mutate(OR_CI = sprintf("%.2f [%.2f; %.2f]", OR, lo, hi)) |>
    dplyr::select(row, OR_CI)
}

# ---- Alle Modelle in eine Tabelle ----
tab_or <- imap(mods, ~ build_table(.x) |> mutate(Topic = .y)) |>
  bind_rows() |>
  pivot_wider(names_from = Topic, values_from = OR_CI) |>
  arrange(match(row, build_table(mods[[1]])$row))

tab_or

coef_names <- purrr::map(mods, ~ names(coef(.x)))
purrr::map(coef_names, setdiff, y = coef_names[[1]])

library(knitr)
library(kableExtra)

tab_or %>%
  kable("latex", booktabs = TRUE,
        caption = "Odds Ratios mit 95\\% Konfidenzintervallen") %>%
  kable_styling(latex_options = c("striped", "hold_position"))



