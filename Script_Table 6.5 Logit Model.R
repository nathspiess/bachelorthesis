#Auf Multikollinearität testen

#Modelle in Tabellenform darstellen ------TABLE 7.5 in paper------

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
df_congr <- read_xlsx("/Volumes/Macintosh HD - Data/Bachelor Thesis 2025/Data_Survey/databasis_congr.xlsx")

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


#Modelle in Tabellenform darstellen ------TABLE 6.5 in paper------

lupia_stats <- function(m, thr = 0.5) {
  mf <- model.frame(m)
  y  <- model.response(mf)
  if (is.factor(y)) {
    y <- as.integer(y == levels(y)[2])  # zweites Level als "1"
  } else if (is.logical(y)) {
    y <- as.integer(y)
  } else {
    y <- as.integer(y)
  }
  p    <- predict(m, type = "response")
  yhat <- as.integer(p >= thr)
  pct  <- mean(yhat == y) * 100
  
  list(
    begin_ll = as.numeric(logLik(update(m, . ~ 1))),
    end_ll   = as.numeric(logLik(m)),
    pct_corr = pct
  )
}

s1 <- lupia_stats(model_Costs)
s2 <- lupia_stats(model_lowIncome)
s3 <- lupia_stats(model_reform)


beg_ll <- c(sprintf("%.3f", s1$begin_ll), sprintf("%.3f", s2$begin_ll), sprintf("%.3f", s3$begin_ll))
end_ll <- c(sprintf("%.3f", s1$end_ll),   sprintf("%.3f", s2$end_ll),   sprintf("%.3f", s3$end_ll))
pct_cp <- c(sprintf("%.2f%%", s1$pct_corr), sprintf("%.2f%%", s2$pct_corr), sprintf("%.2f%%", s3$pct_corr))

stargazer(model_Costs, model_lowIncome, model_reform,              #-------Quelle: stargazer aus youtube Statistik am PC video: formatierte tabellen für Regressions....
          type = "text",
          title = "Effects of Knowledge and Party Cues on Voting Behavior",
          label = "tab:logit_by_issue",
          dep.var.labels = c("Asset Management Costs", "Low Income Workers", "Need for Reform"),
          keep.stat = c("n", "rsq", "aic"),
          add.lines = list(
            c("Begin-Log-Likelihood", beg_ll),
            c("End-Log-Likelihood",   end_ll),
            c("% correctly predicted", pct_cp)
          )
)
