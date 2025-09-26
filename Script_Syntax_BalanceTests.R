#Script to create a dataframe for testing H2
#Balance Test

library(readxl)
library(broom)
library(tidyverse)
library(dplyr)
library(readxl)
library(tidyr)
library(stringr)

data <- read_xlsx("/Volumes/Macintosh HD - Data/Bachelor Thesis 2025/Data_Survey/Originale/20250729 results-survey961172.xlsx")

data <- cbind(
  data[ , 1:29],
  Reformbedarf = NA,
  Frauen = NA,
  Kosten = NA,
  data[ , 30:ncol(data)]
)

# LimeSurvey Field type: F
data[, 1] <- as.numeric(data[, 1])
attributes(data)$variable.labels[1] <- "id"
names(data)[1] <- "id"
# LimeSurvey Field type: DATETIME23.2
data[, 2] <- as.character(data[, 2])
attributes(data)$variable.labels[2] <- "submitdate"
names(data)[2] <- "submitdate"
# LimeSurvey Field type: F
data[, 3] <- as.numeric(data[, 3])
attributes(data)$variable.labels[3] <- "lastpage"
names(data)[3] <- "lastpage"
# LimeSurvey Field type: A
data[, 4] <- as.character(data[, 4])
attributes(data)$variable.labels[4] <- "startlanguage"
names(data)[4] <- "startlanguage"
# LimeSurvey Field type: A
data[, 5] <- as.character(data[, 5])
attributes(data)$variable.labels[5] <- "seed"
names(data)[5] <- "seed"
# LimeSurvey Field type: DATETIME23.2
data[, 6] <- as.character(data[, 6])
attributes(data)$variable.labels[6] <- "startdate"
names(data)[6] <- "startdate"
# LimeSurvey Field type: DATETIME23.2
data[, 7] <- as.character(data[, 7])
attributes(data)$variable.labels[7] <- "datestamp"
names(data)[7] <- "datestamp"
# LimeSurvey Field type: A
data[, 8] <- as.character(data[, 8])
names(data)[8] <- "Q00"
# LimeSurvey Field type: A
data[, 9] <- as.numeric(data[, 9])
attributes(data)$variable.labels[9] <- "{if(is_empty(random), rand(1,2), random)}"
names(data)[9] <- "random"
# LimeSurvey Field type: A
data[, 10] <- as.character(data[, 10])
attributes(data)$variable.labels[10] <- "Vielen Dank, dass..."
names(data)[10] <- "G02Q34"
# LimeSurvey Field type: A
data[, 11] <- as.character(data[, 11])
attributes(data)$variable.labels[11] <- "Pensionskassen finanziell stabil"
names(data)[11] <- "Q495332_SQ004"
# LimeSurvey Field type: A
data[, 12] <- as.character(data[, 12])
attributes(data)$variable.labels[12] <- "wichtiger, im Alter gute Rente; als jetzt viel Geld zur freien Verfügung"
names(data)[12] <- "Q495332_SQ002"
# LimeSurvey Field type: A
data[, 13] <- as.character(data[, 13])
attributes(data)$variable.labels[13] <- "freie Wettbewerb sorgt besser für faire und effiziente Lösungen als staatliche Regulierung"
names(data)[13] <- "Q495332_SQ003"
# LimeSurvey Field type: A
data[, 14] <- as.character(data[, 14])
attributes(data)$variable.labels[14] <- "Politische Einordnung_links bis rechts"
names(data)[14] <- "G01Q35_SQ001"
# LimeSurvey Field type: A
data[, 15] <- as.character(data[, 15])
attributes(data)$variable.labels[15] <- "Parteinähe"
names(data)[15] <- "G04Q34"
# LimeSurvey Field type: A
data[, 16] <- as.character(data[, 16])
attributes(data)$variable.labels[16] <- "Parteinnähe [Sonstiges]"
names(data)[16] <- "G04Q34_other"
# LimeSurvey Field type: A
data[, 17] <- as.character(data[, 17])
attributes(data)$variable.labels[17] <- "Erklärung Wissensfragen"
names(data)[17] <- "Q495321"
# LimeSurvey Field type: A
data[, 18] <- as.character(data[, 18])
attributes(data)$variable.labels[18] <- "Obligatorium/Überobligatorium* (1/5)"
names(data)[18] <- "Q446638"
# LimeSurvey Field type: A
data[, 19] <- as.character(data[, 19])
attributes(data)$variable.labels[19] <- "Umwandlungssatz* (2/5)"
names(data)[19] <- "Q363023"
# LimeSurvey Field type: A
data[, 20] <- as.character(data[, 20])
attributes(data)$variable.labels[20] <- "Rente (3/5)"
names(data)[20] <- "Q446640"
# LimeSurvey Field type: A
data[, 21] <- as.character(data[, 21])
attributes(data)$variable.labels[21] <- "Pensionskassenguthaben (4/5)"
names(data)[21] <- "Q495322"
# LimeSurvey Field type: A
data[, 22] <- as.character(data[, 22])
attributes(data)$variable.labels[22] <- "Versicherter Lohn (5/5)"
names(data)[22] <- "Q495323"
# LimeSurvey Field type: A
data[, 23] <- as.character(data[, 23])
attributes(data)$variable.labels[23] <- "Erklärung folgende 3 Themen"
names(data)[23] <- "Q495324"
# LimeSurvey Field type: A
data[, 24] <- as.character(data[, 24])
attributes(data)$variable.labels[24] <- "Reformbedarf_treat"
names(data)[24] <- "Q495325"
# LimeSurvey Field type: A
data[, 25] <- as.character(data[, 25])
attributes(data)$variable.labels[25] <- "Frauen_treat"
names(data)[25] <- "Q495326"
# LimeSurvey Field type: A
data[, 26] <- as.character(data[, 26])
attributes(data)$variable.labels[26] <- "Kosten_treat"
names(data)[26] <- "Q185356"
# LimeSurvey Field type: A
data[, 27] <- as.character(data[, 27])
attributes(data)$variable.labels[27] <- "Reformbedarf_control"
names(data)[27] <- "Q249971"
# LimeSurvey Field type: A
data[, 28] <- as.character(data[, 28])
attributes(data)$variable.labels[28] <- "Frauen_control"
names(data)[28] <- "Q707262"
# LimeSurvey Field type: A
data[, 29] <- as.character(data[, 29])
attributes(data)$variable.labels[29] <- "Kosten_control"
names(data)[29] <- "Q600582"

data[, 30] <- as.character(data[, 30])
attributes(data)$variable.labels[30] <- "Reformbedarf"
names(data)[30] <- "Reformbedarf"

data[, 31] <- as.character(data[, 31])
attributes(data)$variable.labels[31] <- "Frauen"
names(data)[31] <- "Frauen"

data[, 32] <- as.character(data[, 32])
attributes(data)$variable.labels[32] <- "Kosten"
names(data)[32] <- "Kosten"


# LimeSurvey Field type: A
data[, 33] <- as.character(data[, 33])
attributes(data)$variable.labels[33] <- "Einführung Abstimmungsverhalten"
names(data)[33] <- "Q495329"
# LimeSurvey Field type: A
data[, 34] <- as.character(data[, 34])
attributes(data)$variable.labels[34] <- "Interesse an Abstimmung BVG-Reform"
names(data)[34] <- "Q495331_SQ004"
# LimeSurvey Field type: A
data[, 35] <- as.character(data[, 35])
attributes(data)$variable.labels[35] <- "Häufigkeit Abstimmungteilnahme"
names(data)[35] <- "Q228787_SQ004"
# LimeSurvey Field type: F
data[, 36] <- as.character(data[, 36])
attributes(data)$variable.labels[36] <- "Informationssuche_Internet"
names(data)[36] <- "Q495333_SQ006"
# LimeSurvey Field type: F
data[, 37] <- as.character(data[, 37])
attributes(data)$variable.labels[37] <- "Informationssuche_Arena"
names(data)[37] <- "Q495333_SQ011"
# LimeSurvey Field type: F
data[, 38] <- as.character(data[, 38])
attributes(data)$variable.labels[38] <- "Informationssuche_Abstimmungsbüchlein"
names(data)[38] <- "Q495333_SQ007"
# LimeSurvey Field type: F
data[, 39] <- as.character(data[, 39])
attributes(data)$variable.labels[39] <- "Informationssuche_Parteiempehlungen"
names(data)[39] <- "Q495333_SQ008"
# LimeSurvey Field type: F
data[, 40] <- as.character(data[, 40])
attributes(data)$variable.labels[40] <- "Informationssuche_Familie"
names(data)[40] <- "Q495333_SQ009"
# LimeSurvey Field type: F
data[, 41] <- as.character(data[, 41])
attributes(data)$variable.labels[41] <- "Informationssuche_Freunde"
names(data)[41] <- "Q495333_SQ010"
# LimeSurvey Field type: A
data[, 42] <- as.character(data[, 42])
attributes(data)$variable.labels[42] <- "Informationssuche_Sonstiges"
names(data)[42] <- "Q495333_other"
# LimeSurvey Field type: A
data[, 43] <- as.character(data[, 43])
attributes(data)$variable.labels[43] <- "Allg. Interesse Politik"
names(data)[43] <- "Q495334_SQ002"
# LimeSurvey Field type: A
data[, 44] <- as.character(data[, 44])
attributes(data)$variable.labels[44] <- "Abst.Themen zu kompliziert für mich"
names(data)[44] <- "Q495337_SQ001"
# LimeSurvey Field type: A
data[, 45] <- as.character(data[, 45])
attributes(data)$variable.labels[45] <- "Abst.Themen zu kompliziert für andere"
names(data)[45] <- "Q495337_SQ002"
# LimeSurvey Field type: A
data[, 46] <- as.character(data[, 46])
attributes(data)$variable.labels[46] <- "Vertrauen in PKs"
names(data)[46] <- "Q495338_SQ001"
# LimeSurvey Field type: A
data[, 47] <- as.character(data[, 47])
attributes(data)$variable.labels[47] <- "Erinnerung Abst BVG-Reform"
names(data)[47] <- "Q495339"
# LimeSurvey Field type: A
data[, 48] <- as.character(data[, 48])
attributes(data)$variable.labels[48] <- "Einf Fragen Person"
names(data)[48] <- "Q495340"
# LimeSurvey Field type: F
data[, 49] <- as.numeric(data[, 49])
attributes(data)$variable.labels[49] <- "Geburtsjahr"
names(data)[49] <- "Q495341"
# LimeSurvey Field type: A
data[, 50] <- as.character(data[, 50])
attributes(data)$variable.labels[50] <- "Geschlecht"
names(data)[50] <- "Q495342"
# LimeSurvey Field type: A
data[, 51] <- as.character(data[, 51])
attributes(data)$variable.labels[51] <- "Wohnsitz Kanton"
names(data)[51] <- "G13Q35"
# LimeSurvey Field type: A
data[, 52] <- as.character(data[, 52])
attributes(data)$variable.labels[52] <- "Stadt_Land_Aglo"
names(data)[52] <- "G01Q36"
# LimeSurvey Field type: A
data[, 53] <- as.character(data[, 53])
attributes(data)$variable.labels[53] <- "Höchste Ausbildung"
names(data)[53] <- "Q495343"
# LimeSurvey Field type: A
data[, 54] <- as.character(data[, 54])
attributes(data)$variable.labels[54] <- "Höchste Ausbildung_Sonstiges"
names(data)[54] <- "Q495343_other"
# LimeSurvey Field type: A
data[, 55] <- as.character(data[, 55])
attributes(data)$variable.labels[55] <- "Arbeitssituation"
names(data)[55] <- "Q495346"
# LimeSurvey Field type: A
data[, 56] <- as.character(data[, 56])
attributes(data)$variable.labels[56] <- "monatliches Einkommen"
names(data)[56] <- "Q495344"
# LimeSurvey Field type: A
data[, 57] <- as.character(data[, 57])
attributes(data)$variable.labels[57] <- "Beiträge in 3. Säule"
names(data)[57] <- "G13Q37"
# LimeSurvey Field type: A
data[, 58] <- as.character(data[, 58])
attributes(data)$variable.labels[58] <- "Mitteilung"
names(data)[58] <- "G13Q38"
# LimeSurvey Field type: A
data[, 59] <- as.character(data[, 59])
attributes(data)$variable.labels[59] <- "Verlosung"
names(data)[59] <- "Q495345"

table(data[, 3])
round(prop.table(table(data[[3]])) * 100, 1) #gibt mir die Anteile, wer bis wann mitgemacht hat
table(data[, 9])
round(prop.table(table(data[[9]])) * 100, 1)
which(data[, 3] == 12)
new_data <- data[c(47, 51, 288), ]
rm(new_data)

data <- data[data[, 3] > 13, ]
data <- data[-c(1, 2, 3), ]

table(data[, 15])
round(prop.table(table(data[[15]])) * 100, 1)
table(data[, 9])
round(prop.table(table(data[[9]])) * 100, 1)


data$Reformbedarf <- ifelse(!is.na(data[[24]]), data[[24]], data[[27]]) #füllt mir die vorbereiteten 3 leeren Spalten mit den kombinierten Antworten aus treat und control
data$Frauen <- ifelse(!is.na(data[[25]]), data[[25]], data[[28]])
data$Kosten <- ifelse(!is.na(data[[26]]), data[[26]], data[[29]])

unique(data$G04Q34)
sum(data$G04Q34 == "Sonstiges", na.rm = TRUE)
data <- data[!(data$G04Q34 == "Sonstiges" | is.na(data$G04Q34)), ]

#Load up to this point to obtain the 102 respondents analyzed in the experiment (H1)

#Create table for Balance Tests
#--------------------------------------
colnames(data)[c(1, 9, 14, 15, 35, 43, 49, 50, 53, 55:56)] 
spalten <- c("id","random","G01Q35_SQ001","G04Q34","Q228787_SQ004","Q495334_SQ002","Q495341","Q495342","Q495343","Q495346","Q495344")
alte_labels <- attributes(data)$variable.labels
print(alte_labels)
neue_labels <- alte_labels[c(1, 9, 14, 15, 35, 43, 49, 50, 53, 55:56)]
databasis_balancetests <- data %>%  #neues dataframe mit benötigten Spalten
  select(all_of(spalten))
attributes(databasis_balancetests)$variable.labels <- neue_labels

rm(alte_labels, neue_labels, spalten)

colnames(databasis_balancetests) <- c("id", "treatment", "self-placement (left-right)","party", "votingfrequency","political_interest","age", "gender", "education_level", "job_situation", "income")

databasis_balancetests <- databasis_balancetests %>% 
  mutate(treatment = recode(treatment, "2" = 0, "1" = 1))

databasis_balancetests$`self-placement (left-right)` <- recode(databasis_balancetests$`self-placement (left-right)`,
                                 "links" = 1,
                                 "mitte-links" = 2,
                                 "mitte" = 3,
                                 "mitte-rechts"= 4,
                                 "rechts" = 5)

databasis_balancetests$votingfrequency <- recode(databasis_balancetests$votingfrequency,
                                             "fast nie" = 1,
                                             "selten" = 2,
                                             "manchmal" = 3,
                                             "oft"= 4,
                                             "fast immer" = 5)

unique(databasis_balancetests$political_interest)
databasis_balancetests$political_interest <- recode(databasis_balancetests$political_interest, 
                                          "gar nicht" = 1,
                                          "schwach" = 2,
                                          "mittel" = 3,
                                          "stark" = 4,
                                          "sehr stark" = 5)

databasis_balancetests$age <- 2025 - databasis_balancetests$age  #age in years umwandeln

databasis_balancetests$gender <- factor(databasis_balancetests$gender)

unique(databasis_balancetests$education_level)
databasis_balancetests$education_level[databasis_balancetests$education_level == "Sonstiges"] <- "Berufslehre, Berufsschule oder Berufsmittelschule"

databasis_balancetests$education_level <- recode(databasis_balancetests$education_level,
                                           "Keine" = 1,
                                           "Obligatorische Schule" = 2,
                                           "Berufslehre, Berufsschule oder Berufsmittelschule" = 3,
                                           "Matura, Berufsmatura" = 4,
                                           "Höhere Fach-/Berufsausbildung (z.B. eidg. Fachausweis, Meisterdiplom)" = 5,
                                           "Fachhochschule, Pädagogische Hochschule" = 6,
                                           "Universität / ETH"= 7)

unique(databasis_balancetests$job_situation)
databasis_balancetests$job_situation <- recode(databasis_balancetests$job_situation,
                                                 "Arbeitslos / arbeitssuchend" = 1,
                                                 "In Ausbildung (Schule, Universität, Lehre)" = 2,
                                                 "Beschäftigt" = 3,
                                                 "Im Haushalt tätig, Betreuung von Angehörigen (z.B. Kinder/Alten)" = 4,
                                                 "Rentner:in, pensioniert (z.B. AHV, IV)" = 5,
                                                 "Ehrenamtlich engagiert" = 6)

unique(databasis_balancetests$income)
table(databasis_balancetests[, 10]) # 8 haben keine Angabe gemacht
databasis_balancetests$income <- recode(databasis_balancetests$income,
                               "weniger als CHF 2'000"= 1,
                               "CHF 2'000 - CHF 3'999" = 2,
                               "CHF 4'000 - CHF 5'999" = 3,
                               "CHF 6'000 - CHF 7'999" = 4,
                               "CHF 8'000 - CHF 9'999" = 5,
                               "CHF 10'000 oder mehr" = 6) # "keine Angabe" wird nun automatisch in NA verwandelt

unique(databasis_balancetests$party)
databasis_balancetests$party <- recode(databasis_balancetests$party,
                                               "EVP = Evangelische Volkspartei" = "Evangelical People's Party",
                                               "Grünliberale = Die Grünliberale Partei" = "Green Liberal Party",
                                               "SVP = Schweizerische Volkspartei" = "Swiss People's Party",
                                               "Die Mitte = Zusammenschluss der Christlichdemokratischen Volkspartei und der Bürgerlich-Demokratischen Partei" = " The Centre",
                                               "SP = Sozialdemokratische Partei" = "Social Democratic Party",
                                               "FDP = Die Freisinnige Demokratische Partei" = "Free Democratic Party",
                                                "Grüne = Die Grüne Partei" = "Green Liberal Party")
                                              

library(writexl)
write_xlsx(databasis_balancetests, path = "/Volumes/Macintosh HD - Data/Bachelor Thesis 2025/Data_Survey/databasis_balancetests.xlsx")


