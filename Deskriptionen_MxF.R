library(tidyverse)
library(xlsx)
library(summarytools)

MxF_data <- read_csv("MxF_data.csv")

red_MxF_data <- select(MxF_data, c(Kontakt, Geschlecht, SD_Alter, PHQ2_Sum, IDQ_DenialNeg_Sum, IDQ_ResistCh_Sum, IDQ_ConscAv_Sum, MHSAS_MW, DepSter_Lit_MW, 
                                                                          DepSter_Mis_MW, UBogen_KA_MW, SIAS_MW, KÜ_ext_MW, KÜ_int_MW, SELSA_Soz_MW, SELSA_Fam_MW,
                                                                          SELSA_Rom_MW, Alexithymie_MW, PAREMO_MW, Veränderung_P_MW, Veränderung_S_MW, 
                                                                          ProzEinschränkung, VergleichAndere, SO_spez_kont, SO_allgemein)) 

Zeilenbeschriftung <- c("Alter", "Depressivität (PHQ-2)", "Denial of Negativity (IDQ)","Resistance to Change (IDQ)", "Bewusste Vermeidung (IDQ)", "Einstellung ggü. Psychotherapie (MHSAS)", 
                        "Depression Literacy (DepSter)", "Depression Misconceptions (DepSter)", "Kontaktangst (UBogen)", "Interaktionsangst (SIAS)",
                        "externale Kontrollüberzeugungen (IE-4)", "internale Konrollüberzeugungen (IE-4)", "Soziale Einsamkeit (SELSA)", "Familiäre Einsamkeit (SELSA)", "Romantische Einsamkeit (SELSA)", 
                        "Alexithymie (TAS)", "Therapiemotivation (PAREMO)", "Veränderungsbereitschaft - Preperation (FEVER)", "Veränderungsbereitschaft - Self Help (FEVER)", 
                        "Einschränkung durch Symptome", "Vergleich mit Anderen", "Depressionsbezogene Selbstoffenbarung", "Allgemeine Selbstoffenbarung")                       

Reliabilitäten_berechnen <- function(data) {
  
  #leeren Vektor erstellen  
  Reliabilitäten_alle <- c()
  
  Reliabilitäten_alle["Rel_Alter"] <- NA
  #Reliabilitäten berechnen und in den Vektor einfügen
  Rel_PHQ <- cor.test(data$PHQ2_01, data$PHQ2_02, method = 'spearman', use = "complete.obs")
  Reliabilitäten_alle["RelRaw_PHQ"] <- Rel_PHQ$estimate
  
  Rel_IDQ_DenialNeg <- psych::alpha(data[, c("IDQ_DenialNeg_01", "IDQ_DenialNeg_02", "IDQ_DenialNeg_03", "IDQ_DenialNeg_04", "IDQ_DenialNeg_05", "IDQ_DenialNeg_06", "IDQ_DenialNeg_07")])
  Reliabilitäten_alle["RelRaw_IDQ_DenialNeg"] <- Rel_IDQ_DenialNeg$total$raw_alpha
  
  Rel_IDQ_ResistCh <- psych::alpha(data[, c("IDQ_ResistCh_01", "IDQ_ResistCh_02", "IDQ_ResistCh_03", "IDQ_ResistCh_04", "IDQ_ResistCh_05", "IDQ_ResistCh_06", "IDQ_ResistCh_07")])
  Reliabilitäten_alle["RelRaw_IDQ_ResistCh"] <- Rel_IDQ_ResistCh$total$raw_alpha
  
  Rel_IDQ_ConscAv <- psych::alpha(data[, c("IDQ_ConscAv_01", "IDQ_ConscAv_02", "IDQ_ConscAv_03", "IDQ_ConscAv_04", "IDQ_ConscAv_05", "IDQ_ConscAv_06", "IDQ_ConscAv_07", "IDQ_ConscAv_08")])
  Reliabilitäten_alle["RelRaw_IDQ_ConscAv"] <- Rel_IDQ_ConscAv$total$raw_alpha
  
  Rel_MHSAS <- psych::alpha(data[, c("MHSAS_01", "MHSAS_02", "MHSAS_03", "MHSAS_04", "MHSAS_05", "MHSAS_06", "MHSAS_07", "MHSAS_08", "MHSAS_09")])
  Reliabilitäten_alle["RelRaw_MHSAS"] <- Rel_MHSAS$total$raw_alpha
  
  Rel_DepSter_Lit <- psych::alpha(data[, c("DepSter_Lit_01", "DepSter_Lit_02", "DepSter_Lit_03", "DepSter_Lit_04", "DepSter_Lit_05", "DepSter_Lit_06")])
  Reliabilitäten_alle["RelRaw_DepSter_Lit"] <- Rel_DepSter_Lit$total$raw_alpha
  
  Rel_DepSter_Mis <- psych::alpha(data[, c("DepSter_Mis_01", "DepSter_Mis_02", "DepSter_Mis_03", "DepSter_Mis_04", "DepSter_Mis_05", "DepSter_Mis_06", "DepSter_Mis_07", "DepSter_Mis_08")])
  Reliabilitäten_alle["RelRaw_DepSter_Mis"] <- Rel_DepSter_Mis$total$raw_alpha
  
  Rel_UBogen_KA <- psych::alpha(data[, c("UBogen_KA_01", "UBogen_KA_02", "UBogen_KA_03", "UBogen_KA_04", "UBogen_KA_05", "UBogen_KA_06")])
  Reliabilitäten_alle["RelRaw_UBogen_KA"] <- Rel_UBogen_KA$total$raw_alpha
  
  Rel_SIAS <- psych::alpha(data[, c("SIAS_01", "SIAS_02", "SIAS_03", "SIAS_04", "SIAS_05", "SIAS_06")])
  Reliabilitäten_alle["RelRaw_SIAS"] <- Rel_SIAS$total$raw_alpha
  
  Rel_KÜ_ext <- cor.test(data$KÜ_ext_01, data$KÜ_ext_02, method = 'spearman', use = "complete.obs")
  Reliabilitäten_alle["RelRaw_KÜ_ext"] <- Rel_KÜ_ext$estimate
  
  Rel_KÜ_int <- cor.test(data$KÜ_int_01, data$KÜ_int_02, method = 'spearman', use = "complete.obs")
  Reliabilitäten_alle["RelRaw_KÜ_int"] <- Rel_KÜ_int$estimate 
  
  Rel_SELSA_Soz <- psych::alpha(data[, c("SELSA_Soz_01", "SELSA_Soz_02", "SELSA_Soz_03", "SELSA_Soz_04", "SELSA_Soz_05")])
  Reliabilitäten_alle["RelRaw_SELSA_Soz"] <- Rel_SELSA_Soz$total$raw_alpha
  
  Rel_SELSA_Fam <- psych::alpha(data[, c("SELSA_Fam_01", "SELSA_Fam_02", "SELSA_Fam_03", "SELSA_Fam_04", "SELSA_Fam_05")])
  Reliabilitäten_alle["RelRaw_SELSA_Fam"] <- Rel_SELSA_Fam$total$raw_alpha
  
  Rel_SELSA_Rom <- psych::alpha(data[, c("SELSA_Rom_01", "SELSA_Rom_02", "SELSA_Rom_03", "SELSA_Rom_04", "SELSA_Rom_05")])
  Reliabilitäten_alle["RelRaw_SELSA_Rom"] <- Rel_SELSA_Rom$total$raw_alpha
  
  Rel_Alexithymie <- psych::alpha(data[, c("Alexithymie_01", "Alexithymie_02", "Alexithymie_03", "Alexithymie_04", "Alexithymie_05", "Alexithymie_06", "Alexithymie_07", "Alexithymie_08", "Alexithymie_09", "Alexithymie_10")])
  Reliabilitäten_alle["RelRaw_Alexithymie"] <- Rel_Alexithymie$total$raw_alpha
  
  Rel_PAREMO <- psych::alpha(data[, c("PAREMO_01", "PAREMO_02", "PAREMO_03", "PAREMO_04", "PAREMO_05")])
  Reliabilitäten_alle["RelRaw_PAREMO"] <- Rel_PAREMO$total$raw_alpha
  
  Rel_Veränderung_P <- psych::alpha(data[, c("Veränderung_01", "Veränderung_02", "Veränderung_03", "Veränderung_04", "Veränderung_05", "Veränderung_06", "Veränderung_07", "Veränderung_08")])
  Reliabilitäten_alle["RelRaw_Veränderung_P"] <- Rel_Veränderung_P$total$raw_alpha
  
  Rel_Veränderung_S <- psych::alpha(data[, c("Veränderung_09", "Veränderung_10", "Veränderung_11", "Veränderung_12", "Veränderung_13", "Veränderung_14", "Veränderung_15", "Veränderung_16")])
  Reliabilitäten_alle["RelRaw_Veränderung_S"] <- Rel_Veränderung_S$total$raw_alpha
  
  Reliabilitäten_alle["Einschränkungen"] <- c(NA)
  Reliabilitäten_alle["Vergleich"] <- c(NA)
  Reliabilitäten_alle["Private Selbstoffenbarung D"] <- c(NA)
  Reliabilitäten_alle["Private Selbstoffenbarung A"] <- c(NA)
  
  Reliabilitäten_alle <- as.matrix(Reliabilitäten_alle)
  return(Reliabilitäten_alle)
  
}

##### Tabelle Männer x Frauen #####
#nur Männer
Deskriptionen_Tabelle_M <- red_MxF_data %>% filter(Geschlecht == 1) %>% select(-Geschlecht, - Kontakt)


Deskriptionen_Tabelle_M <- data.frame(t(Deskriptionen_Tabelle_M)) 
Deskriptionen_Tabelle_M <- Deskriptionen_Tabelle_M %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X360))),
    Min = min(c_across(X1:X360), na.rm = TRUE),
    Max = max(c_across(X1:X360), na.rm = TRUE),
    AM = mean(c_across(X1:X360), na.rm = TRUE),
    SD = sd(c_across(X1:X360), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

Deskriptionen_Tabelle_M <- Deskriptionen_Tabelle_M %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Tabelle_M <- as.matrix(Deskriptionen_Tabelle_M)

row.names(Deskriptionen_Tabelle_M) <- Zeilenbeschriftung

Deskriptionen_Tabelle_M <- Deskriptionen_Tabelle_M [ , c("N", "AM", "SD", "Spanne")]

#nur Frauen
Deskriptionen_Tabelle_F <- red_MxF_data %>% filter(Geschlecht == 2) %>% select(-Geschlecht, -Kontakt)


Deskriptionen_Tabelle_F <- data.frame(t(Deskriptionen_Tabelle_F)) 
Deskriptionen_Tabelle_F <- Deskriptionen_Tabelle_F %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X179))),
    Min = min(c_across(X1:X179), na.rm = TRUE),
    Max = max(c_across(X1:X179), na.rm = TRUE),
    AM = mean(c_across(X1:X179), na.rm = TRUE),
    SD = sd(c_across(X1:X179), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

Deskriptionen_Tabelle_F <- Deskriptionen_Tabelle_F %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Tabelle_F <- as.matrix(Deskriptionen_Tabelle_F)

row.names(Deskriptionen_Tabelle_F) <- Zeilenbeschriftung

Deskriptionen_Tabelle_F <- Deskriptionen_Tabelle_F [ , c("N", "AM", "SD", "Spanne")]

MxF_data_nurM <- MxF_data %>% filter(Geschlecht == 1)  
MxF_data_nurF <- MxF_data %>% filter(Geschlecht == 2)

Reliabilitäten_M <- Reliabilitäten_berechnen(MxF_data_nurM)
Reliabilitäten_M <- round(Reliabilitäten_M, 2)

Reliabilitäten_F <- Reliabilitäten_berechnen(MxF_data_nurF)
Reliabilitäten_F <- round(Reliabilitäten_F, 2)

Deskriptionen_Tabelle_M <- cbind(Deskriptionen_Tabelle_M [, "N", drop=FALSE], Reliabilitäten_M, Deskriptionen_Tabelle_M[, -1])
colnames(Deskriptionen_Tabelle_M) [2] = "Reliabilität"

Deskriptionen_Tabelle_F <- cbind(Deskriptionen_Tabelle_F [, "N", drop=FALSE], Reliabilitäten_F, Deskriptionen_Tabelle_F[, -1])
colnames(Deskriptionen_Tabelle_F) [2] = "Reliabilität"

Deskriptionen_Tabelle_all <- cbind(Deskriptionen_Tabelle_M, Deskriptionen_Tabelle_F)

write.csv(Deskriptionen_Tabelle_all, "Deskriptionen & Reliabilitäten_MxF.csv", row.names = TRUE)

saveRDS(Deskriptionen_Tabelle_all, file = "Deskriptionen_Tabelle_all.rds")
  write.xlsx(Deskriptionen_Tabelle_all, "Deskriptionen & Reliabilitäten_MxF.xlsx", sheetName = "alle", showNA = FALSE)
  write.xlsx(Deskriptionen_Tabelle_M, "Deskriptionen & Reliabilitäten_MxF.xlsx", sheetName = "Männer", append = TRUE)
  write.xlsx(Deskriptionen_Tabelle_F, "Deskriptionen & Reliabilitäten_MxF.xlsx", sheetName = "Frauen", append = TRUE)

##### nur mit Kontakt #####
red_MxF_data_mK <- red_MxF_data %>% filter(Kontakt == 1)

#nur Männer
Deskriptionen_Tabelle_M_mK <- red_MxF_data_mK %>% filter(Geschlecht == 1) %>% select(-Geschlecht, - Kontakt)


Deskriptionen_Tabelle_M_mK <- data.frame(t(Deskriptionen_Tabelle_M_mK)) 
Deskriptionen_Tabelle_M_mK <- Deskriptionen_Tabelle_M_mK %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X198))),
    Min = min(c_across(X1:X198), na.rm = TRUE),
    Max = max(c_across(X1:X198), na.rm = TRUE),
    AM = mean(c_across(X1:X198), na.rm = TRUE),
    SD = sd(c_across(X1:X198), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

Deskriptionen_Tabelle_M_mK <- Deskriptionen_Tabelle_M_mK %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Tabelle_M_mK <- as.matrix(Deskriptionen_Tabelle_M_mK)

row.names(Deskriptionen_Tabelle_M_mK) <- Zeilenbeschriftung

Deskriptionen_Tabelle_M_mK <- Deskriptionen_Tabelle_M_mK [ , c("N", "AM", "SD", "Spanne")]

#nur Frauen
Deskriptionen_Tabelle_F_mK <- red_MxF_data_mK %>% filter(Geschlecht == 2) %>% select(-Geschlecht, - Kontakt)


Deskriptionen_Tabelle_F_mK <- data.frame(t(Deskriptionen_Tabelle_F_mK)) 
Deskriptionen_Tabelle_F_mK <- Deskriptionen_Tabelle_F_mK %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X152))),
    Min = min(c_across(X1:X152), na.rm = TRUE),
    Max = max(c_across(X1:X152), na.rm = TRUE),
    AM = mean(c_across(X1:X152), na.rm = TRUE),
    SD = sd(c_across(X1:X152), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

Deskriptionen_Tabelle_F_mK <- Deskriptionen_Tabelle_F_mK %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Tabelle_F_mK <- as.matrix(Deskriptionen_Tabelle_F_mK)

row.names(Deskriptionen_Tabelle_F_mK) <- Zeilenbeschriftung

Deskriptionen_Tabelle_F_mK <- Deskriptionen_Tabelle_F_mK [ , c("N", "AM", "SD", "Spanne")]

MxF_data_nurM_mK <- MxF_data %>% filter(Geschlecht == 1 & Kontakt == 1)  
MxF_data_nurF_mK <- MxF_data %>% filter(Geschlecht == 2 & Kontakt == 1)

Reliabilitäten_M_mK <- Reliabilitäten_berechnen(MxF_data_nurM_mK)
Reliabilitäten_M_mK <- round(Reliabilitäten_M_mK, 2)

Reliabilitäten_F_mK <- Reliabilitäten_berechnen(MxF_data_nurF_mK)
Reliabilitäten_F_mK <- round(Reliabilitäten_F_mK, 2)

Deskriptionen_Tabelle_M_mK <- cbind(Deskriptionen_Tabelle_M_mK [, "N", drop=FALSE], Reliabilitäten_M_mK, Deskriptionen_Tabelle_M_mK[, -1])
colnames(Deskriptionen_Tabelle_M_mK) [2] = "Reliabilität"

Deskriptionen_Tabelle_F_mK <- cbind(Deskriptionen_Tabelle_F_mK [, "N", drop=FALSE], Reliabilitäten_F_mK, Deskriptionen_Tabelle_F_mK[, -1])
colnames(Deskriptionen_Tabelle_F_mK) [2] = "Reliabilität"

Deskriptionen_Tabelle_mK <- cbind(Deskriptionen_Tabelle_M_mK, Deskriptionen_Tabelle_F_mK)

write.csv(Deskriptionen_Tabelle_mK, "Deskriptionen & Reliabilitäten_MxF_mK.csv", row.names = TRUE)

saveRDS(Deskriptionen_Tabelle_mK, file = "Deskriptionen_Tabelle_mK.rds")
  write.xlsx(Deskriptionen_Tabelle_mK, "Deskriptionen & Reliabilitäten_MxF_mK.xlsx", sheetName = "alle", showNA = FALSE)
  write.xlsx(Deskriptionen_Tabelle_M_mK, "Deskriptionen & Reliabilitäten_MxF_mK.xlsx", sheetName = "Männer", append = TRUE)
  write.xlsx(Deskriptionen_Tabelle_F_mK, "Deskriptionen & Reliabilitäten_MxF_mK.xlsx", sheetName = "Frauen", append = TRUE)

  
##### nur ohne Kontakt #####
red_MxF_data_oK <- red_MxF_data %>% filter(Kontakt == 2)

#nur Männer
Deskriptionen_Tabelle_M_oK <- red_MxF_data_oK %>% filter(Geschlecht == 1) %>% select(-Geschlecht, - Kontakt)


Deskriptionen_Tabelle_M_oK <- data.frame(t(Deskriptionen_Tabelle_M_oK)) 
Deskriptionen_Tabelle_M_oK <- Deskriptionen_Tabelle_M_oK %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X162))),
    Min = min(c_across(X1:X162), na.rm = TRUE),
    Max = max(c_across(X1:X162), na.rm = TRUE),
    AM = mean(c_across(X1:X162), na.rm = TRUE),
    SD = sd(c_across(X1:X162), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

Deskriptionen_Tabelle_M_oK <- Deskriptionen_Tabelle_M_oK %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Tabelle_M_oK <- as.matrix(Deskriptionen_Tabelle_M_oK)

row.names(Deskriptionen_Tabelle_M_oK) <- Zeilenbeschriftung

Deskriptionen_Tabelle_M_oK <- Deskriptionen_Tabelle_M_oK [ , c("N", "AM", "SD", "Spanne")]

#nur Frauen
Deskriptionen_Tabelle_F_oK <- red_MxF_data_oK %>% filter(Geschlecht == 2) %>% select(-Geschlecht, - Kontakt)


Deskriptionen_Tabelle_F_oK <- data.frame(t(Deskriptionen_Tabelle_F_oK)) 
Deskriptionen_Tabelle_F_oK <- Deskriptionen_Tabelle_F_oK %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X27))),
    Min = min(c_across(X1:X27), na.rm = TRUE),
    Max = max(c_across(X1:X27), na.rm = TRUE),
    AM = mean(c_across(X1:X27), na.rm = TRUE),
    SD = sd(c_across(X1:X27), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

Deskriptionen_Tabelle_F_oK <- Deskriptionen_Tabelle_F_oK %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Tabelle_F_oK <- as.matrix(Deskriptionen_Tabelle_F_oK)

row.names(Deskriptionen_Tabelle_F_oK) <- Zeilenbeschriftung

Deskriptionen_Tabelle_F_oK <- Deskriptionen_Tabelle_F_oK [ , c("N", "AM", "SD", "Spanne")]

MxF_data_nurM_oK <- MxF_data %>% filter(Geschlecht == 1 & Kontakt == 2)  
MxF_data_nurF_oK <- MxF_data %>% filter(Geschlecht == 2 & Kontakt == 2)

Reliabilitäten_M_oK <- Reliabilitäten_berechnen(MxF_data_nurM_oK)
Reliabilitäten_M_oK <- round(Reliabilitäten_M_oK, 2)

Reliabilitäten_F_oK <- Reliabilitäten_berechnen(MxF_data_nurF_oK)
Reliabilitäten_F_oK <- round(Reliabilitäten_F_oK, 2)

Deskriptionen_Tabelle_M_oK <- cbind(Deskriptionen_Tabelle_M_oK [, "N", drop=FALSE], Reliabilitäten_M_oK, Deskriptionen_Tabelle_M_oK[, -1])
colnames(Deskriptionen_Tabelle_M_oK) [2] = "Reliabilität"

Deskriptionen_Tabelle_F_oK <- cbind(Deskriptionen_Tabelle_F_oK [, "N", drop=FALSE], Reliabilitäten_F_oK, Deskriptionen_Tabelle_F_oK[, -1])
colnames(Deskriptionen_Tabelle_F_oK) [2] = "Reliabilität"

Deskriptionen_Tabelle_oK <- cbind(Deskriptionen_Tabelle_M_oK, Deskriptionen_Tabelle_F_oK)

write.csv(Deskriptionen_Tabelle_oK, "Deskriptionen & Reliabilitäten_MxF_oK.csv", row.names = TRUE)

saveRDS(Deskriptionen_Tabelle_oK, file = "Deskriptionen_Tabelle_oK.rds")
  write.xlsx(Deskriptionen_Tabelle_oK, "Deskriptionen & Reliabilitäten_MxF_oK.xlsx", sheetName = "alle", showNA = FALSE)
  write.xlsx(Deskriptionen_Tabelle_M_oK, "Deskriptionen & Reliabilitäten_MxF_oK.xlsx", sheetName = "Männer", append = TRUE)
  write.xlsx(Deskriptionen_Tabelle_F_oK, "Deskriptionen & Reliabilitäten_MxF_oK.xlsx", sheetName = "Frauen", append = TRUE)