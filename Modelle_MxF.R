library(tidyverse)
library(glmnet)
library(anngburg)
library(logistf)
library(pROC)

MxF_data <- read_csv("MxF_data.csv")

MxF_data_subset <- MxF_data %>% dplyr::select(Geschlecht, Kontakt, IDQ_DenialNeg_Sum, IDQ_ResistCh_Sum, 
                                              IDQ_ConscAv_Sum, MHSAS_MW, DepSter_Lit_MW, 
                                              DepSter_Mis_MW, UBogen_KA_MW, SIAS_MW, 
                                              SELSA_Rom_MW, PAREMO_MW, Veränderung_P_MW, Veränderung_S_MW, 
                                              ProzEinschränkung, SO_spez_kont, SO_allgemein #nur signifikant unterschiedliche Konstrukte zw. Männern und Frauen
                                              ) %>% na.omit(.) %>% mutate(Geschlecht = 2 - Geschlecht)

MxF_data_subset_Ka <- MxF_data %>% dplyr::select(Geschlecht, Kontakt, IDQ_DenialNeg_Sum, IDQ_ResistCh_Sum, 
                                              IDQ_ConscAv_Sum, MHSAS_MW, DepSter_Mis_MW, UBogen_KA_MW,  
                                              SELSA_Soz_MW, SELSA_Fam_MW, SELSA_Rom_MW, PAREMO_MW, 
                                              Veränderung_P_MW, Veränderung_S_MW, SO_spez_kont, SO_allgemein #nur signifikant unterschiedliche Konstrukte zw. Männern und Frauen
                                              ) %>% na.omit(.) %>% mutate(Geschlecht = 2 - Geschlecht)

MxF_data_subset_oK <- MxF_data %>% dplyr::select(Geschlecht, Kontakt, IDQ_ResistCh_Sum, 
                                              SELSA_Fam_MW, SELSA_Rom_MW, Alexithymie_MW,
                                              Veränderung_P_MW, ProzEinschränkung, SO_allgemein #nur signifikant unterschiedliche Konstrukte zw. Männern und Frauen
                                              ) %>% na.omit(.) %>% mutate(Geschlecht = 2 - Geschlecht)

####### Alle, ohne Kontakt als IV #######
#Basismodell
base_model_01 <- glm(Geschlecht ~ IDQ_DenialNeg_Sum + IDQ_ResistCh_Sum + UBogen_KA_MW + 
                     IDQ_ConscAv_Sum + MHSAS_MW + DepSter_Lit_MW + DepSter_Mis_MW + SIAS_MW + 
                     SELSA_Rom_MW + PAREMO_MW + Veränderung_P_MW + Veränderung_S_MW + 
                     ProzEinschränkung + SO_spez_kont + SO_allgemein,
                     data = MxF_data_subset, 
                     family = binomial(link = "logit"))

anngburg::function_logReg_Tabelle(base_model_01, MxF_data_subset, "Geschlecht")

#LASSO
IVs_01 <- MxF_data_subset %>% dplyr::select(-Geschlecht)
DV_01 <- MxF_data_subset$Geschlecht
IVs_01 <- as.matrix(IVs_01)
lasso_fit_01 <- cv.glmnet(IVs_01, DV_01, family = "binomial", alpha = 1)
coef(lasso_fit_01, s = "lambda.min")

lasso.min_model_01 <- glm(Geschlecht ~ IDQ_DenialNeg_Sum + IDQ_ResistCh_Sum + IDQ_ConscAv_Sum + MHSAS_MW + 
                            DepSter_Mis_MW + UBogen_KA_MW + SIAS_MW + SELSA_Rom_MW + 
                            PAREMO_MW + Veränderung_P_MW + Veränderung_S_MW + ProzEinschränkung + 
                            SO_spez_kont + SO_allgemein,
                          data = MxF_data_subset, 
                          family = binomial(link = "logit"))

anngburg::function_logReg_Tabelle(lasso.min_model_01, MxF_data_subset, "Geschlecht")

#BIC-Kriterium
BIC_lasso.min_model_01 <- step(lasso.min_model_01, direction = "both", k = log(13))

anngburg::function_logReg_Tabelle(BIC_lasso.min_model_01, MxF_data_subset, "Geschlecht")

####### Alle, mit Kontakt als IV #######
#Basismodell
base_model_02 <- glm(Geschlecht ~ Kontakt + IDQ_DenialNeg_Sum + IDQ_ResistCh_Sum + UBogen_KA_MW + 
                       IDQ_ConscAv_Sum + MHSAS_MW + DepSter_Lit_MW + DepSter_Mis_MW + SIAS_MW + 
                       SELSA_Rom_MW + PAREMO_MW + Veränderung_P_MW + Veränderung_S_MW + 
                       ProzEinschränkung + SO_spez_kont + SO_allgemein,
                     data = MxF_data_subset, 
                     family = binomial(link = "logit"))

anngburg::function_logReg_Tabelle(base_model_02, MxF_data_subset, "Geschlecht")

#LASSO
IVs_02 <- MxF_data_subset %>% dplyr::select(-Geschlecht)
DV_02 <- MxF_data_subset$Geschlecht
IVs_02 <- as.matrix(IVs_02)
lasso_fit_02 <- cv.glmnet(IVs_02, DV_01, family = "binomial", alpha = 1)
coef(lasso_fit_02, s = "lambda.min")

lasso.min_model_02 <- glm(Geschlecht ~ Kontakt + IDQ_DenialNeg_Sum + IDQ_ResistCh_Sum +  
                            UBogen_KA_MW + IDQ_ConscAv_Sum + DepSter_Mis_MW + SIAS_MW + 
                            SELSA_Rom_MW + Veränderung_P_MW + Veränderung_S_MW + 
                            ProzEinschränkung + SO_spez_kont + SO_allgemein,
                          data = MxF_data_subset, 
                          family = binomial(link = "logit"))

anngburg::function_logReg_Tabelle(lasso.min_model_02, MxF_data_subset, "Geschlecht")

#BIC-Kriterium
BIC_lasso.min_model_02 <- step(lasso.min_model_02, direction = "both", k = log(13))

anngburg::function_logReg_Tabelle(BIC_lasso.min_model_02, MxF_data_subset, "Geschlecht")

####### Nur mit Kontaktaufnahme #######
MxF_data_subset_Ka <- MxF_data_subset_Ka %>% filter(Kontakt == 1)
#Basismodell
base_model_03 <- glm(Geschlecht ~ IDQ_DenialNeg_Sum + IDQ_ResistCh_Sum + 
                     IDQ_ConscAv_Sum + MHSAS_MW + DepSter_Mis_MW + UBogen_KA_MW +  
                     SELSA_Soz_MW + SELSA_Fam_MW + SELSA_Rom_MW + PAREMO_MW + 
                     Veränderung_P_MW + Veränderung_S_MW + SO_spez_kont + SO_allgemein,
                     data = MxF_data_subset_Ka, 
                     family = binomial(link = "logit"))

anngburg::function_logReg_Tabelle(base_model_03, MxF_data_subset_Ka, "Geschlecht")

#LASSO
IVs_03 <- MxF_data_subset_Ka %>% dplyr::select(-Geschlecht, -Kontakt)
DV_03 <- MxF_data_subset_Ka$Geschlecht
IVs_03 <- as.matrix(IVs_03)
lasso_fit_03 <- cv.glmnet(IVs_03, DV_03, family = "binomial", alpha = 1)
coef(lasso_fit_03, s = "lambda.min")

lasso.min_model_03 <- glm(Geschlecht ~ IDQ_DenialNeg_Sum + IDQ_ResistCh_Sum + 
                            IDQ_ConscAv_Sum + DepSter_Mis_MW + SELSA_Rom_MW + 
                            Veränderung_P_MW + Veränderung_S_MW + SO_allgemein,
                          data = MxF_data_subset_Ka, 
                          family = binomial(link = "logit"))

anngburg::function_logReg_Tabelle(lasso.min_model_03, MxF_data_subset_Ka, "Geschlecht")

#BIC-Kriterium
BIC_lasso.min_model_03 <- step(lasso.min_model_03, direction = "both", k = log(13))

anngburg::function_logReg_Tabelle(BIC_lasso.min_model_03, MxF_data_subset_Ka, "Geschlecht")

####### Nur ohne Kontaktaufnahme #######
MxF_data_subset_oK <- MxF_data_subset_oK %>% filter(Kontakt == 2)
#Basismodell
base_model_04 <- glm(Geschlecht ~ IDQ_ResistCh_Sum + 
                     SELSA_Fam_MW + SELSA_Rom_MW + Alexithymie_MW +
                     Veränderung_P_MW + ProzEinschränkung + SO_allgemein,
                     data = MxF_data_subset_oK, 
                     family = binomial(link = "logit"))

anngburg::function_logReg_Tabelle(base_model_04, MxF_data_subset_oK, "Geschlecht")

#LASSO
IVs_04 <- MxF_data_subset_oK %>% dplyr::select(-Geschlecht, -Kontakt)
DV_04 <- MxF_data_subset_oK$Geschlecht
IVs_04 <- as.matrix(IVs_04)
lasso_fit_04 <- cv.glmnet(IVs_04, DV_04, family = "binomial", alpha = 1)
coef(lasso_fit_04, s = "lambda.min")

lasso.min_model_04 <- glm(Geschlecht ~ IDQ_ResistCh_Sum + 
                            SELSA_Fam_MW + SELSA_Rom_MW + Alexithymie_MW +
                            Veränderung_P_MW + ProzEinschränkung + SO_allgemein,
                          data = MxF_data_subset_oK, 
                          family = binomial(link = "logit"))

anngburg::function_logReg_Tabelle(lasso.min_model_04, MxF_data_subset_oK, "Geschlecht")

#BIC-Kriterium
BIC_lasso.min_model_04 <- step(lasso.min_model_04, direction = "both", k = log(13))

anngburg::function_logReg_Tabelle(BIC_lasso.min_model_04, MxF_data_subset_oK, "Geschlecht")

