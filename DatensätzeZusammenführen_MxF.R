#den Datensatz kombinieren mit dem Mediationsdatensatz aus dem SoSe25 mit einer neuen Spalte, die das Geschlecht angibt

library(tidyverse)

Männer_data <- read_csv("Mediation_data.csv")
Frauen_data <- read_csv("Frauen_data.csv")

Männer_data <- Männer_data %>% mutate(ProzEinschränkung = ProzEinschränkung*10)

MxF_data <- bind_rows(Männer_data, Frauen_data)

write_csv(MxF_data, "MxF_data.csv")
