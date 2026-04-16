library(tidyverse)
library(svglite)

MxF_data <- read_csv("MxF_data.csv")

MxF_data <- MxF_data %>% mutate(GeschlechtxKontakt = case_when(Geschlecht == 1 & Kontakt == 1 ~ 1,
                                                               Geschlecht == 1 & Kontakt == 2 ~ 2,
                                                               Geschlecht == 2 & Kontakt == 1 ~ 3,
                                                               Geschlecht == 2 & Kontakt == 2 ~ 4))

######## Boxplots nach Männer vs Frauen ########

data_long_dich <- MxF_data %>% pivot_longer(cols = c("PHQ2_Sum", "MHSAS_MW", "IDQ_DenialNeg_Sum", "IDQ_ResistCh_Sum", "IDQ_ConscAv_Sum", "DepSter_Lit_MW", 
                                                        "DepSter_Mis_MW", "UBogen_KA_MW", "SIAS_MW", "KÜ_ext_MW", "KÜ_int_MW", "SELSA_Soz_MW", "SELSA_Fam_MW",
                                                        "SELSA_Rom_MW", "Alexithymie_MW", "PAREMO_MW", "Veränderung_P_MW", "Veränderung_S_MW", 
                                                        "ProzEinschränkung", "VergleichAndere", "SO_spez_kont", "SO_allgemein"
), names_to = "Variable", values_to = "Value") %>% select(Variable, Value, Geschlecht)

facetPlot_dich <- ggplot(data_long_dich, aes(x=as.factor(Geschlecht), y=Value, color = as.factor(Geschlecht), fill = as.factor(Geschlecht)))+
  geom_jitter(alpha = 0.2, size = 2)+
  geom_boxplot(alpha = 0.5, size = 1)+
  stat_summary(fun.y = mean, geom = "point", shape = 21, size = 3)+
  stat_boxplot(geom ="errorbar", width = 0.4, linewidth = 1)+
  facet_wrap(~ Variable, ncol=4, scales="free_y") + 
  labs(title="\nVergleich der erhobenen Konstrukte zw. Männern und Frauen\n",
       x="",
       y="Skalenwert",
       color="Teilstichprobe",
       fill="Teilstichprobe")+
  scale_color_discrete(label=c("1" = "Männer (n = 360)",
                               "2" = "Frauen (n = 179)"
  )) + 
  scale_fill_discrete(label=c("1" = "Männer (n = 360)",
                              "2" = "Frauen (n = 179)"
  )) +
  theme_light()+
  theme(axis.text.x=element_blank(),
        panel.spacing=unit(1, "lines"),
        plot.title = element_text(size = 40, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.y = element_text(size = 30, color = "grey40"),
        axis.title.y = element_text(size = 34, color = "grey40"),
        legend.title =element_text(size = 34, color = "grey40", face = "bold"),
        legend.text = element_text(size = 34, color = "grey40"),
        legend.position = "inside",
        legend.position.inside = c(.6,.13), #POSITION MUSS NOCH ANGEPASST WERDEN
        legend.key.spacing.y = unit(10, "pt"),
        strip.text = element_text(size = 30))

#print(facetPlot2)

ggsave("FacetPlot_dich.svg", facetPlot_dich, width = 27, height = 45)

######## Boxplots nach Männer vs Frauen ########

my_fill <- c("1" = "#F8766D", "2" = "#F8766D", "3" = "#00BFC4", "4" = "#00BFC4")
my_color <- c("1" = "#f74c40", "2" = "#87251e", "3" = "#029599", "4" = "#005457")

data_long_all <- MxF_data %>% pivot_longer(cols = c("PHQ2_Sum", "MHSAS_MW", "IDQ_DenialNeg_Sum", "IDQ_ResistCh_Sum", "IDQ_ConscAv_Sum", "DepSter_Lit_MW", 
                                                    "DepSter_Mis_MW", "UBogen_KA_MW", "SIAS_MW", "KÜ_ext_MW", "KÜ_int_MW", "SELSA_Soz_MW", "SELSA_Fam_MW",
                                                    "SELSA_Rom_MW", "Alexithymie_MW", "PAREMO_MW", "Veränderung_P_MW", "Veränderung_S_MW", 
                                                    "ProzEinschränkung", "VergleichAndere", "SO_spez_kont", "SO_allgemein"
), names_to = "Variable", values_to = "Value") %>% select(Variable, Value, GeschlechtxKontakt)

facetPlot_all <- ggplot(data_long_all, aes(x=as.factor(GeschlechtxKontakt), y=Value, color = as.factor(GeschlechtxKontakt), fill = as.factor(GeschlechtxKontakt)))+
  geom_jitter(alpha = 0.2, size = 2)+
  geom_boxplot(alpha = 0.5, size = 1)+
  stat_summary(fun.y = mean, geom = "point", shape = 21, size = 3)+
  stat_boxplot(geom ="errorbar", width = 0.4, linewidth = 1)+
  facet_wrap(~ Variable, ncol=4, scales="free_y") + 
  labs(title="\nVergleich der erhobenen Konstrukte zw. Männern und Frauen\n",
       x="",
       y="Skalenwert",
       color="Teilstichprobe",
       fill="Teilstichprobe")+
  scale_color_manual(values = my_color,
                     label=c("1" = "Männer mit Kontaktaufnahme (n = 198)",
                             "2" = "Männer ohne Kontaktaufnahme (n = 162)",
                             "3" = "Frauen mit Kontaktaufnahme (n = 152)",
                             "4" = "Frauen ohne Kontaktaufnahme (n = 27)"
  )) + 
  scale_fill_manual(values = my_fill,
                    label=c("1" = "Männer mit Kontaktaufnahme (n = 198)",
                            "2" = "Männer ohne Kontaktaufnahme (n = 162)",
                            "3" = "Frauen mit Kontaktaufnahme (n = 152)",
                            "4" = "Frauen ohne Kontaktaufnahme (n = 27)"
  )) +
  theme_light()+
  theme(axis.text.x=element_blank(),
        panel.spacing=unit(1, "lines"),
        plot.title = element_text(size = 40, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.y = element_text(size = 30, color = "grey40"),
        axis.title.y = element_text(size = 34, color = "grey40"),
        legend.title =element_text(size = 34, color = "grey40", face = "bold"),
        legend.text = element_text(size = 34, color = "grey40"),
        legend.position = "inside",
        legend.position.inside = c(.67,.12), #POSITION MUSS NOCH ANGEPASST WERDEN
        legend.key.spacing.y = unit(10, "pt"),
        strip.text = element_text(size = 30))

#print(facetPlot2)

ggsave("FacetPlot_all.svg", facetPlot_all, width = 32, height = 45)

