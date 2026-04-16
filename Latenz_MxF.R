library(summarytools)
library(tidyverse)
MxF_data <- read_csv("MxF_data.csv")

Männer_MxF_data <- MxF_data %>% filter(Geschlecht == 1)
Frauen_MxF_data <- MxF_data %>% filter(Geschlecht == 2)

descr(MxF_data$Latenz_Wahrnehmung)
descr(MxF_data$Latenz_Problembewusst)
descr(MxF_data$Latenz_Öffnung)
descr(MxF_data$Latenz_Erkenntnis)
descr(MxF_data$Latenz_Gesamt)

descr(Männer_MxF_data$Latenz_Wahrnehmung)
descr(Männer_MxF_data$Latenz_Problembewusst)
descr(Männer_MxF_data$Latenz_Öffnung)
descr(Männer_MxF_data$Latenz_Erkenntnis)
descr(Männer_MxF_data$Latenz_Gesamt)

descr(Frauen_MxF_data$Latenz_Wahrnehmung)
descr(Frauen_MxF_data$Latenz_Problembewusst)
descr(Frauen_MxF_data$Latenz_Öffnung)
descr(Frauen_MxF_data$Latenz_Erkenntnis)
descr(Frauen_MxF_data$Latenz_Gesamt)

MWUT_W <- wilcox.test(Latenz_Wahrnehmung ~ Geschlecht, MxF_data, conf.int = TRUE)
z_W <- qnorm((MWUT_W$p.value)/2)
r_W <- z_W/sqrt(51)

MWUT_P <-wilcox.test(Latenz_Problembewusst ~ Geschlecht, MxF_data, conf.int = TRUE)
z_P <- qnorm((MWUT_P$p.value)/2)
r_P <- z_P/sqrt(51)

MWUT_Ö <-wilcox.test(Latenz_Öffnung ~ Geschlecht, MxF_data, conf.int = TRUE)
z_Ö <- qnorm((MWUT_Ö$p.value)/2)
r_Ö <- z_Ö/sqrt(51)

MWUT_E <-wilcox.test(Latenz_Erkenntnis ~ Geschlecht, MxF_data, conf.int = TRUE)
z_E <- qnorm((MWUT_E$p.value)/2)
r_E <- z_E/sqrt(51)

MWUT_G <-wilcox.test(Latenz_Gesamt ~ Geschlecht, MxF_data, conf.int = TRUE)
z_G <- qnorm((MWUT_G$p.value)/2)
r_G <- z_G/sqrt(51)


##### Grafiken #####
MxF_data_long <- MxF_data %>% pivot_longer(cols = c(Latenz_Wahrnehmung, Latenz_Problembewusst,
                                                          Latenz_Öffnung, Latenz_Erkenntnis, Latenz_Gesamt),
                                                 names_to = "Latenz", values_to = "Value"
                                                 ) %>% select(Latenz, Value, Geschlecht
                                                 ) %>% mutate(Latenz = factor(Latenz, levels = c("Latenz_Wahrnehmung", 
                                            "Latenz_Problembewusst",
                                            "Latenz_Öffnung", 
                                            "Latenz_Erkenntnis", 
                                            "Latenz_Gesamt")))


facetPlot_dich <- ggplot(MxF_data_long, aes(x=as.factor(Geschlecht), y=Value, color = as.factor(Geschlecht), fill = as.factor(Geschlecht)))+
  geom_jitter(alpha = 0.2, size = 2)+
  geom_boxplot(alpha = 0.5, size = 1)+
  stat_summary(fun.y = mean, geom = "point", shape = 21, size = 3)+
  stat_boxplot(geom ="errorbar", width = 0.4, linewidth = 1)+
  facet_wrap(~ Latenz, ncol=5, scales="free_y") + 
  labs(title="\nVergleich der Latenzen zw. Männern und Frauen\n",
       x="",
       y="Skalenwert",
       color="Teilstichprobe",
       fill="Teilstichprobe")+
  scale_color_discrete(label=c("1" = "Männer",
                               "2" = "Frauen"
  )) + scale_fill_discrete(label=c("1" = "Männer",
                               "2" = "Frauen"
  )) +theme_light()+
  theme(axis.text.x=element_blank(),
        panel.spacing=unit(1, "lines"),
        plot.title = element_text(size = 20, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.y = element_text(size = 15, color = "grey40"),
        axis.title.y = element_text(size = 20, color = "grey40"),
        legend.title =element_text(size = 17, color = "grey40", face = "bold"),
        legend.text = element_text(size = 17, color = "grey40"),
        #legend.position = "inside",
        #legend.position.inside = c(.6,.13), #POSITION MUSS NOCH ANGEPASST WERDEN
        legend.key.spacing.y = unit(10, "pt"),
        strip.text = element_text(size = 20))

#print(facetPlot2)

ggsave("FacetPlot_dich.svg", facetPlot_dich, width = 27, height = 10)
