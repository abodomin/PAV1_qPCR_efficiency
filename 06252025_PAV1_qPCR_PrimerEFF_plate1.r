install.packages("ggpmisc")

library(tidyr)
library(dplyr)
library(ggplot2)
library(ggpmisc)
library(tidyverse)
library(purrr)

setwd("/Users/aiko.abo.dominguez/Desktop/PAV1_qPCR_efficiency")
getwd()

CTs <- read.csv("/Users/aiko.abo.dominguez/Desktop/PAV1_qPCR_efficiency/06252025_PAV1_PrimerEFF_plate1.csv")

#groups the samples by start letter or original sample before dilution

head(CTs)

CTs2<- CTs %>% 
  mutate(start_letter = substr(Sample.Name, 1, 1)) 

head(CTs2)

#remove outlier
CTs2 <- CTs2[!CTs2$CT>30,]

#change from scientific notation
options(scipen=999)

#plot
plot<- CTs2 %>%
  filter(CT!="Undetermined") %>%
  filter(Target.Name=="PAV1") %>%
  filter(Sample.Name!="NA") %>%
  filter(Sample.Name!="NTC") %>%
  filter(Ct.SD!="NA") %>%
  ggplot( 
    aes(Quantity, y = as.numeric(CT))
  ) + 
  geom_point(aes(color=Target.Name)) + ggtitle("PAV1")+
  facet_grid(start_letter~.)+
  theme_bw() +
  theme(
    legend.position = "none",
    plot.title = element_text(size=18),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    axis.title.x = element_text(size=18),
    axis.title.y = element_text(size=18),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
 #   strip.background = element_blank(),
    strip.text.x = element_text(size = 14)) +
  xlab("Log10 of Serum concentration (mL/mL)") +
  ylab("Cycle threshold")+
  scale_x_continuous(trans='log10') +
  scale_y_continuous(limits=c(0,30)) +
  geom_smooth(method='lm', color="black") +
  
  stat_poly_eq(formula = y ~ x,
               eq.with.lhs = "italic(hat(y))~`=`~",
               aes(label = paste( ..rr.label.., ..p.value.label.., sep = "~~~")), 
               parse = TRUE, label.y = "bottom", label.x = "left", color="black",
               rr.digits = 3, , size = 5) +
  
  stat_poly_eq(aes(label = paste(..eq.label.., sep = "~~~")), 
               label.y = 0.15,
               eq.with.lhs = "italic(hat(y))~`=`~",
               eq.x.rhs = "~italic(x)",
               formula = y ~ x, parse = TRUE, size = 5,
               label.x = "left", color="black")
plot 

ggsave('PAV1_qPCR_efficiency.png', plot=plot,
       width = 9,
       height = 7,
       path = "/Users/aiko.abo.dominguez/Desktop/PAV1_qPCR_efficiency")


#slopes? I could not get these to work, just get NA for slope


CTs %>%
filter(Ct!="Undetermined") %>%
filter(Target=="CAM") %>%
filter(Sample_Names!="NA") %>%
filter(CT_SD!="NA") %>%
  group_by(Sample_Names) %>% 
  mutate(rownum = row_number()) %>% 
  summarise(slope = lm(as.numeric(Ct) ~ log10(Dilution))$coefficients[2]) 



CTs %>%
filter(Ct!="Undetermined") %>%
filter(Target=="TLC") %>%
filter(Sample_Names!="NA") %>%
filter(CT_SD!="NA") %>%
  group_by(Sample_Names) %>% 
  mutate(rownum = row_number()) %>% 
 summarise(slope = lm(as.numeric(Ct) ~ log10(Dilution))$coefficients[2]) 
