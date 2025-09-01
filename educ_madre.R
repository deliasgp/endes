library(haven)
library(tidyverse)
library(survey)
dir <- c("C:/datasets for research/ENDES/Datos de MEF/")
dir_nacimientos <- c("C:/datasets for research/ENDES/Historial de nacimiento/")

REC91_2024 <- read_sav(paste0(dir,"REC91_2024.sav"))
REC0111_2024 <- read_sav(paste0(dir,"REC0111_2024.sav"))
RE223132_2024 <- read_sav(paste0(dir_nacimientos,"RE223132_2024.sav"))

data_fin <- REC91_2024 %>% select(ID1,CASEID,S108N,S108Y,S108G) %>%
  inner_join(RE223132_2024 %>% select(ID1,CASEID,V201),by=c("ID1","CASEID")) %>%
  inner_join(REC0111_2024 %>% 
             select(ID1,CASEID,V001,V021,V022,V012,V005),by=c("ID1","CASEID"))

data_fin <- data_fin %>% mutate(edad=ifelse(V012<35,V012,36))
data_fin <- data_fin %>% filter(edad>21)
data_fin <- data_fin %>% mutate(n_hijos=ifelse(V201>=5,5,V201))
data_fin <- data_fin %>% 
  mutate(anio_educ=case_when(S108N==0~0,
                             S108N==1~S108G,
                             S108N==2~S108Y+6,
                             S108N==3~S108Y+11,
                             S108N==4~S108Y+11,
                             S108N==5~S108Y+16))


options(survey.lonely.psu = "adjust")  
data_fin_svy <- svydesign(ids = ~V021,strata = ~V022,weights = ~V005,data = data_fin,nest = T)

data_fin_svy <- update(data_fin_svy, V201_f = factor(n_hijos))

C3 <- svyby(~anio_educ,by=~edad,FUN=svymean,design = subset(data_fin_svy, V201 >= 2))
C2 <- svyby(~anio_educ,by=~edad,FUN=svymean,design = subset(data_fin_svy, V201 == 1))
C1 <- svyby(~anio_educ,by=~edad,FUN=svymean,design = subset(data_fin_svy, V201 == 0))

## 2) Renombrar y calcular IC 95% = media ± z * se
z <- qnorm(0.975)

C3 <- C3 %>%
  transmute(edad,
            educ_2_hijos = anio_educ,
            se_3 = se,
            lo_3 = educ_2_hijos - z*se_3,
            hi_3 = educ_2_hijos + z*se_3)

C2 <- C2 %>%
  transmute(edad,
            educ_1_hijos = anio_educ,
            se_2 = se,
            lo_2 = educ_1_hijos - z*se_2,
            hi_2 = educ_1_hijos + z*se_2)

C1 <- C1 %>%
  transmute(edad,
            educ_0_hijos = anio_educ,
            se_1 = se,
            lo_1 = educ_0_hijos - z*se_1,
            hi_1 = educ_0_hijos + z*se_1)

## 3) Unir y ordenar por edad
cuadro <- C1 %>%
  left_join(C2, by = "edad") %>%
  left_join(C3, by = "edad") %>%
  arrange(edad)


library(dplyr)
library(ggplot2)

df <- bind_rows(
  cuadro %>% transmute(edad, grupo = "a) Sin hijos",      m = educ_0_hijos, lo = lo_1, hi = hi_1),
  cuadro %>% transmute(edad, grupo = "b) 1 hijo (a)",     m = educ_1_hijos, lo = lo_2, hi = hi_2),
  cuadro %>% transmute(edad, grupo = "c) 2+ hijos (as)",  m = educ_2_hijos, lo = lo_3, hi = hi_3)
) %>% arrange(grupo, edad)

pdf("figura_lineas.pdf", width = 5, height = 5)  # tamaño opcional
ggplot(df, aes(edad, m, color = grupo, linetype = grupo, fill = grupo)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, show.legend = FALSE) +
  geom_line(size = 1) +
  scale_linetype_manual(values = c("solid", "solid", "dashed")) +
  scale_color_manual(values = c("skyblue3", "orange3", "darkgreen")) +
  scale_fill_manual(values = c("skyblue3", "orange3", "darkgreen")) +
  labs(x = "Edad", y = "Años de educación") +
  theme_classic() +
  theme(legend.title = element_blank(), legend.position = "bottom")
dev.off()
#--------------------------------------------------

pdf("figura_boxplot.pdf", width = 5, height = 5)
svyboxplot(anio_educ ~ V201_f, design = data_fin_svy,
           xlab = "Nro hijos(as)", ylab = "Años de educación",
           col = RColorBrewer::brewer.pal(5, "Set2"))
dev.off()
#--------------------------------------------------
































