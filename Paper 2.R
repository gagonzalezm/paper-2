# PAPER 2

# Required packages ---------------------------------------------------------------------------

library(haven) 
library(dplyr) 
library(tidyr)
library(forcats)
library(ggplot2) 
library(patchwork)
library(reshape2)
library(fastDummies)

library(psych)
library(mediation)
library(sjstats)

library(lavaan)
library(semPlot)
library(semptools)
library(semTools)
library(parallel)


# Data preparing ------------------------------------------------------------------------------


# WAVE 1 SUMMER 

## Marta Brunet

W1_MB <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W1 MB Encuesta 21 05 10.sav")
  #AM and MC variables

    W1_MB_MC <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W1 MB variables faltantes .sav")
#joint them
MB <- left_join(W1_MB, W1_MB_MC, by = c("folio_vivienda", "folio_hogar"), 
                suffix = c("", ".duplicate"))

hacin_nos_MB <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W1 MB hacin_NOS 24 09 26.sav")

MB <- left_join(MB, hacin_nos_MB, by = c("id_hog", "id_per"), 
                suffix = c("", ".duplicate"))

## Brisas del mar

W1_BdM <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W1 BdM Encuesta 21 05 10.sav")
 #AM and MC variables
    W1_BdM_MC <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W1 BdM variables faltantes .sav")
#join them
   BdM <- left_join(W1_BdM, W1_BdM_MC, by = c("folio_vivienda", "folio_hogar"), 
                        suffix = c("", ".duplicate"))
   BdM <- BdM %>% 
     mutate (AM1a = as.character(AM1a),
             AM4_1_3 = as.character(AM4_1_3),
             P_AM2a = as.character(AM4_1_3))
   
### Join datasets 

dat_1 <- bind_rows(BdM, MB)

dat_1$folio_villa <- factor(dat_1$folio_villa,
                          levels = c("1", "2"),
                          labels = c("Bdm", "MB"))




# Wave 2 --------------------------------------------------------------------------------------


## Marta Brunet

W2_MB <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2 MB Salud Mental 21 07 22.sav")
W2_MB_more <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2 MB Módulos faltantes 23 04 25.sav")
MB_W2 <- left_join(W2_MB, W2_MB_more, by = c("id_per"),
                suffix = c("", ".duplicate")) 

W2_W7_MB_crowding <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2-W7 MB variables hacinamiento 24 08 20.sav")
W2_MB_crowding <- W2_W7_MB_crowding %>% 
  dplyr::select(id_per, hacin_dormitorios_w2, hacin_dormitorioscat_w2) %>% 
  rename(hacin_dormitorioscat = hacin_dormitorioscat_w2,
         hacin_dormitorios = hacin_dormitorios_w2)


MB_W2 <- left_join(MB_W2, W2_MB_crowding, by = c("id_per"))


# BDM

W2_BdM <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2 BdM Salud Mental 21 07 22.sav")
W2_BdM_more <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2 BdM Módulos faltantes 23 04 25.sav")
BdM_W2 <- left_join(W2_BdM, W2_BdM_more, by = c("id_per"))

W2_W7_BdM_crowding <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2-W7 BdM variables hacinamiento 24 08 20.sav")
W2_BdM_crowding <- W2_W7_BdM_crowding %>% 
  dplyr::select(id_per, hacin_dormitorios_w2, hacin_dormitorioscat_w2) %>% 
  rename(hacin_dormitorioscat = hacin_dormitorioscat_w2,
         hacin_dormitorios = hacin_dormitorios_w2)

BdM_W2 <- left_join(BdM_W2, W2_BdM_crowding, by = c("id_per"))

dat_2 <- bind_rows(BdM_W2, MB_W2)

colnames(dat_2)<-paste(colnames(dat_2),"W2",sep="_")
dat_2 <- dat_2 %>% 
  rename(id_per = id_per_W2)

# Both waves
dat1.2 <- right_join(dat_1, dat_2, by = "id_per")


# Wave 3 --------------------------------------------------------------------------------------
# MB

W3_MB <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W3 MB Salud Mental 21 07 21.sav")
W3_MB_more <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W3 MB Módulos faltantes 23 04 25.sav")
MB_W3 <- left_join(W3_MB, W3_MB_more, by = c("id_per"))

W2_W7_MB_crowding <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2-W7 MB variables hacinamiento 24 08 20.sav")
W3_MB_crowding <- W2_W7_MB_crowding %>% 
  dplyr::select(id_per, hacin_dormitorios_w3, hacin_dormitorioscat_w3) %>% 
  rename(hacin_dormitorioscat = hacin_dormitorioscat_w3,
         hacin_dormitorios = hacin_dormitorios_w3)


MB_W3 <- left_join(MB_W3, W3_MB_crowding, by = c("id_per"))

# BDM  

W3_BdM <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W3 BdM Salud Mental 21 07 22.sav")
W3_BdM_more <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2 BdM Módulos faltantes 23 04 25.sav")
BdM_W3 <- left_join(W3_BdM, W3_BdM_more, by = c("id_per"),
                    suffix = c("", ".duplicate"))


W2_W7_BdM_crowding <- read_sav("C:/Users/56949/Desktop/Phd PUC/TESIS/DRIVE- RUCAS-Gabriel GM/01. Bases de datos/W2-W7 BdM variables hacinamiento 24 08 20.sav")
W3_BdM_crowding <- W2_W7_BdM_crowding %>% 
  dplyr::select(id_per, hacin_dormitorios_w3, hacin_dormitorioscat_w3)%>% 
  rename(hacin_dormitorioscat = hacin_dormitorioscat_w3,
         hacin_dormitorios = hacin_dormitorios_w3)


BdM_W3 <- left_join(BdM_W3, W3_BdM_crowding, by = c("id_per"))

BdM_W3 <- BdM_W3 %>% 
          mutate (O18 = as.character(O18))

dat_3 <- bind_rows(BdM_W3, MB_W3)

colnames(dat_3)<-paste(colnames(dat_3),"W3",sep="_")

dat_3 <- dat_3 %>% 
  rename(id_per = id_per_W3)

dat <- right_join(dat1.2, dat_3, by = "id_per")

# Variable transformations --------------------------------------------------------------------

#MENTAL HEALTH

# GHQ -----------------------------------------------------------------------------------------

#WAVE 1

dat <- dat %>%                           #converting to likert score used by goldberg
  mutate(DE1 = as.numeric(DE1) - 1 ,
         DE2 = as.numeric(DE2) - 1,
         DE3 = as.numeric(DE3) - 1,
         DE4 = as.numeric(DE4) - 1,
         DE5 = as.numeric(DE5) - 1,
         DE6 = as.numeric(DE6) - 1,
         DE7 = as.numeric(DE7) - 1,
         DE8 = as.numeric(DE8) - 1,
         DE9 = as.numeric(DE9) - 1,
         DE10 = as.numeric(DE10) - 1,
         DE11 = as.numeric(DE11) - 1,
         DE12 = as.numeric(DE12) - 1
  )

dat <- dat %>% 
  mutate(total_ghq_W1 = DE1 + DE2 + DE3 + DE4 + DE5 + DE6 +  DE7 + 
           DE8 + DE9 + DE10 +  DE11 + DE12, 
         dysphoria = DE2 + DE5 +  DE6 + DE9,
         social_dysfunction = DE1 + DE3 + DE4 + DE7 + DE8 + DE12,
         loss_confidence = DE10 + DE11)


#WAVE 2

dat <- dat %>%                           #converting to likert score used by goldberg
  mutate(DE1_W2 = as.numeric(DE1_W2) - 1 ,
         DE2_W2 = as.numeric(DE2_W2) - 1,
         DE3_W2 = as.numeric(DE3_W2) - 1,
         DE4_W2 = as.numeric(DE4_W2) - 1,
         DE5_W2 = as.numeric(DE5_W2) - 1,
         DE6_W2 = as.numeric(DE6_W2) - 1,
         DE7_W2 = as.numeric(DE7_W2) - 1,
         DE8_W2 = as.numeric(DE8_W2) - 1,
         DE9_W2 = as.numeric(DE9_W2) - 1,
         DE10_W2 = as.numeric(DE10_W2) - 1,
         DE11_W2 = as.numeric(DE11_W2) - 1,
         DE12_W2 = as.numeric(DE12_W2) - 1
  )


dat <- dat %>% 
  mutate(total_ghq_W2 = DE1_W2 + DE2_W2  + DE3_W2  + DE4_W2  + DE5_W2  + DE6_W2  + 
           DE7_W2  + DE8_W2  + DE9_W2  + DE10_W2  +  DE11_W2  + DE12_W2,
         dysphoria_W2 = DE2_W2 + DE5_W2 +  DE6_W2 + DE9_W2,
         social_dysfunction_W2 = DE1_W2 + DE3_W2 + DE4_W2 + DE7_W2 + DE8_W2 + DE12_W2,
         loss_confidence_W2 = DE10_W2 + DE11_W2)


#WAVE 3


dat <- dat %>%                           
  mutate(DE1_W3 = as.numeric(DE1_W3) - 1 ,
         DE2_W3 = as.numeric(DE2_W3) - 1,
         DE3_W3 = as.numeric(DE3_W3) - 1,
         DE4_W3 = as.numeric(DE4_W3) - 1,
         DE5_W3 = as.numeric(DE5_W3) - 1,
         DE6_W3 = as.numeric(DE6_W3) - 1,
         DE7_W3 = as.numeric(DE7_W3) - 1,
         DE8_W3 = as.numeric(DE8_W3) - 1,
         DE9_W3 = as.numeric(DE9_W3) - 1,
         DE10_W3 = as.numeric(DE10_W3) - 1,
         DE11_W3 = as.numeric(DE11_W3) - 1,
         DE12_W3 = as.numeric(DE12_W3) - 1
  )


dat <- dat %>% 
  mutate(total_ghq_W3 = DE1_W3 + DE2_W3  + DE3_W3  + DE4_W3  + DE5_W3  + DE6_W3+ 
           DE7_W3  + DE8_W3  + DE9_W3  + DE10_W3  +  DE11_W3  + DE12_W3,
         dysphoria_W3 = DE2_W3 + DE5_W3 +  DE6_W3 + DE9_W3,
         social_dysfunction_W3 = DE1_W3 + DE3_W3 + DE4_W3 + DE7_W3 + DE8_W3 + DE12_W3,
         loss_confidence_W3 = DE10_W3 + DE11_W3)



#DEMOGRAPHICS

dat$H3 <- factor(dat$H3,     #Sex                 ---> this concept is used in the survey
                 levels = c("1", "2", "3", "99"),
                 labels =  c("Man", "Woman", "Other", "NR")) 


#Re categorized Age and Education

dat <- dat %>% 
  mutate(age_group = ifelse(edad >= 60, ">= 60",   
                            ifelse(edad >= 46 & edad < 60, "46 - 59",
                                   ifelse(edad  >= 36 & edad < 46, "36 - 45",
                                          ifelse(edad >= 26 & edad < 36, "26 - 35","18 - 25")))),
         educ_group = ifelse(H7 < 7 & H7 >= 1, "1", #basic not completed
                             ifelse(H7 == 7, "2",        # Basic completed   
                                    ifelse(H7 > 7 & H7 < 13, "3", #media completed
                                           ifelse(H7 >= 13  & H7 < 18, "4", #superior
                                                  NA)))))

dat$educ_group <- factor(dat$educ_group, 
                         levels = c("1","2","3","4"),
                         labels = c("Low incomplete",
                                    "Low complete",
                                    "Mid",
                                    "High"))

dat$educ_group <- fct_collapse(dat$educ_group, Low = c("Low incomplete", "Low complete"))

dat <- dat %>% 
  mutate(educ_group = case_when(
    educ_group == "High" ~ 3,
    educ_group == "Mid" ~ 2,
    educ_group == "Low" ~ 1
  ))



# Module V. Household -------------------------------------------------------


dat <- dat %>% 
  mutate(is_woman = ifelse(H3 == "Woman", 1, 0)) %>% 
  group_by(id_hog) %>% 
  mutate(prop_women = mean(is_woman)) %>% 
  ungroup()

dat <- dat %>% 
  group_by(id_hog) %>% 
  mutate(
    mean_age = mean(edad, na.rm = TRUE),
    prop_under_10 = mean(edad < 10, na.rm = TRUE)
  ) %>% 
  ungroup()



dat$V1 <- factor(dat$V1,   # Satisfaction with house
                 levels = c("1", "2", "3", "4","5", 
                            "88", "99"), 
                 labels = c("Muy insatisfecho", "insatisfecho", 
                            "Ni satisfecho ni insatistecho", "satisfecho",
                            "Muy satisfecho", "NS", "NR"))

#house conditions 


dat$space <- as.numeric(dat$V5) # Satisfaction with space    
dat$space_W2 <- as.numeric(dat$V5_W2)                        
dat$space_W3 <- as.numeric(dat$V5_W3)

dat$noise  <- as.numeric(dat$MC5) # Noise isolation 
dat$noise_W2  <- as.numeric(dat$MC5_W2)
dat$noise_W3  <- as.numeric(dat$MC5_W3)


dat$temp <- as.numeric(dat$MC1)  # Temperature 
dat$temp_W2  <- as.numeric(dat$MC1_W2) 
dat$temp_W3  <- as.numeric(dat$MC1_W3)  
 
dat$light  <- as.numeric(dat$MC3) # Natural light 
dat$light_W2  <- as.numeric(dat$MC3_W2) 
dat$light_W3  <- as.numeric(dat$MC3_W3)



table(MB$MC5)



#Module F. Familiar conflicts ---------------------------------------



dat$F4 <- factor(dat$F4,    #can you have Private talks?
                 levels = c("1", "2", "3", "4","5", 
                            "77", "88", "99"),
                 labels = c("always", "almost always", "sometimes", "almost never",
                            "never", "NA", "NS", "NR"))


# F5 is only for people who live with others, then NA comes to NEVER



dat$F5 <- factor(dat$F5,   #there is conflicts due to using places?
                 levels = c("1", "2", "3", "4","5", 
                            "77", "88", "99"),
                 labels = c("always", "almost always", "sometimes", "almost never",
                            "never", "NA", "NS", "NR"))


dat <- dat %>% 
  mutate(F4_W3 = ifelse(F4_W3 == 77, 5, F4_W3),
    F5 = ifelse(F5 == 77, 5, F5),
    F5_W3 = ifelse(F5_W3 == 77, 5, F5_W3)) #who live alone, then never have problem by spaces


#### Rev scores to higher score represents MORE conflicts

dat <- dat %>% 
  mutate(F5_rev = 6 - as.numeric(F5),
         F5_W2_rev = 6 - as.numeric(F5_W2),
         F5_W3_rev = 6 - as.numeric(F5_W3))

dat$F6 <- factor(dat$F6,   #Can you invite family and friends (leisure time)?
                 levels = c("1", "2", "3", "4","5", 
                            "77", "88", "99"),
                 labels = c("always", "almost always", "sometimes", "almost never",
                            "never", "NA", "NS", "NR"))

dat <- dat  %>% filter(F6_W2 < 77,
                F6_W3 < 77) 

### Familiar conflicts score

dat <- dat %>% 
  mutate(across(c(F4, F6, F4_W2, F6_W2, F4_W3, F6_W3), as.numeric))

dat <- dat %>% 
  mutate(f_conf = F4 + F5_rev + F6,
         f_conf_W2 = F4_W2 + F5_W2_rev + F6_W2,
         f_conf_W3 = F4_W3 + F5_W3_rev + F6_W3) %>% 
  mutate(zfconf = scale(f_conf),
         zfconf_W2 = scale(f_conf_W2),
         zfconf_W3 = scale(f_conf_W3))


dat  %>% 
  dplyr::select(F4, F4_W2, F4_W3, F6,
         F5_rev, F5_W2, F5_W2_rev, F5_W3, F5_W3_rev,
         f_conf, f_conf_W2, f_conf_W3) %>%    
psych::describe()


dat %>% dplyr::select(F4, F5_rev, F6) %>%
  psych::alpha()

#intervention 

dat <- dat %>% mutate(inter= case_when(
  estado_intervencion == 1 ~ 0,
  estado_intervencion == 3 | 4 ~ 1),
  inter_W2 = case_when(
    estado_intervencion == 1 ~ 0,
    estado_intervencion == 3 | 4 ~ 1))


#Sample Criteria exclusion  


dat <- dat %>% filter (!is.na(total_ghq_W1))


# i) Descriptives -------------------------------------------------------------------------------------

dat <- dat  %>% 
  dplyr::select(id_per, edad, educ_group, mean_age, prop_women, prop_under_10, Piso, hacinamiento_NOS,
                folio_villa, H3, inter,inter_W2, total_integrantes_hogar,
                dysphoria, dysphoria_W2, dysphoria_W3,                                  # Outcome : Mental health
                social_dysfunction, social_dysfunction_W2, social_dysfunction_W3,
                loss_confidence,loss_confidence_W2, loss_confidence_W3,
                f_conf, f_conf_W2, f_conf_W3,    #Mediator : Family conflicts
                zfconf, zfconf_W2, zfconf_W3, 
                F4, F5_rev, F6,
                F4_W2, F5_W2_rev, F6_W2,
                F4_W3, F5_W3_rev, F6_W3,
                hacin_dormitorios, hacin_dormitoriosrec, hacin_dormitorioscat,  #Exposure
                hacin_dormitorios_W2, hacin_dormitorioscat_W2, 
                hacin_dormitorios_W3,hacin_dormitorioscat_W3, 
                space, space_W2, space_W3,  
                V1, V1_W2, V1_W3,
                DE2_W3, DE5_W3, DE6_W3, DE9_W3, #GHQ W3
                DE1_W3, DE3_W3,DE4_W3, DE7_W3, DE8_W3, DE12_W3,
                DE10_W3,  DE11_W3,
                DE2_W2, DE5_W2,  DE6_W2, DE9_W2, #GHQ W2
                DE1_W2, DE3_W2, DE4_W2, DE7_W2, DE8_W2, DE12_W2,
                DE10_W2, DE11_W2, 
                DE2, DE5,  DE6, DE9, #GHQ W1
                DE1, DE3, DE4, DE7, DE8, DE12,
                DE10, DE11) 

# OverCrowding variables -------------------------------------------------------------------

dat <- dat %>%   
  mutate(overcrow_t = (hacin_dormitorioscat * 100) + (hacin_dormitorioscat_W2 * 10) + hacin_dormitorioscat_W3) %>% 
  mutate(overcrow_tcat = case_when(                                               
    overcrow_t == 0 ~ 0,                                 # Never
    overcrow_t %in% c(110, 100) ~ 1,                     # Decreasing
    overcrow_t == 10 ~ 2,                                # Temporal increasing
    overcrow_t == 101 ~ 3,                               # Temporal decreasing
    overcrow_t %in% c(11, 1) ~ 4,                        # Increasing
    overcrow_t == 111 ~ 5                                # Always
  )) %>%
  mutate(overcrow_tcat = factor(overcrow_tcat, 
                                levels = c(0, 1, 2, 3, 4, 5),
                                labels = c("Never", "Decreasing", "Temp_inc", "Temp_dec", "Increasing", "Always"),
                                ordered = TRUE)) %>% 
  mutate(alone = case_when (
    total_integrantes_hogar == 1 ~ 1,
    total_integrantes_hogar > 1 ~ 0)) %>% 
  mutate(quantile_overcrow = case_when(                             #create quantile overcrowding variable
    hacin_dormitorios <= quantile(hacin_dormitorios, 0.25, na.rm = TRUE) ~ 1,
    hacin_dormitorios <= quantile(hacin_dormitorios, 0.50, na.rm = TRUE) ~ 2,
    hacin_dormitorios <= quantile(hacin_dormitorios, 0.75, na.rm = TRUE) ~ 3,
    TRUE ~ 4
  ))

#Lower Criteria >2 PPR    3 quartile AVV, 
dat <- dat %>% 
  mutate(over_avv = case_when(
    hacin_dormitorios >2 ~ 1,
    TRUE ~ 0),
  over_avv_W2 = case_when(
    hacin_dormitorios_W2 >2 ~ 1,
    TRUE ~ 0),
  over_avv_W3 = case_when(
    hacin_dormitorios_W3 >2 ~ 1,
    TRUE ~ 0
  ))

#trajectories with alternative criteria (AVV)
dat <- dat %>%                      
  mutate(overavv_t = (over_avv * 100) + (over_avv_W2 * 10) + over_avv_W3) %>% 
  mutate(overavv_t_cat = case_when(                                               
    overavv_t == 0 ~ 0,                                 # Never
    overavv_t %in% c(110, 100) ~ 1,                     # Decreasing
    overavv_t == 10 ~ 2,                                # Temporal increasing
    overavv_t == 101 ~ 3,                               # Temporal decreasing
    overavv_t %in% c(11, 1) ~ 4,                        # Increasing
    overavv_t == 111 ~ 5                                # Always
  )) %>%
  mutate(overavv_t_cat = factor(overavv_t_cat, 
                                levels = c(0, 1, 2, 3, 4, 5),
                                labels = c("Never", "Decreasing", "Temp_inc", "Temp_dec", "Increasing", "Always"),
                                ordered = TRUE)) %>% 
  dummy_cols(select_columns = "overavv_t_cat", remove_selected_columns = FALSE)%>%
  rename_with(~ gsub("overavv_t_cat_", "", .), starts_with("overavv_t_cat_")) %>% 
  dplyr::select(-Never)
  

dat <- dat %>% 
  mutate(educ = case_when(
    educ_group == "High" ~ 0,
    educ_group == "Mid" ~ 1,
    educ_group == "Low" ~ 2,
    TRUE ~ NA_real_
  ),
  neigh =  case_when(
    folio_villa == "Bdm" ~ 0,
    folio_villa == "MB" ~ 1,
    TRUE ~ NA_real_
  ))

dat$H3 <- droplevels(dat$H3)

#Exclusion Criteria 

dat <- dat %>% filter(alone == 0,         #Exclude alone people 
                     !is.na(overcrow_tcat), # Exclude missing values in overcrowding
                     !is.na(overavv_t_cat)) 


dat <- dat %>% 
  mutate(zdysphoria = scale(dysphoria),
         zdysphoria_W2 = scale(dysphoria_W2),
         zdysphoria_W3 = scale(dysphoria_W3),
         zsocial_dysfunction = scale(social_dysfunction),
         zsocial_dysfunction_W2 = scale(social_dysfunction_W2),
         zsocial_dysfunction_W3 = scale(social_dysfunction_W3),
         zloss_confidence = scale(loss_confidence),
         zloss_confidence_W2 = scale(loss_confidence_W2),
         zloss_confidence_W3 = scale(loss_confidence_W3))


#export
write.csv(dat, "C:/Users/56949/Desktop/Phd PUC/TESIS/Rucas_Tesis/dat_paper2.csv")

file_path <- "C:/Users/56949/Desktop/Phd PUC/TESIS/Paper 2/dat_paper2.dta"
write_dta(dat, file_path, version = 12)
file_path <- "C:/Users/56949/Desktop/Phd PUC/TESIS/Paper 2/dat_paper2.sav"
write_sav(dat, file_path)


#CASEN

dat %>%
  filter(H3 == "Man") %>%
  count(over_avv_W3) %>%
  mutate(proportion = n / sum(n))

dat %>%
  count(H3) %>%
  mutate(proportion = n / sum(n))

dat %>%
  filter(H3 == "Woman") %>%
  count(hacin_dormitorioscat_W2) %>%
  mutate(proportion = n / sum(n))

dat %>%
  filter(H3 == "Woman") %>%
  count(overcrow_tcat) %>%
  mutate(proportion = n / sum(n))

# >2 PPR

dat %>%
  filter(H3 == "Woman") %>%
  count(overavv_t_cat) %>%
  mutate(proportion = n / sum(n))

dat %>%
  filter(H3 == "Woman") %>%
  count(over_avv) %>%
  mutate(proportion = n / sum(n))

dat %>%
  filter(H3 == "Woman") %>% 
  dplyr::select(edad, f_conf, f_conf_W2, f_conf_W3,
                      F4, F5_rev, F6,
                      F4_W2, F5_W2_rev, F6_W2,
                      F4_W3, F5_W3_rev, F6_W3,
                      space, space_W2, space_W3,
                      dysphoria, dysphoria_W2, dysphoria_W3,                                  # Outcome : Mental health
                      social_dysfunction, social_dysfunction_W2, social_dysfunction_W3,
                      loss_confidence,loss_confidence_W2, loss_confidence_W3) %>% 
  psych::describe()

dat %>%
  filter(H3 == "Man") %>% 
  dplyr::select(edad, f_conf, f_conf_W2, f_conf_W3,
                F4, F5_rev, F6,
                F4_W2, F5_W2_rev, F6_W2,
                F4_W3, F5_W3_rev, F6_W3,
                space, space_W2, space_W3,
                dysphoria, dysphoria_W2, dysphoria_W3,                                  # Outcome : Mental health
                social_dysfunction, social_dysfunction_W2, social_dysfunction_W3,
                loss_confidence,loss_confidence_W2, loss_confidence_W3) %>% 
  psych::describe()




#Plot continuous PPR by outcome --------------------------------------------------------------

plot_ghq_subscale <- function(data, y_var, y_label) {
  data %>% 
    ggplot(aes(x = hacin_dormitorios, y = {{y_var}}, color = H3)) +
    geom_jitter(alpha = 0.3) +
    geom_smooth() +
    labs(x = "PPR", 
         y = y_label,
         color = "Gender") +
    theme_minimal()
} #function by GENDER

plot1 <-plot_ghq_subscale(dat, zdysphoria, "Anx/Dep symptoms")
plot2 <-plot_ghq_subscale(dat, zsocial_dysfunction, "Social dysfunction")
plot3 <-plot_ghq_subscale(dat, zloss_confidence, "Loss of confidence")
plot4 <- plot_ghq_subscale(dat, zfconf, "Family conflicts")

# Combine the plots
combined_plot <- (plot1 + plot2 + plot4 + plot4) + 
  plot_layout(ncol = 2, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)

plot_ghq_subscale <- function(data, y_var, y_label) {
  data %>% 
    ggplot(aes(x = hacin_dormitorios, y = {{y_var}}, color = folio_villa)) +
    geom_jitter(alpha = 0.3) +
    geom_smooth() +
    labs(x = "PPR", 
         y = y_label,
         color = "Neighborhood") +
    theme_minimal()
} #function by Neighborhood

# Usage examples:
plot1 <-plot_ghq_subscale(dat, zdysphoria, "Anx/Dep symptoms")
plot2 <-plot_ghq_subscale(dat, zsocial_dysfunction, "Social dysfunction")
plot3 <-plot_ghq_subscale(dat, zloss_confidence, "Loss of confidence")
plot4 <- plot_ghq_subscale(dat, zfconf, "Family conflicts")

# Combine the plots
combined_plot <- (plot1 + plot2 + plot4 + plot4) + 
  plot_layout(ncol = 2, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)


# i) Table 1 ---------------------------------


# TABLA DESCRIPTIVA POR GÉNERO Y OLA
library(dplyr)
library(knitr)
library(kableExtra)

# Función para calcular estadísticas descriptivas
calc_descriptives <- function(data, var_name) {
  # Verificar si la variable existe
  if(!var_name %in% names(data)) {
    return("--")
  }
  
  # Para variables de overcrowding (binarias), mostrar N (%)
  if(var_name %in% c("over_avv", "over_avv_W2", "over_avv_W3")) {
    n_total <- sum(!is.na(data[[var_name]]))
    n_overcrowded <- sum(data[[var_name]] == 1, na.rm = TRUE)
    prop <- round(n_overcrowded/n_total * 100, 1)
    return(paste0(n_overcrowded, " (", prop, "%)"))
  }
  
  # Para variables numéricas continuas, mostrar mean (SD)
  if(is.numeric(data[[var_name]])) {
    n <- sum(!is.na(data[[var_name]]))
    mean_val <- round(mean(data[[var_name]], na.rm = TRUE), 2)
    sd_val <- round(sd(data[[var_name]], na.rm = TRUE), 2)
    return(paste0(mean_val, " (", sd_val, ")"))
  } 
  
  return("--")
}

# Función para calcular N por ola
calc_n <- function(data, vars_wave) {
  # Para variables de overcrowding, usar las específicas
  overcrowding_vars <- c("over_avv", "over_avv_W2", "over_avv_W3")
  
  # Si alguna de las variables de la ola es de overcrowding, usar esa
  overcrowd_in_wave <- intersect(vars_wave, overcrowding_vars)
  if(length(overcrowd_in_wave) > 0) {
    var <- overcrowd_in_wave[1]
    if(var %in% names(data)) {
      return(sum(!is.na(data[[var]])))
    }
  }
  
  # Para otras variables, buscar la primera variable no NA de esa ola
  for(var in vars_wave) {
    if(var %in% names(data)) {
      n <- sum(!is.na(data[[var]]))
      if(n > 0) return(n)
    }
  }
  return(0)
}

# Crear tabla descriptiva
create_descriptive_table <- function(data) {
  
  # Verificar variables de overcrowding
  overcrowd_vars <- c("over_avv", "over_avv_W2", "over_avv_W3")
  missing_overcrowd <- overcrowd_vars[!overcrowd_vars %in% names(data)]
  
  if(length(missing_overcrowd) > 0) {
    cat("ADVERTENCIA: Variables de overcrowding faltantes:", paste(missing_overcrowd, collapse = ", "), "\n")
    cat("Variables de overcrowding disponibles:", paste(overcrowd_vars[overcrowd_vars %in% names(data)], collapse = ", "), "\n")
  }
  
  # Separar por género
  women_data <- data %>% filter(H3 == "Women")
  men_data <- data %>% filter(H3 == "Men")
  
  cat("Mujeres N =", nrow(women_data), "\n")
  cat("Hombres N =", nrow(men_data), "\n")
  
  # Definir variables por ola
  wave1_vars <- c("edad", "f_conf", "F4", "F5_rev", "F6", "space", 
                  "dysphoria", "social_dysfunction", "loss_confidence", "over_avv")
  wave2_vars <- c("f_conf_W2", "F4_W2", "F5_W2_rev", "F6_W2", "space_W2", 
                  "dysphoria_W2", "social_dysfunction_W2", "loss_confidence_W2", "over_avv_W2")
  wave3_vars <- c("f_conf_W3", "F4_W3", "F5_W3_rev", "F6_W3", "space_W3", 
                  "dysphoria_W3", "social_dysfunction_W3", "loss_confidence_W3", "over_avv_W3")
  
  # Calcular N por ola
  women_n1 <- calc_n(women_data, wave1_vars)
  women_n2 <- calc_n(women_data, wave2_vars)  
  women_n3 <- calc_n(women_data, wave3_vars)
  
  men_n1 <- calc_n(men_data, wave1_vars)
  men_n2 <- calc_n(men_data, wave2_vars)
  men_n3 <- calc_n(men_data, wave3_vars)
  
  # Crear estructura de tabla
  table_data <- data.frame(
    Variable = character(),
    Women_W1_N = character(),
    Women_W1_Stats = character(),
    Women_W2_N = character(), 
    Women_W2_Stats = character(),
    Women_W3_N = character(),
    Women_W3_Stats = character(),
    Men_W1_N = character(),
    Men_W1_Stats = character(),
    Men_W2_N = character(),
    Men_W2_Stats = character(),
    Men_W3_N = character(),
    Men_W3_Stats = character(),
    stringsAsFactors = FALSE
  )
  
  # Función helper para agregar filas
  add_row <- function(var_label, w1_var = NA, w2_var = NA, w3_var = NA) {
    
    # Mujeres
    w_w1_n <- if(!is.na(w1_var) && w1_var %in% names(women_data)) sum(!is.na(women_data[[w1_var]])) else ""
    w_w1_stats <- if(!is.na(w1_var) && w1_var %in% names(women_data)) calc_descriptives(women_data, w1_var) else ""
    
    w_w2_n <- if(!is.na(w2_var) && w2_var %in% names(women_data)) sum(!is.na(women_data[[w2_var]])) else ""
    w_w2_stats <- if(!is.na(w2_var) && w2_var %in% names(women_data)) calc_descriptives(women_data, w2_var) else ""
    
    w_w3_n <- if(!is.na(w3_var) && w3_var %in% names(women_data)) sum(!is.na(women_data[[w3_var]])) else ""
    w_w3_stats <- if(!is.na(w3_var) && w3_var %in% names(women_data)) calc_descriptives(women_data, w3_var) else ""
    
    # Hombres
    m_w1_n <- if(!is.na(w1_var) && w1_var %in% names(men_data)) sum(!is.na(men_data[[w1_var]])) else ""
    m_w1_stats <- if(!is.na(w1_var) && w1_var %in% names(men_data)) calc_descriptives(men_data, w1_var) else ""
    
    m_w2_n <- if(!is.na(w2_var) && w2_var %in% names(men_data)) sum(!is.na(men_data[[w2_var]])) else ""
    m_w2_stats <- if(!is.na(w2_var) && w2_var %in% names(men_data)) calc_descriptives(men_data, w2_var) else ""
    
    m_w3_n <- if(!is.na(w3_var) && w3_var %in% names(men_data)) sum(!is.na(men_data[[w3_var]])) else ""
    m_w3_stats <- if(!is.na(w3_var) && w3_var %in% names(men_data)) calc_descriptives(men_data, w3_var) else ""
    
    return(data.frame(
      Variable = var_label,
      Women_W1_N = w_w1_n,
      Women_W1_Stats = w_w1_stats,
      Women_W2_N = w_w2_n,
      Women_W2_Stats = w_w2_stats, 
      Women_W3_N = w_w3_n,
      Women_W3_Stats = w_w3_stats,
      Men_W1_N = m_w1_n,
      Men_W1_Stats = m_w1_stats,
      Men_W2_N = m_w2_n,
      Men_W2_Stats = m_w2_stats,
      Men_W3_N = m_w3_n,
      Men_W3_Stats = m_w3_stats,
      stringsAsFactors = FALSE
    ))
  }
  
  # Agregar variables a la tabla
  table_data <- rbind(table_data, add_row("Age", "edad", NA, NA))
  table_data <- rbind(table_data, add_row("Overcrowding (PPR>2)", "over_avv", "over_avv_W2", "over_avv_W3"))
  
  # Trayectorias (solo W3)
  if("overavv_t_cat" %in% names(data)) {
    # Calcular proporciones para cada categoría
    women_traj <- women_data %>% filter(!is.na(overavv_t_cat)) %>% count(overavv_t_cat) %>% mutate(prop = round(n/sum(n)*100, 1))
    men_traj <- men_data %>% filter(!is.na(overavv_t_cat)) %>% count(overavv_t_cat) %>% mutate(prop = round(n/sum(n)*100, 1))
    
    table_data <- rbind(table_data, data.frame(
      Variable = "Overcrowding trajectory",
      Women_W1_N = "", Women_W1_Stats = "",
      Women_W2_N = "", Women_W2_Stats = "",  
      Women_W3_N = "", Women_W3_Stats = "",
      Men_W1_N = "", Men_W1_Stats = "",
      Men_W2_N = "", Men_W2_Stats = "",
      Men_W3_N = "", Men_W3_Stats = "",
      stringsAsFactors = FALSE
    ))
    
    # Agregar cada categoría
    for(cat in levels(women_data$overavv_t_cat)) {
      w_n <- women_traj$n[women_traj$overavv_t_cat == cat]
      w_prop <- women_traj$prop[women_traj$overavv_t_cat == cat]
      m_n <- men_traj$n[men_traj$overavv_t_cat == cat]  
      m_prop <- men_traj$prop[men_traj$overavv_t_cat == cat]
      
      if(length(w_n) == 0) { w_n <- 0; w_prop <- 0 }
      if(length(m_n) == 0) { m_n <- 0; m_prop <- 0 }
      
      table_data <- rbind(table_data, data.frame(
        Variable = paste0("  ", cat),
        Women_W1_N = "", Women_W1_Stats = "",
        Women_W2_N = "", Women_W2_Stats = "",
        Women_W3_N = w_n, Women_W3_Stats = paste0(w_prop, "%"),
        Men_W1_N = "", Men_W1_Stats = "", 
        Men_W2_N = "", Men_W2_Stats = "",
        Men_W3_N = m_n, Men_W3_Stats = paste0(m_prop, "%"),
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # Family conflicts over space
  table_data <- rbind(table_data, add_row("Family conflicts over space", NA, NA, NA))
  table_data <- rbind(table_data, add_row("  Total score", "f_conf", "f_conf_W2", "f_conf_W3"))
  table_data <- rbind(table_data, add_row("  Private conversation", "F4", "F4_W2", "F4_W3"))
  table_data <- rbind(table_data, add_row("  Compete and fight for spaces", "F5_rev", "F5_W2_rev", "F5_W3_rev"))
  table_data <- rbind(table_data, add_row("  Celebrating and inviting", "F6", "F6_W2", "F6_W3"))
  
  # Dwelling size satisfaction
  table_data <- rbind(table_data, add_row("Dwelling size satisfaction", "space", "space_W2", "space_W3"))
  
  # Mental health (GHQ-12)
  table_data <- rbind(table_data, add_row("Mental health (GHQ-12)", NA, NA, NA))
  table_data <- rbind(table_data, add_row("  Anxiety Depression symptoms", "dysphoria", "dysphoria_W2", "dysphoria_W3"))
  table_data <- rbind(table_data, add_row("  Social dysfunction", "social_dysfunction", "social_dysfunction_W2", "social_dysfunction_W3"))
  table_data <- rbind(table_data, add_row("  Loss of confidence", "loss_confidence", "loss_confidence_W2", "loss_confidence_W3"))
  
  return(table_data)
}

# Ejecutar función
descriptive_table <- create_descriptive_table(dat)

# Crear tabla formateada
formatted_table <- descriptive_table %>%
  kable(col.names = c("", 
                      rep(c("N", "x̄ (S.D)"), 3),  # Women: W1, W2, W3
                      rep(c("N", "x̄ (S.D)"), 3)), # Men: W1, W2, W3
        align = c("l", rep("c", 12))) %>%
  kable_styling(bootstrap_options = c("striped", "hover")) %>%
  add_header_above(c(" " = 1, 
                     "Wave 1" = 2, "Wave 2" = 2, "Wave 3" = 2,
                     "Wave 1" = 2, "Wave 2" = 2, "Wave 3" = 2)) %>%
  add_header_above(c(" " = 1, "Women" = 6, "Men" = 6)) %>%
  column_spec(1, bold = TRUE, width = "3cm") %>%
  row_spec(which(grepl("^[A-Z]", descriptive_table$Variable) & 
                   !grepl("^  ", descriptive_table$Variable)), bold = TRUE)

# Mostrar tabla
print(formatted_table)

# También crear versión para copiar a Excel (tab-delimited)
write.table(descriptive_table, "descriptive_table.txt", 
            sep = "\t", row.names = FALSE, quote = FALSE)

cat("Tabla guardada como 'descriptive_table.txt' para Excel\n")
cat("Dimensiones de la tabla:", nrow(descriptive_table), "filas\n")




# Plot trajectories ---------------------------------------------------------------------------

# CÓDIGO CORREGIDO - Solo Never vs Always

library(RColorBrewer)
library(ggplot2)
library(reshape2)
library(dplyr)
library(patchwork)

# Filtrar y limpiar niveles CORRECTAMENTE
dat_clean <- dat %>%
  mutate(H3 = recode(H3,
                     "Woman" = "Women",
                     "Man" = "Men")) %>% 
  filter(overavv_t_cat %in% c("Never", "Always")) %>% 
  mutate(overavv_t_cat = droplevels(overavv_t_cat))  # CORRECCIÓN: usar mutate()

# Verificar que solo quedan 2 niveles
cat("Niveles restantes:", levels(dat_clean$overavv_t_cat), "\n")
cat("Distribución Never vs Always:\n")
print(table(dat_clean$overavv_t_cat))

# Función de gráficos - SIMPLIFICADA para solo 2 categorías
create_plot_simple <- function(data, variable_prefix, title) {
  # Create long format data
  dat_long <- data %>%
    filter(!is.na(overavv_t_cat)) %>%
    dplyr::select(H3, overavv_t_cat, starts_with(variable_prefix)) %>%
    reshape2::melt(id.vars = c("H3", "overavv_t_cat"),
                   variable.name = "Wave",
                   value.name = "Value") %>% 
    mutate(H3 = factor(H3, levels = c("Women", "Men")))
  
  # Summarize data
  dat_summary <- dat_long %>%
    group_by(H3, overavv_t_cat, Wave) %>%
    summarise(
      mean_value = mean(Value, na.rm = TRUE),
      se_value = sd(Value, na.rm = TRUE) / sqrt(n()),
      n_obs = n(),
      .groups = 'drop'
    ) %>% 
    mutate(Wave = factor(Wave, 
                         levels = paste0(variable_prefix, c("", "_W2", "_W3")),
                         labels = c("Wave 1", "Wave 2", "Wave 3")))
  
  # Create plot con solo 2 colores
  ggplot(dat_summary, aes(x = Wave, y = mean_value, 
                          color = overavv_t_cat, group = overavv_t_cat)) +
    geom_point(position = position_dodge(width = 0.2), size = 4) +
    geom_line(position = position_dodge(width = 0.2), size = 1.5) +
    geom_errorbar(aes(ymin = mean_value - se_value, ymax = mean_value + se_value), 
                  width = 0.1, position = position_dodge(width = 0.2), size = 1) +
    facet_wrap(~ H3, ncol = 1, scales = "free_y") +
    ylim(-1.5, 1.5) + 
    labs(title = title,
         x = "", y = "", color = "Overcrowding") +
    theme_minimal() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "bottom",
          text = element_text(size = 12),
          plot.title = element_text(hjust = 0.5)) +
    scale_color_manual(values = c("Never" = "#2E8B57", "Always" = "#DC143C")) +  # Solo 2 colores
    guides(color = guide_legend(override.aes = list(size = 4)))
}

# ALTERNATIVA: Usar forcats (más moderno)
dat_clean_alt <- dat %>%
  mutate(H3 = recode(H3,
                     "Woman" = "Women", 
                     "Man" = "Men")) %>% 
  filter(overavv_t_cat %in% c("Never", "Always")) %>% 
  mutate(overavv_t_cat = forcats::fct_drop(overavv_t_cat))  # Alternativa con forcats

# Crear gráficos
p_dysphoria <- create_plot_simple(dat_clean, "zdysphoria", "Anx/dep symp.")
p_social_dysfunction <- create_plot_simple(dat_clean, "zsocial_dysfunction", "Social Dysfunction")
p_loss_confidence <- create_plot_simple(dat_clean, "zloss_confidence", "Loss of Confidence")
p_fconf <- create_plot_simple(dat_clean, "zfconf", "Family Conflicts")

# Combine the plots
combined_plot <- (p_dysphoria + p_social_dysfunction + p_loss_confidence + p_fconf) + 
  plot_layout(ncol = 4, guides = "collect") & 
  theme(legend.position = "bottom")

# Print the combined plot
print(combined_plot)

# Verificar que la leyenda solo muestra Never y Always
cat("✓ Gráfico creado solo con Never vs Always\n")
cat("✓ Leyenda limpia sin categorías no utilizadas\n")


#ii) REGRESSION ANALYSIS-------- 

run_model1 <- function(dep_var) {
  formula <- as.formula(paste(dep_var, "~ over_avv* H3 + 
                              edad + educ_group + total_integrantes_hogar + prop_women + 
                              prop_under_10 + inter + neigh"))
  # Fit the model
  model <- lm(formula, dat_clean)
  
  # Get the summary of the model
  model_summary <- summary(model)
  
  # Get confidence intervals for the model's coefficients
  model_confint <- confint(model)
  
  # Return the summary and confidence intervals together
  list(summary = model_summary, confint = model_confint)
}

# UNstandardized outcomes
run_model1("dysphoria_W3")
run_model1("social_dysfunction_W3")
run_model1("loss_confidence_W3")
run_model1("f_conf_W3")

# iii) MEDIATION ANALYSIS --------------------------------------------------------------------------

# Women sample ----------------------------------------------------------------------

women_dat <- dat_clean %>%  filter(H3 == "Women") %>% 
  mutate(zdysphoria = scale(dysphoria),
         zdysphoria_W2 = scale(dysphoria_W2),
         zdysphoria_W3 = scale(dysphoria_W3),
         zsocial_dysfunction = scale(social_dysfunction),
         zsocial_dysfunction_W2 = scale(social_dysfunction_W2),
         zsocial_dysfunction_W3 = scale(social_dysfunction_W3),
         zloss_confidence = scale(loss_confidence),
         zloss_confidence_W2 = scale(loss_confidence_W2),
         zloss_confidence_W3 = scale(loss_confidence_W3),
         zfconf_W2 == scale(f_conf_W2))



# Model 1 -------------------------------------------------------------------------------------

set.seed(123) # Set seed for reproducibility

# Define the covariates formula
covariates <- "edad + educ_group + inter + neigh"

run_mediation <- function(mediator_var, outcome_var, treat_var, mediator_name, dat) {
  # Define the formulas
  mediator_formula <- paste(mediator_var, "~", treat_var, "+", covariates)
  outcome_formula <- paste(outcome_var, "~", treat_var, "+", mediator_var, "+", covariates)
  
  # Print the formulas for debugging
  print(paste("Mediator formula:", mediator_formula))
  print(paste("Outcome formula:", outcome_formula))
  
  # Fit the models
  over.mediator <- eval(parse(text = paste0("lm(", mediator_formula, ", dat)")))
  overfit.dv <- eval(parse(text = paste0("lm(", outcome_formula, ", dat)")))
  
  # Perform mediation analysis
  overresults <- mediation::mediate(over.mediator, overfit.dv, treat = treat_var, mediator = mediator_name, boot = TRUE)
  
  # Return the summary
  return(summary(overresults))
}


treat_var <- 'over_avv'

#UNstandardized

#Women 
run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", women_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", women_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", women_dat)

#Women by family conflicts

#Privacy 
run_mediation("F4_W2", "dysphoria_W3", treat_var, "F4_W2", women_dat)
run_mediation("F4_W2", "social_dysfunction_W3", treat_var, "F4_W2", women_dat)
run_mediation("F4_W2", "loss_confidence_W3", treat_var, "F4_W2", women_dat)

#Competing  
run_mediation("F5_W2_rev", "dysphoria_W3", treat_var, "F5_W2_rev", women_dat)
run_mediation("F5_W2_rev", "social_dysfunction_W3", treat_var, "F5_W2_rev", women_dat)
run_mediation("F5_W2_rev", "loss_confidence_W3", treat_var, "F5_W2_rev", women_dat)

#Inviting
run_mediation("F6_W2", "dysphoria_W3", treat_var, "F6_W2", women_dat)
run_mediation("F6_W2", "social_dysfunction_W3", treat_var, "F6_W2", women_dat)
run_mediation("F6_W2", "loss_confidence_W3", treat_var, "F6_W2", women_dat)


#Model 2-------------

# Define the covariates formula
covariates <- "edad + educ_group+ prop_women + prop_under_10 + inter + neigh"

run_mediation <- function(mediator_var, outcome_var, treat_var, mediator_name, dat) {
  # Define the formulas
  mediator_formula <- paste(mediator_var, "~", treat_var, "+", covariates)
  outcome_formula <- paste(outcome_var, "~", treat_var, "+", mediator_var, "+", covariates)
  
  # Print the formulas for debugging
  print(paste("Mediator formula:", mediator_formula))
  print(paste("Outcome formula:", outcome_formula))
  
  # Fit the models
  over.mediator <- eval(parse(text = paste0("lm(", mediator_formula, ", dat)")))
  overfit.dv <- eval(parse(text = paste0("lm(", outcome_formula, ", dat)")))
  
  # Perform mediation analysis
  overresults <- mediation::mediate(over.mediator, overfit.dv, treat = treat_var, mediator = mediator_name, boot = TRUE)
  
  # Return the summary
  return(summary(overresults))
}


treat_var <- 'over_avv'

#UNstandardized

#Women 
run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", women_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", women_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", women_dat)

#Standardized

run_mediation("f_conf_W2", "zdysphoria_W3", treat_var, "f_conf_W2", women_dat)
run_mediation("f_conf_W2", "zsocial_dysfunction_W3", treat_var, "f_conf_W2", women_dat)
run_mediation("f_conf_W2", "zloss_confidence_W3", treat_var, "f_conf_W2", women_dat)


#privacy
run_mediation("F4_W2", "zdysphoria_W3", treat_var, "F4_W2", women_dat)
run_mediation("F4_W2", "zsocial_dysfunction_W3", treat_var, "F4_W2", women_dat)
run_mediation("F4_W2", "zloss_confidence_W3", treat_var, "F4_W2", women_dat)
#competing
run_mediation("F5_W2_rev", "zdysphoria_W3", treat_var, "F5_W2_rev", women_dat)
run_mediation("F5_W2_rev", "zsocial_dysfunction_W3", treat_var, "F5_W2_rev", women_dat)
run_mediation("F5_W2_rev", "zloss_confidence_W3", treat_var, "F5_W2_rev", women_dat)
#inviting
run_mediation("F6_W2", "zdysphoria_W3", treat_var, "F6_W2", women_dat)
run_mediation("F6_W2", "zsocial_dysfunction_W3", treat_var, "F6_W2", women_dat)
run_mediation("F6_W2", "zloss_confidence_W3", treat_var, "F6_W2", women_dat)


#SEM Structural equation modelling -----------------

## Model 3: Multiple mediators -------------------------------------------------------------------------------------


# Sample size computing ----------

# More accurate parameter count for your model
library(lavaan)

# Let's calculate the actual parameters in your model
# Factor loadings (fixed first loading per factor)
loadings <- 9  # 3 + 5 + 1 (minus 3 fixed)

# Factor variances
factor_vars <- 3

# Factor covariances
factor_covs <- 3

# Residual variances for indicators
residual_vars <- 12

# Regression paths
# Mediator equation: 1 + 6 covariates = 7
# Each outcome: 2 + 6 covariates = 8
# Total: 7 + (8 × 3) = 31
regression_paths <- 31

# Intercepts (if estimated)
intercepts <- 12 + 3 + 1  # indicators + factors + mediator

# Total parameters
total_params <- loadings + factor_vars + factor_covs + 
  residual_vars + regression_paths + intercepts
print(paste("Total parameters:", total_params))

# More appropriate sample size calculations
# Based on Kline (2016) and Wolf et al. (2013)

# N:q ratio (cases to parameters)
n_q_ratio_10 <- total_params * 10  # Liberal
n_q_ratio_20 <- total_params * 20  # Conservative

# Based on Jackson (2003) for complex models
n_jackson <- 200 + (total_params * 5)

print(paste("N:q ratio (10:1):", n_q_ratio_10))
print(paste("N:q ratio (20:1):", n_q_ratio_20))
print(paste("Jackson's rule:", n_jackson))


#SEM  Multi-dimensional GHQ-12 Models ---------------
#===================================================================================

## Comprehensive Model: All three GHQ-12 dimensions with covariances
#===================================================================================

# Set up parallel processing
ncores <- detectCores() - 1  # Leave one core free for system processes

### Model A: Single mediator (family conflicts) ---------------

model_comprehensive_a <- '
# Latent variables for all GHQ-12 dimensions
dysph_W3 =~ DE2_W3 + DE5_W3 + DE6_W3 + DE9_W3
social_dys_W3 =~ DE1_W3 + DE3_W3 + DE4_W3 + DE7_W3 + DE8_W3 + DE12_W3
loss_W3 =~ DE10_W3 + DE11_W3

# Covariances between GHQ-12 dimensions
dysph_W3 ~~ social_dys_W3
dysph_W3 ~~ loss_W3
social_dys_W3 ~~ loss_W3

# First mediator (family conflicts)
f_conf_W2 ~ a1 * over_avv + c1 * edad + c2 * educ_group + 
            c3 * prop_women + c4 * prop_under_10 + c5 * inter + c6 * neigh
  
# Outcomes - Dysphoria
dysph_W3 ~ c_dys * over_avv + b1_dys * f_conf_W2 +
           e1_dys * edad + e2_dys * educ_group + e3_dys * prop_women + 
           e4_dys * prop_under_10 + e5_dys * inter + e6_dys * neigh

# Outcomes - Social Dysfunction  
social_dys_W3 ~ c_soc * over_avv + b1_soc * f_conf_W2 +
                e1_soc * edad + e2_soc * educ_group + e3_soc * prop_women + 
                e4_soc * prop_under_10 + e5_soc * inter + e6_soc * neigh

# Outcomes - Loss of Confidence
loss_W3 ~ c_loss * over_avv + b1_loss * f_conf_W2 +
          e1_loss * edad + e2_loss * educ_group + e3_loss * prop_women + 
          e4_loss * prop_under_10 + e5_loss * inter + e6_loss * neigh
  
# Indirect effects for each dimension
indirect_conflicts_dys := a1 * b1_dys
indirect_conflicts_soc := a1 * b1_soc
indirect_conflicts_loss := a1 * b1_loss
  
# Total effects for each dimension
total_dys := c_dys + (a1 * b1_dys)
total_soc := c_soc + (a1 * b1_soc)
total_loss := c_loss + (a1 * b1_loss)
'

### Model B: Parallel mediators (family conflicts + space satisfaction) ---------------

model_comprehensive_b <- '
# Latent variables for all GHQ-12 dimensions
dysph_W3 =~ DE2_W3 + DE5_W3 + DE6_W3 + DE9_W3
social_dys_W3 =~ DE1_W3 + DE3_W3 + DE4_W3 + DE7_W3 + DE8_W3 + DE12_W3
loss_W3 =~ DE10_W3 + DE11_W3

# Covariances between GHQ-12 dimensions
dysph_W3 ~~ social_dys_W3
dysph_W3 ~~ loss_W3
social_dys_W3 ~~ loss_W3

# First mediator (family conflicts)
f_conf_W2 ~ a1 * over_avv + c1 * edad + c2 * educ_group + 
            c3 * prop_women + c4 * prop_under_10 + c5 * inter + c6 * neigh
  
# Second mediator (space satisfaction) - not predicted by first mediator
space_W2 ~ a2 * over_avv + d1 * edad + d2 * educ_group + 
           d3 * prop_women + d4 * prop_under_10 + d5 * inter + d6 * neigh

# Covariance between mediators
f_conf_W2 ~~ space_W2
  
# Outcomes - Dysphoria
dysph_W3 ~ c_dys * over_avv + b1_dys * f_conf_W2 + b2_dys * space_W2 +
           e1_dys * edad + e2_dys * educ_group + e3_dys * prop_women + 
           e4_dys * prop_under_10 + e5_dys * inter + e6_dys * neigh

# Outcomes - Social Dysfunction  
social_dys_W3 ~ c_soc * over_avv + b1_soc * f_conf_W2 + b2_soc * space_W2 +
                e1_soc * edad + e2_soc * educ_group + e3_soc * prop_women + 
                e4_soc * prop_under_10 + e5_soc * inter + e6_soc * neigh

# Outcomes - Loss of Confidence
loss_W3 ~ c_loss * over_avv + b1_loss * f_conf_W2 + b2_loss * space_W2 +
          e1_loss * edad + e2_loss * educ_group + e3_loss * prop_women + 
          e4_loss * prop_under_10 + e5_loss * inter + e6_loss * neigh
  
# Indirect effects for each dimension
indirect_conflicts_dys := a1 * b1_dys
indirect_satisfaction_dys := a2 * b2_dys
indirect_conflicts_soc := a1 * b1_soc
indirect_satisfaction_soc := a2 * b2_soc
indirect_conflicts_loss := a1 * b1_loss
indirect_satisfaction_loss := a2 * b2_loss
  
# Total indirect effects for each dimension
total_indirect_dys := indirect_conflicts_dys + indirect_satisfaction_dys
total_indirect_soc := indirect_conflicts_soc + indirect_satisfaction_soc
total_indirect_loss := indirect_conflicts_loss + indirect_satisfaction_loss

# Total effects for each dimension
total_dys := c_dys + (a1 * b1_dys) + (a2 * b2_dys)
total_soc := c_soc + (a1 * b1_soc) + (a2 * b2_soc)
total_loss := c_loss + (a1 * b1_loss) + (a2 * b2_loss)
'

### Model C: Sequential mediators ---------------

model_comprehensive_c <- '
# Latent variables for all GHQ-12 dimensions
dysph_W3 =~ DE2_W3 + DE5_W3 + DE6_W3 + DE9_W3
social_dys_W3 =~ DE1_W3 + DE3_W3 + DE4_W3 + DE7_W3 + DE8_W3 + DE12_W3
loss_W3 =~ DE10_W3 + DE11_W3

# Covariances between GHQ-12 dimensions
dysph_W3 ~~ social_dys_W3
dysph_W3 ~~ loss_W3
social_dys_W3 ~~ loss_W3

# First mediator (family conflicts)
f_conf_W2 ~ a1 * over_avv + c1 * edad + c2 * educ_group + 
            c3 * prop_women + c4 * prop_under_10 + c5 * inter + c6 * neigh
  
# Second mediator (space satisfaction) predicted by first mediator
space_W2 ~ a2 * over_avv + d * f_conf_W2 +     
           d1 * edad + d2 * educ_group + d3 * prop_women + 
           d4 * prop_under_10 + d5 * inter + d6 * neigh
  
# Outcomes - Dysphoria
dysph_W3 ~ c_dys * over_avv + b1_dys * f_conf_W2 + b2_dys * space_W2 +
           e1_dys * edad + e2_dys * educ_group + e3_dys * prop_women + 
           e4_dys * prop_under_10 + e5_dys * inter + e6_dys * neigh

# Outcomes - Social Dysfunction  
social_dys_W3 ~ c_soc * over_avv + b1_soc * f_conf_W2 + b2_soc * space_W2 +
                e1_soc * edad + e2_soc * educ_group + e3_soc * prop_women + 
                e4_soc * prop_under_10 + e5_soc * inter + e6_soc * neigh

# Outcomes - Loss of Confidence
loss_W3 ~ c_loss * over_avv + b1_loss * f_conf_W2 + b2_loss * space_W2 +
          e1_loss * edad + e2_loss * educ_group + e3_loss * prop_women + 
          e4_loss * prop_under_10 + e5_loss * inter + e6_loss * neigh
  
# Indirect effects for each dimension
indirect_conflicts_dys := a1 * b1_dys                  
indirect_satisfaction_dys := a2 * b2_dys               
indirect_serial_dys := a1 * d * b2_dys
indirect_conflicts_soc := a1 * b1_soc                  
indirect_satisfaction_soc := a2 * b2_soc               
indirect_serial_soc := a1 * d * b2_soc
indirect_conflicts_loss := a1 * b1_loss                  
indirect_satisfaction_loss := a2 * b2_loss               
indirect_serial_loss := a1 * d * b2_loss
  
# Total indirect effects for each dimension
total_indirect_dys := indirect_conflicts_dys + indirect_satisfaction_dys + indirect_serial_dys
total_indirect_soc := indirect_conflicts_soc + indirect_satisfaction_soc + indirect_serial_soc
total_indirect_loss := indirect_conflicts_loss + indirect_satisfaction_loss + indirect_serial_loss

# Total effects for each dimension
total_dys := c_dys + (a1 * b1_dys) + (a2 * b2_dys) + (a1 * d * b2_dys)
total_soc := c_soc + (a1 * b1_soc) + (a2 * b2_soc) + (a1 * d * b2_soc)
total_loss := c_loss + (a1 * b1_loss) + (a2 * b2_loss) + (a1 * d * b2_loss)
'

### Model D:  Sequential mediators + Lagged effects ---------------

model_comprehensive_d <- '
# Latent variables for all waves and dimensions
dysph_W3 =~ DE2_W3 + DE5_W3 + DE6_W3 + DE9_W3
dysph_W2 =~ DE2_W2 + DE5_W2 + DE6_W2 + DE9_W2
dysph =~ DE2 + DE5 + DE6 + DE9

social_dys_W3 =~ DE1_W3 + DE3_W3 + DE4_W3 + DE7_W3 + DE8_W3 + DE12_W3
social_dys_W2 =~ DE1_W2 + DE3_W2 + DE4_W2 + DE7_W2 + DE8_W2 + DE12_W2
social_dys =~ DE1 + DE3 + DE4 + DE7 + DE8 + DE12

loss_W3 =~ DE10_W3 + DE11_W3
loss_W2 =~ DE10_W2 + DE11_W2
loss =~ DE10 + DE11

# Covariances between GHQ-12 dimensions within each wave
# Wave 1
dysph ~~ social_dys
dysph ~~ loss
social_dys ~~ loss

# Wave 2
dysph_W2 ~~ social_dys_W2
dysph_W2 ~~ loss_W2
social_dys_W2 ~~ loss_W2

# Wave 3
dysph_W3 ~~ social_dys_W3
dysph_W3 ~~ loss_W3
social_dys_W3 ~~ loss_W3

# Wave 1 -> Wave 2 relationships (lagged effects)
dysph_W2 ~ dy1_dys * dysph
social_dys_W2 ~ dy1_soc * social_dys
loss_W2 ~ dy1_loss * loss

# First mediator (family conflicts Wave 2)
# MISMO QUE MODEL C + lagged predictors de Wave 1
f_conf_W2 ~ a1 * over_avv + 
            dy2_dys * dysph + dy2_soc * social_dys + dy2_loss * loss +
            c1 * edad + c2 * educ_group + 
            c3 * prop_women + c4 * prop_under_10 + c5 * inter + c6 * neigh
  
# Second mediator (space satisfaction Wave 2) 
# MISMO QUE MODEL C + lagged predictors de Wave 1
space_W2 ~ a2 * over_avv + d * f_conf_W2 +     
           dy3_dys * dysph + dy3_soc * social_dys + dy3_loss * loss +
           d1 * edad + d2 * educ_group + 
           d3 * prop_women + d4 * prop_under_10 + d5 * inter + d6 * neigh
  
# Outcomes (Wave 3) 
# MISMO QUE MODEL C + lagged predictors de Wave 2
dysph_W3 ~ c_dys * over_avv + b1_dys * f_conf_W2 + b2_dys * space_W2 +
           dy6_dys * dysph_W2 +
           e1_dys * edad + e2_dys * educ_group + 
           e3_dys * prop_women + e4_dys * prop_under_10 + 
           e5_dys * inter + e6_dys * neigh

social_dys_W3 ~ c_soc * over_avv + b1_soc * f_conf_W2 + b2_soc * space_W2 +
                dy6_soc * social_dys_W2 +
                e1_soc * edad + e2_soc * educ_group + 
                e3_soc * prop_women + e4_soc * prop_under_10 + 
                e5_soc * inter + e6_soc * neigh

loss_W3 ~ c_loss * over_avv + b1_loss * f_conf_W2 + b2_loss * space_W2 +
          dy6_loss * loss_W2 +
          e1_loss * edad + e2_loss * educ_group + 
          e3_loss * prop_women + e4_loss * prop_under_10 + 
          e5_loss * inter + e6_loss * neigh
  
# Indirect effects for each dimension (IGUALES QUE MODEL C)
indirect_conflicts_dys := a1 * b1_dys                  
indirect_satisfaction_dys := a2 * b2_dys               
indirect_serial_dys := a1 * d * b2_dys
indirect_conflicts_soc := a1 * b1_soc                  
indirect_satisfaction_soc := a2 * b2_soc               
indirect_serial_soc := a1 * d * b2_soc
indirect_conflicts_loss := a1 * b1_loss                  
indirect_satisfaction_loss := a2 * b2_loss               
indirect_serial_loss := a1 * d * b2_loss
  
# Total indirect effects
total_indirect_dys := indirect_conflicts_dys + indirect_satisfaction_dys + indirect_serial_dys
total_indirect_soc := indirect_conflicts_soc + indirect_satisfaction_soc + indirect_serial_soc
total_indirect_loss := indirect_conflicts_loss + indirect_satisfaction_loss + indirect_serial_loss

# Total effects (IGUALES QUE MODEL C)
total_dys := c_dys + (a1 * b1_dys) + (a2 * b2_dys) + (a1 * d * b2_dys)
total_soc := c_soc + (a1 * b1_soc) + (a2 * b2_soc) + (a1 * d * b2_soc)
total_loss := c_loss + (a1 * b1_loss) + (a2 * b2_loss) + (a1 * d * b2_loss)
'

#===================================================================================
## Model Fitting and Comparison
#===================================================================================

# Fit Model A
fit_comprehensive_a <- sem(model_comprehensive_a, data = women_dat, 
                           missing = "fiml",
                           se = "bootstrap",
                           bootstrap = 1000,  
                           parallel = "snow",
                           ncpus = ncores)

# Fit Model B  
fit_comprehensive_b <- sem(model_comprehensive_b, data = women_dat, 
                           missing = "fiml",
                           se = "bootstrap",
                           bootstrap = 1000,  
                           parallel = "snow",
                           ncpus = ncores)

# Fit Model C
fit_comprehensive_c <- sem(model_comprehensive_c, data = women_dat, 
                           missing = "fiml",
                           se = "bootstrap",
                           bootstrap = 1000,  
                           parallel = "snow",
                           ncpus = ncores)

# Fit Model D - Unconstrained
fit_comprehensive_d <- sem(model_comprehensive_d, data = women_dat, 
                                         missing = "fiml",
                                         se = "bootstrap",
                                         bootstrap = 1000,  
                                         parallel = "snow",
                                         ncpus = ncores)


#===================================================================================
## Results and Model Comparison
#===================================================================================

# Get results for all models
print("=== MODEL A RESULTS ===")
summary(fit_comprehensive_a, standardized = TRUE, ci = TRUE)

print("=== MODEL B RESULTS ===")
summary(fit_comprehensive_b, standardized = TRUE, ci = TRUE)

print("=== MODEL C RESULTS ===")
summary(fit_comprehensive_c, standardized = TRUE, ci = TRUE)

print("=== MODEL D  RESULTS ===")
summary(fit_comprehensive_d, standardized = TRUE, ci = TRUE)


# Extract indirect effects for all models
print("=== INDIRECT EFFECTS COMPARISON ===")

# Model A
indirect_a <- parameterEstimates(fit_comprehensive_a, standardized = TRUE, ci = TRUE) %>%
  filter(op == ":=")
print("Model A Indirect Effects:")
print(indirect_a)

# Model B
indirect_b <- parameterEstimates(fit_comprehensive_b, standardized = TRUE, ci = TRUE) %>%
  filter(op == ":=")
print("Model B Indirect Effects:")
print(indirect_b)

# Model C
indirect_c <- parameterEstimates(fit_comprehensive_c, standardized = TRUE, ci = TRUE) %>%
  filter(op == ":=")
print("Model C Indirect Effects:")
print(indirect_c)

# Model D Unconstrained
indirect_d <- parameterEstimates(fit_comprehensive_d, standardized = TRUE, ci = TRUE) %>%
  filter(op == ":=")
print("Model D Indirect Effects:")
print(indirect_d)

#===================================================================================
## Fit Indices Comparison
#===================================================================================

# Extract fit indices
fit_indices <- c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "rmsea.ci.lower", 
                 "rmsea.ci.upper", "srmr", "aic", "bic")

modelA_fit_comp <- fitmeasures(fit_comprehensive_a, fit_indices)
modelB_fit_comp <- fitmeasures(fit_comprehensive_b, fit_indices)
modelC_fit_comp <- fitmeasures(fit_comprehensive_c, fit_indices)
modelD_fit_comp <- fitmeasures(fit_comprehensive_d, fit_indices)


# Create comprehensive comparison table
fit_comparison_comprehensive <- data.frame(
  Model = c("Model A", "Model B", "Model C", "Model D"),
  Chi_square = c(modelA_fit_comp["chisq"], modelB_fit_comp["chisq"], 
                 modelC_fit_comp["chisq"], modelD_fit_comp["chisq"]),
  df = c(modelA_fit_comp["df"], modelB_fit_comp["df"], 
         modelC_fit_comp["df"], modelD_fit_comp["df"]["df"]),
  p_value = c(modelA_fit_comp["pvalue"], modelB_fit_comp["pvalue"], 
              modelC_fit_comp["pvalue"], modelD_fit_comp["pvalue"]),
  CFI = c(modelA_fit_comp["cfi"], modelB_fit_comp["cfi"], 
          modelC_fit_comp["cfi"], modelD_fit_comp["cfi"]),
  TLI = c(modelA_fit_comp["tli"], modelB_fit_comp["tli"], 
          modelC_fit_comp["tli"], modelD_fit_comp["tli"]),
  RMSEA = c(modelA_fit_comp["rmsea"], modelB_fit_comp["rmsea"], 
            modelC_fit_comp["rmsea"], modelD_fit_comp["rmsea"]),
  SRMR = c(modelA_fit_comp["srmr"], modelB_fit_comp["srmr"], 
           modelC_fit_comp["srmr"], modelD_fit_comp["srmr"]),
  AIC = c(modelA_fit_comp["aic"], modelB_fit_comp["aic"], 
          modelC_fit_comp["aic"], modelD_fit_comp["aic"]),
  BIC = c(modelA_fit_comp["bic"], modelB_fit_comp["bic"], 
          modelC_fit_comp["bic"], modelD_fit_comp["bic"])
)

print("=== COMPREHENSIVE FIT COMPARISON ===")
print(fit_comparison_comprehensive)





#===================================================================================
# Create Parcel Variables in the Original Dataset
#===================================================================================

# Add parcels to the existing women_dat
women_dat <- women_dat %>%
  mutate(
    # Dysphoria parcel (4 items) - Wave 3
    dysph_parcel_W3 = (DE2_W3 + DE5_W3 + DE6_W3 + DE9_W3) / 4,
    
    # Social dysfunction parcels - Wave 3
    social_parcel1_W3 = (DE1_W3 + DE3_W3 + DE4_W3) / 3,
    social_parcel2_W3 = (DE7_W3 + DE8_W3 + DE12_W3) / 3,
    
    # Loss of confidence parcel - Wave 3
    loss_parcel_W3 = (DE10_W3 + DE11_W3) / 2,
    
    # For Model D - also create Wave 2 and Wave 1 parcels
    dysph_parcel_W2 = (DE2_W2 + DE5_W2 + DE6_W2 + DE9_W2) / 4,
    social_parcel1_W2 = (DE1_W2 + DE3_W2 + DE4_W2) / 3,
    social_parcel2_W2 = (DE7_W2 + DE8_W2 + DE12_W2) / 3,
    loss_parcel_W2 = (DE10_W2 + DE11_W2) / 2,
    
    dysph_parcel = (DE2 + DE5 + DE6 + DE9) / 4,
    social_parcel1 = (DE1 + DE3 + DE4) / 3,
    social_parcel2 = (DE7 + DE8 + DE12) / 3,
    loss_parcel = (DE10 + DE11) / 2
  )

#===================================================================================
# Parceled Models - Now Using Parcel Variables
#===================================================================================

### Model A: Single mediator (family conflicts) - PARCELED ---------------

model_parceled_a <- '
# Single mental health factor with parcels as indicators
mental_health_W3 =~ dysph_parcel_W3 + social_parcel1_W3 + social_parcel2_W3 + loss_parcel_W3

# First mediator (family conflicts)
f_conf_W2 ~ a1 * over_avv + c1 * edad + c2 * educ_group + 
            c3 * prop_women + c4 * prop_under_10 + c5 * inter + c6 * neigh
  
# Outcome - Mental Health
mental_health_W3 ~ c_mh * over_avv + b1_mh * f_conf_W2 +
                   e1_mh * edad + e2_mh * educ_group + e3_mh * prop_women + 
                   e4_mh * prop_under_10 + e5_mh * inter + e6_mh * neigh
  
# Indirect and total effects
indirect_conflicts := a1 * b1_mh
total_effect := c_mh + indirect_conflicts
prop_mediated := indirect_conflicts / total_effect
'

### Model B: Parallel mediators - PARCELED ---------------

model_parceled_b <- '
# Single mental health factor with parcels
mental_health_W3 =~ dysph_parcel_W3 + social_parcel1_W3 + social_parcel2_W3 + loss_parcel_W3

# First mediator (family conflicts)
f_conf_W2 ~ a1 * over_avv + c1 * edad + c2 * educ_group + 
            c3 * prop_women + c4 * prop_under_10 + c5 * inter + c6 * neigh
  
# Second mediator (space satisfaction)
space_W2 ~ a2 * over_avv + d1 * edad + d2 * educ_group + 
           d3 * prop_women + d4 * prop_under_10 + d5 * inter + d6 * neigh

# Covariance between mediators
f_conf_W2 ~~ space_W2
  
# Outcome - Mental Health
mental_health_W3 ~ c_mh * over_avv + b1_mh * f_conf_W2 + b2_mh * space_W2 +
                   e1_mh * edad + e2_mh * educ_group + e3_mh * prop_women + 
                   e4_mh * prop_under_10 + e5_mh * inter + e6_mh * neigh
  
# Indirect effects
indirect_conflicts := a1 * b1_mh
indirect_satisfaction := a2 * b2_mh
total_indirect := indirect_conflicts + indirect_satisfaction
  
# Total effect
total_effect := c_mh + total_indirect
'

### Model C: Sequential mediators - PARCELED ---------------

model_parceled_c <- '
# Single mental health factor with parcels
mental_health_W3 =~ dysph_parcel_W3 + social_parcel1_W3 + social_parcel2_W3 + loss_parcel_W3

# First mediator (family conflicts)
f_conf_W2 ~ a1 * over_avv + c1 * edad + c2 * educ_group + 
            c3 * prop_women + c4 * prop_under_10 + c5 * inter + c6 * neigh
  
# Second mediator (space satisfaction) predicted by first mediator
space_W2 ~ a2 * over_avv + d * f_conf_W2 +     
           d1 * edad + d2 * educ_group + d3 * prop_women + 
           d4 * prop_under_10 + d5 * inter + d6 * neigh
  
# Outcome - Mental Health
mental_health_W3 ~ c_mh * over_avv + b1_mh * f_conf_W2 + b2_mh * space_W2 +
                   e1_mh * edad + e2_mh * educ_group + e3_mh * prop_women + 
                   e4_mh * prop_under_10 + e5_mh * inter + e6_mh * neigh
  
# Indirect effects
indirect_conflicts := a1 * b1_mh                  
indirect_satisfaction := a2 * b2_mh               
indirect_serial := a1 * d * b2_mh
  
# Total effects
total_indirect := indirect_conflicts + indirect_satisfaction + indirect_serial
total_effect := c_mh + total_indirect
'

### Model D: Lagged outcome - PARCELED ---------------

model_parceled_d <- '
# Mental health factors for all waves using parcels
mental_health_W3 =~ dysph_parcel_W3 + social_parcel1_W3 + social_parcel2_W3 + loss_parcel_W3
mental_health_W2 =~ dysph_parcel_W2 + social_parcel1_W2 + social_parcel2_W2 + loss_parcel_W2
mental_health =~ dysph_parcel + social_parcel1 + social_parcel2 + loss_parcel

# Autoregressive paths
mental_health_W2 ~ ar1 * mental_health
mental_health_W3 ~ ar2 * mental_health_W2

# First mediator (family conflicts Wave 2)
f_conf_W2 ~ a1 * over_avv + mh1 * mental_health +
            c1 * edad + c2 * educ_group + 
            c3 * total_integrantes_hogar + c4 * prop_women + 
            c5 * prop_under_10 + c6 * inter + c7 * neigh
  
# Second mediator (space satisfaction Wave 2) 
space_W2 ~ a2 * over_avv + d * f_conf_W2 + mh2 * mental_health +    
           d1 * edad + d2 * educ_group + 
           d3 * total_integrantes_hogar + d4 * prop_women + 
           d5 * prop_under_10 + d6 * inter + d7 * neigh
  
# Outcome (Wave 3)
mental_health_W3 ~ c2_mh * over_avv_W2 + b1_mh * f_conf_W2 + b2_mh * space_W2 +
                   e1_mh * edad + e2_mh * educ_group + 
                   e3_mh * total_integrantes_hogar + e4_mh * prop_women + 
                   e5_mh * prop_under_10 + e6_mh * inter + e7_mh * neigh
  
# Indirect effects
indirect_conflicts := a1 * b1_mh                  
indirect_satisfaction := a2 * b2_mh               
indirect_serial := a1 * d * b2_mh
  
# Total effects
total_indirect := indirect_conflicts + indirect_satisfaction + indirect_serial
total_effect := c2_mh + total_indirect
'

#===================================================================================
## Model Fitting - Using Original women_dat with New Parcel Variables
#===================================================================================

# Set up parallel processing
ncores <- detectCores() - 1

# Fit Model A - Parceled
fit_parceled_a <- sem(model_parceled_a, 
                      data = women_dat,  # Using original data with parcels added
                      missing = "fiml",
                      se = "bootstrap",
                      bootstrap = 1000,  
                      parallel = "snow",
                      ncpus = ncores)

# Fit Model B - Parceled
fit_parceled_b <- sem(model_parceled_b, 
                      data = women_dat,  # Using original data
                      missing = "fiml",
                      se = "bootstrap",
                      bootstrap = 1000,  
                      parallel = "snow",
                      ncpus = ncores)

# Fit Model C - Parceled
fit_parceled_c <- sem(model_parceled_c, 
                      data = women_dat,  # Using original data
                      missing = "fiml",
                      se = "bootstrap",
                      bootstrap = 1000,  
                      parallel = "snow",
                      ncpus = ncores)

# Fit Model D - Parceled
fit_parceled_d <- sem(model_parceled_d, 
                      data = women_dat,  # Using original data
                      missing = "fiml",
                      se = "bootstrap",
                      bootstrap = 1000,  
                      parallel = "snow",
                      ncpus = ncores)


#===================================================================================
## Results and Model Comparison - PARCELED
#===================================================================================

# Get results for all parceled models
print("=== PARCELED MODEL A RESULTS ===")
summary(fit_parceled_a, standardized = TRUE, ci = TRUE)

print("=== PARCELED MODEL B RESULTS ===")
summary(fit_parceled_b, standardized = TRUE, ci = TRUE)

print("=== PARCELED MODEL C RESULTS ===")
summary(fit_parceled_c, standardized = TRUE, ci = TRUE)

print("=== PARCELED MODEL D RESULTS ===")
summary(fit_parceled_d, standardized = TRUE, ci = TRUE)

# Extract indirect effects
print("=== PARCELED INDIRECT EFFECTS COMPARISON ===")

# Model A
indirect_parceled_a <- parameterEstimates(fit_parceled_a, standardized = TRUE, ci = TRUE) %>%
  filter(op == ":=")
print("Parceled Model A Indirect Effects:")
print(indirect_parceled_a)

# Model B
indirect_parceled_b <- parameterEstimates(fit_parceled_b, standardized = TRUE, ci = TRUE) %>%
  filter(op == ":=")
print("Parceled Model B Indirect Effects:")
print(indirect_parceled_b)

# Model C
indirect_parceled_c <- parameterEstimates(fit_parceled_c, standardized = TRUE, ci = TRUE) %>%
  filter(op == ":=")
print("Parceled Model C Indirect Effects:")
print(indirect_parceled_c)

# Model D
indirect_parceled_d <- parameterEstimates(fit_parceled_d, standardized = TRUE, ci = TRUE) %>%
  filter(op == ":=")
print("Parceled Model D Indirect Effects:")
print(indirect_parceled_d)

#===================================================================================
## Fit Indices Comparison - PARCELED
#===================================================================================

# Extract fit indices
fit_indices <- c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "rmsea.ci.lower", 
                 "rmsea.ci.upper", "srmr", "aic", "bic")

modelA_fit_parceled <- fitmeasures(fit_parceled_a, fit_indices)
modelB_fit_parceled <- fitmeasures(fit_parceled_b, fit_indices)
modelC_fit_parceled <- fitmeasures(fit_parceled_c, fit_indices)
modelD_fit_parceled <- fitmeasures(fit_parceled_d, fit_indices)

# Create comparison table
fit_comparison_parceled <- data.frame(
  Model = c("Model A", "Model B", "Model C", "Model D"),
  Chi_square = c(modelA_fit_parceled["chisq"], modelB_fit_parceled["chisq"], 
                 modelC_fit_parceled["chisq"], modelD_fit_parceled["chisq"]),
  df = c(modelA_fit_parceled["df"], modelB_fit_parceled["df"], 
         modelC_fit_parceled["df"], modelD_fit_parceled["df"]),
  p_value = c(modelA_fit_parceled["pvalue"], modelB_fit_parceled["pvalue"], 
              modelC_fit_parceled["pvalue"], modelD_fit_parceled["pvalue"]),
  CFI = c(modelA_fit_parceled["cfi"], modelB_fit_parceled["cfi"], 
          modelC_fit_parceled["cfi"], modelD_fit_parceled["cfi"]),
  TLI = c(modelA_fit_parceled["tli"], modelB_fit_parceled["tli"], 
          modelC_fit_parceled["tli"], modelD_fit_parceled["tli"]),
  RMSEA = c(modelA_fit_parceled["rmsea"], modelB_fit_parceled["rmsea"], 
            modelC_fit_parceled["rmsea"], modelD_fit_parceled["rmsea"]),
  SRMR = c(modelA_fit_parceled["srmr"], modelB_fit_parceled["srmr"], 
           modelC_fit_parceled["srmr"], modelD_fit_parceled["srmr"]),
  AIC = c(modelA_fit_parceled["aic"], modelB_fit_parceled["aic"], 
          modelC_fit_parceled["aic"], modelD_fit_parceled["aic"]),
  BIC = c(modelA_fit_parceled["bic"], modelB_fit_parceled["bic"], 
          modelC_fit_parceled["bic"], modelD_fit_parceled["bic"])
)

print("=== PARCELED FIT COMPARISON ===")
print(fit_comparison_parceled)

# Round values for better display
fit_comparison_parceled_rounded <- fit_comparison_parceled %>%
  mutate(across(where(is.numeric), ~round(., 3)))

print("=== PARCELED FIT COMPARISON (ROUNDED) ===")
print(fit_comparison_parceled_rounded)

#===================================================================================
## Parameter Count Comparison
#===================================================================================

# Check parameter counts for each model
params_parceled_a <- lavInspect(fit_parceled_a, "npar")
params_parceled_b <- lavInspect(fit_parceled_b, "npar")
params_parceled_c <- lavInspect(fit_parceled_c, "npar")
params_parceled_d <- lavInspect(fit_parceled_d, "npar")

# If you still have the original models fitted, compare:
# params_original_a <- lavInspect(fit_comprehensive_a, "npar")
# print(paste("Original Model A parameters:", params_original_a))
# print(paste("Parceled Model A parameters:", params_parceled_a))
# print(paste("Parameter reduction:", params_original_a - params_parceled_a))

print("=== PARAMETER COUNTS FOR PARCELED MODELS ===")
print(paste("Parceled Model A parameters:", params_parceled_a))
print(paste("Parceled Model B parameters:", params_parceled_b))
print(paste("Parceled Model C parameters:", params_parceled_c))
print(paste("Parceled Model D parameters:", params_parceled_d))

# Sample size to parameter ratios
n_cases <- nrow(women_dat)
print("\n=== N:Q RATIOS FOR PARCELED MODELS ===")
print(paste("Sample size:", n_cases))
print(paste("Model A - N:q ratio:", round(n_cases/params_parceled_a, 2)))
print(paste("Model B - N:q ratio:", round(n_cases/params_parceled_b, 2)))
print(paste("Model C - N:q ratio:", round(n_cases/params_parceled_c, 2)))
print(paste("Model D - N:q ratio:", round(n_cases/params_parceled_d, 2)))

#===================================================================================
## Create Summary Table of Key Effects
#===================================================================================

# Extract key effects for comparison
extract_key_effects <- function(fit_model, model_name) {
  params <- parameterEstimates(fit_model, standardized = TRUE, ci = TRUE)
  
  # Extract specific paths
  a1_path <- params %>% filter(label == "a1") %>% pull(std.all)
  b1_path <- params %>% filter(label == "b1_mh") %>% pull(std.all)
  c_path <- params %>% filter(label == "c_mh") %>% pull(std.all)
  
  # Extract indirect effects
  indirect <- params %>% filter(label == "indirect_conflicts") %>% pull(std.all)
  indirect_ci_lower <- params %>% filter(label == "indirect_conflicts") %>% pull(ci.lower)
  indirect_ci_upper <- params %>% filter(label == "indirect_conflicts") %>% pull(ci.upper)
  indirect_p <- params %>% filter(label == "indirect_conflicts") %>% pull(pvalue)
  
  # Extract total effect
  total <- params %>% filter(label == "total_effect") %>% pull(std.all)
  
  data.frame(
    Model = model_name,
    a_path = round(a1_path, 3),
    b_path = round(b1_path, 3),
    c_prime = round(c_path, 3),
    indirect_effect = round(indirect, 3),
    indirect_CI = paste0("[", round(indirect_ci_lower, 3), ", ", round(indirect_ci_upper, 3), "]"),
    indirect_p = round(indirect_p, 3),
    total_effect = round(total, 3)
  )
}

# Create summary table
effects_summary <- rbind(
  extract_key_effects(fit_parceled_a, "Model A"),
  extract_key_effects(fit_parceled_b, "Model B"),
  extract_key_effects(fit_parceled_c, "Model C")
)

print("\n=== SUMMARY OF KEY STANDARDIZED EFFECTS ===")
print(effects_summary)

#===================================================================================
## Multi-group Analysis by Gender (Optional)
#===================================================================================

# Test if gender differences exist in the mediation process
print("\n=== MULTI-GROUP ANALYSIS BY GENDER ===")

# First check if you have a gender variable
if("gender" %in% names(women_dat)) {
  
  # Simplified model for multi-group analysis
  model_gender <- '
  # Mental health factor
  mental_health_W3 =~ dysph_parcel_W3 + social_parcel1_W3 + social_parcel2_W3 + loss_parcel_W3
  
  # Mediator
  f_conf_W2 ~ a1 * over_avv + edad + educ_group + prop_women
  
  # Outcome
  mental_health_W3 ~ c1 * over_avv + b1 * f_conf_W2 + edad + educ_group + prop_women
  
  # Effects
  indirect := a1 * b1
  total := c1 + indirect
  '
  
  # Test measurement invariance
  print("Testing measurement invariance...")
  
  fit_configural <- cfa('mental_health_W3 =~ dysph_parcel_W3 + social_parcel1_W3 + social_parcel2_W3 + loss_parcel_W3', 
                        data = women_dat, 
                        group = "gender",
                        missing = "fiml")
  
  fit_metric <- cfa('mental_health_W3 =~ dysph_parcel_W3 + social_parcel1_W3 + social_parcel2_W3 + loss_parcel_W3', 
                    data = women_dat, 
                    group = "gender",
                    group.equal = c("loadings"),
                    missing = "fiml")
  
  fit_scalar <- cfa('mental_health_W3 =~ dysph_parcel_W3 + social_parcel1_W3 + social_parcel2_W3 + loss_parcel_W3', 
                    data = women_dat, 
                    group = "gender",
                    group.equal = c("loadings", "intercepts"),
                    missing = "fiml")
  
  # Compare models
  print("Measurement invariance tests:")
  print(anova(fit_configural, fit_metric, fit_scalar))
  
  # If measurement invariance holds, test structural paths
  print("\nTesting structural path differences...")
  
  fit_paths_free <- sem(model_gender, 
                        data = women_dat, 
                        group = "gender",
                        missing = "fiml")
  
  fit_paths_constrained <- sem(model_gender, 
                               data = women_dat, 
                               group = "gender",
                               group.equal = c("regressions"),
                               missing = "fiml")
  
  print("Path invariance test:")
  print(anova(fit_paths_free, fit_paths_constrained))
  
  # Extract group-specific effects
  params_by_gender <- parameterEstimates(fit_paths_free, standardized = TRUE) %>%
    filter(op == ":=") %>%
    select(group, label, std.all, pvalue)
  
  print("\nGender-specific indirect effects:")
  print(params_by_gender)
  
} else {
  print("No gender variable found in dataset")
}

#===================================================================================
## Save Results
#===================================================================================

# Save key results to files
write.csv(fit_comparison_parceled_rounded, "parceled_model_fit_comparison.csv", row.names = FALSE)
write.csv(effects_summary, "parceled_key_effects_summary.csv", row.names = FALSE)

# Save detailed parameter estimates for best fitting model
best_model_params <- parameterEstimates(fit_parceled_c, standardized = TRUE, ci = TRUE)
write.csv(best_model_params, "best_model_parameters.csv", row.names = FALSE)

print("\n=== ANALYSIS COMPLETE ===")
print("Results saved to CSV files")

#===================================================================================
## Visualization (Optional)
#===================================================================================

# Create a plot comparing indirect effects across models
library(ggplot2)

# Extract indirect effects for plotting
plot_data <- data.frame(
  Model = c("Model A", "Model B", "Model C"),
  Indirect_Effect = c(
    parameterEstimates(fit_parceled_a) %>% filter(label == "indirect_conflicts") %>% pull(est),
    parameterEstimates(fit_parceled_b) %>% filter(label == "indirect_conflicts") %>% pull(est),
    parameterEstimates(fit_parceled_c) %>% filter(label == "indirect_conflicts") %>% pull(est)
  ),
  CI_Lower = c(
    parameterEstimates(fit_parceled_a) %>% filter(label == "indirect_conflicts") %>% pull(ci.lower),
    parameterEstimates(fit_parceled_b) %>% filter(label == "indirect_conflicts") %>% pull(ci.lower),
    parameterEstimates(fit_parceled_c) %>% filter(label == "indirect_conflicts") %>% pull(ci.lower)
  ),
  CI_Upper = c(
    parameterEstimates(fit_parceled_a) %>% filter(label == "indirect_conflicts") %>% pull(ci.upper),
    parameterEstimates(fit_parceled_b) %>% filter(label == "indirect_conflicts") %>% pull(ci.upper),
    parameterEstimates(fit_parceled_c) %>% filter(label == "indirect_conflicts") %>% pull(ci.upper)
  )
)

# Create plot
p <- ggplot(plot_data, aes(x = Model, y = Indirect_Effect)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  theme_minimal() +
  labs(title = "Indirect Effects of Overcrowding through Family Conflicts",
       y = "Indirect Effect",
       x = "Model")

print(p)
ggsave("indirect_effects_comparison.png", p, width = 8, height = 6)






# SEMPLOTS --------------











# Suplementary analysis  ----------------------------------------------------------------------


# Plot CASEN trajectories} --------------------------------------------------------------------

create_plot_casen <- function(data, variable_prefix, title) {
  # Create long format data
  dat_long <- data %>%
    filter(!is.na(overcrow_tcat)) %>%
    dplyr::select(H3, overcrow_tcat, starts_with(variable_prefix)) %>%
    melt(id.vars = c("H3", "overcrow_tcat"),
         variable.name = "Wave",
         value.name = "Value") %>% 
    mutate(H3 = factor(H3, levels = c("Women", "Men")),
           overcrow_tcat_numeric = as.numeric(overcrow_tcat))  # Create numeric version
  
  # Summarize data
  dat_summary <- dat_long %>%
    group_by(H3, overcrow_tcat, overcrow_tcat_numeric, Wave) %>%  # Group by both factor and numeric
    summarise(
      mean_value = mean(Value, na.rm = TRUE),
      se_value = sd(Value, na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    ) %>% 
    mutate(Wave = factor(Wave, 
                         levels = paste0(variable_prefix, c("", "_W2", "_W3")),
                         labels = c("Wave 1", "Wave 2", "Wave 3"))
    )
  
  # Create plot
  ggplot(dat_summary, aes(x = Wave, y = mean_value, color = overcrow_tcat_numeric, group = overcrow_tcat)) +
    geom_point(position = position_dodge(width = 0.2), size = 3) +
    geom_line(position = position_dodge(width = 0.2), size = 1.2) +
    geom_errorbar(aes(ymin = mean_value - se_value, ymax = mean_value + se_value), 
                  width = 0.1, position = position_dodge(width = 0.2)) +
    facet_wrap(~ H3, ncol = 1, scales = "free_y") +
    ylim(-1.5, 1.5) + 
    labs(title = title,
         x = "", y = "", color = "Overcrowding") +
    theme_minimal() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          axis.text.x = element_blank(),
          legend.position = "bottom",
          text = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    scale_color_distiller(palette = "RdYlGn", direction = -1,
                          labels = levels(dat_long$overcrow_tcat)) +  # Apply factor labels
    guides(color = guide_legend(override.aes = list(size = 4)))  # Adjust legend point size
}

# Use the function to create plots
p_dysphoria <- create_plot_casen(dat, "zdysphoria", "Anx/dep symp.")
p_social_dysfunction <- create_plot_casen(dat, "zsocial_dysfunction", "Social Dysfunction")
p_loss_confidence <- create_plot_casen(dat, "zloss_confidence", "Loss of Confidence")
p_fconf <- create_plot_casen(dat, "zfconf", "Family Conflicts")

# Combine the plots
combined_plot <- (p_dysphoria + p_social_dysfunction + p_loss_confidence + p_fconf) + 
  plot_layout(ncol = 4, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)



# Always vs never group -----------------------------------------------------------------------

A_vs_N_women_dat <- women_dat %>% filter(overavv_t_cat %in% c("Always", "Never"))

A_vs_N_men_dat <- men_dat %>% filter(overavv_t_cat %in% c("Always", "Never"))

set.seed(123)

# Define the covariates formula
covariates <- "edad + educ_group + inter + neigh"

run_mediation <- function(mediator_var, outcome_var, treat_var, mediator_name, dat) {
  # Define the formulas
  mediator_formula <- paste(mediator_var, "~", treat_var, "+", covariates)
  outcome_formula <- paste(outcome_var, "~", treat_var, "+", mediator_var, "+", covariates)
  
  # Print the formulas for debugging
  print(paste("Mediator formula:", mediator_formula))
  print(paste("Outcome formula:", outcome_formula))
  
  # Fit the models
  over.mediator <- eval(parse(text = paste0("lm(", mediator_formula, ", dat)")))
  overfit.dv <- eval(parse(text = paste0("lm(", outcome_formula, ", dat)")))
  
  # Perform mediation analysis
  overresults <- mediation::mediate(over.mediator, overfit.dv, treat = treat_var, mediator = mediator_name, boot = TRUE)
  
  # Return the summary
  return(summary(overresults))
}


treat_var <- 'over_avv'

#UNstandardized

#Women 
run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", A_vs_N_women_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", A_vs_N_women_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", A_vs_N_women_dat)

#Women by family conflicts

#Privacy 
run_mediation("F4_W2", "dysphoria_W3", treat_var, "F4_W2", A_vs_N_women_dat)
run_mediation("F4_W2", "social_dysfunction_W3", treat_var, "F4_W2", A_vs_N_women_dat)
run_mediation("F4_W2", "loss_confidence_W3", treat_var, "F4_W2", A_vs_N_women_dat)

#Competing  
run_mediation("F5_W2_rev", "dysphoria_W3", treat_var, "F5_W2_rev", A_vs_N_women_dat)
run_mediation("F5_W2_rev", "social_dysfunction_W3", treat_var, "F5_W2_rev", A_vs_N_women_dat)
run_mediation("F5_W2_rev", "loss_confidence_W3", treat_var, "F5_W2_rev", A_vs_N_women_dat)

#Inviting
run_mediation("F6_W2", "dysphoria_W3", treat_var, "F6_W2", A_vs_N_women_dat)
run_mediation("F6_W2", "social_dysfunction_W3", treat_var, "F6_W2", A_vs_N_women_dat)
run_mediation("F6_W2", "loss_confidence_W3", treat_var, "F6_W2", A_vs_N_women_dat)



#Men

run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", A_vs_N_men_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", A_vs_N_men_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", A_vs_N_men_dat)


#Model 2

# Define the covariates formula
covariates <- "edad + educ_group+ prop_women + prop_under_10 + inter + neigh"

set.seed(123)

run_mediation <- function(mediator_var, outcome_var, treat_var, mediator_name, dat) {
  # Define the formulas
  mediator_formula <- paste(mediator_var, "~", treat_var, "+", covariates)
  outcome_formula <- paste(outcome_var, "~", treat_var, "+", mediator_var, "+", covariates)
  
  # Print the formulas for debugging
  print(paste("Mediator formula:", mediator_formula))
  print(paste("Outcome formula:", outcome_formula))
  
  # Fit the models
  over.mediator <- eval(parse(text = paste0("lm(", mediator_formula, ", dat)")))
  overfit.dv <- eval(parse(text = paste0("lm(", outcome_formula, ", dat)")))
  
  # Perform mediation analysis
  overresults <- mediation::mediate(over.mediator, overfit.dv, treat = treat_var, mediator = mediator_name, boot = TRUE)
  
  # Return the summary
  return(summary(overresults))
}


treat_var <- 'over_avv'

#UNstandardized

#Women 
run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", A_vs_N_women_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", A_vs_N_women_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", A_vs_N_women_dat)

#Women by family conflicts

#Privacy 
run_mediation("F4_W2", "dysphoria_W3", treat_var, "F4_W2", A_vs_N_women_dat)
run_mediation("F4_W2", "social_dysfunction_W3", treat_var, "F4_W2", A_vs_N_women_dat)
run_mediation("F4_W2", "loss_confidence_W3", treat_var, "F4_W2", A_vs_N_women_dat)

#Competing  
run_mediation("F5_W2_rev", "dysphoria_W3", treat_var, "F5_W2_rev", A_vs_N_women_dat)
run_mediation("F5_W2_rev", "social_dysfunction_W3", treat_var, "F5_W2_rev", A_vs_N_women_dat)
run_mediation("F5_W2_rev", "loss_confidence_W3", treat_var, "F5_W2_rev", A_vs_N_women_dat)

#Inviting
run_mediation("F6_W2", "dysphoria_W3", treat_var, "F6_W2", A_vs_N_women_dat)
run_mediation("F6_W2", "social_dysfunction_W3", treat_var, "F6_W2", A_vs_N_women_dat)
run_mediation("F6_W2", "loss_confidence_W3", treat_var, "F6_W2", A_vs_N_women_dat)




#Men

run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", A_vs_N_men_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", A_vs_N_men_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", A_vs_N_men_dat)

#Privacy 
run_mediation("F4_W2", "dysphoria_W3", treat_var, "F4_W2", A_vs_N_men_dat)
run_mediation("F4_W2", "social_dysfunction_W3", treat_var, "F4_W2", A_vs_N_men_dat)
run_mediation("F4_W2", "loss_confidence_W3", treat_var, "F4_W2", A_vs_N_men_dat)

#Competing  
run_mediation("F5_W2_rev", "dysphoria_W3", treat_var, "F5_W2_rev", A_vs_N_men_dat)
run_mediation("F5_W2_rev", "social_dysfunction_W3", treat_var, "F5_W2_rev", A_vs_N_men_dat)
run_mediation("F5_W2_rev", "loss_confidence_W3", treat_var, "F5_W2_rev", A_vs_N_men_dat)

#Inviting
run_mediation("F6_W2", "dysphoria_W3", treat_var, "F6_W2", A_vs_N_men_dat)
run_mediation("F6_W2", "social_dysfunction_W3", treat_var, "F6_W2", A_vs_N_men_dat)
run_mediation("F6_W2", "loss_confidence_W3", treat_var, "F6_W2", A_vs_N_men_dat)




# Sensitivy analysis to mediation -------------------------------------------------------------

# Function for dysphoria
dysphoria_med <- function(data) {
  # 1. Fit models
  med.fit <- lm(f_conf_W2 ~ over_avv + edad + educ_group + 
                  prop_women + prop_under_10 + inter + neigh, 
                data = data)
  
  out.fit <- lm(dysphoria_W3 ~ over_avv + f_conf_W2 + edad + 
                  educ_group + prop_women + prop_under_10 + 
                  inter + neigh, 
                data = data)
  
  # 2. Run mediation
  med.out <- mediate(med.fit, out.fit, 
                     treat = "over_avv", 
                     mediator = "f_conf_W2",
                     sims = 1000,
                     boot = TRUE)
  
  # 3. Run sensitivity
  sens.out <- medsens(med.out, rho.by = 0.1)
  
  # 4. Print results and plot
  print("Results for Dysphoria")
  print(summary(med.out))
  print(summary(sens.out))
  plot(sens.out, main = "Sensitivity Analysis for Dysphoria")
  
  return(sens.out)
}

# Function for social dysfunction
social_med <- function(data) {
  # 1. Fit models
  med.fit <- lm(f_conf_W2 ~ over_avv + edad + educ_group + 
                  prop_women + prop_under_10 + inter + neigh, 
                data = data)
  
  out.fit <- lm(social_dysfunction_W3 ~ over_avv + f_conf_W2 + edad + 
                  educ_group + prop_women + prop_under_10 + 
                  inter + neigh, 
                data = data)
  
  # 2. Run mediation
  med.out <- mediate(med.fit, out.fit, 
                     treat = "over_avv", 
                     mediator = "f_conf_W2",
                     sims = 1000,
                     boot = TRUE)
  
  # 3. Run sensitivity
  sens.out <- medsens(med.out, rho.by = 0.1)
  
  # 4. Print results and plot
  print("Results for Social Dysfunction")
  print(summary(med.out))
  print(summary(sens.out))
  plot(sens.out, main = "Sensitivity Analysis for Social Dysfunction")
  
  return(sens.out)
}

# Function for loss of confidence
confidence_med <- function(data) {
  # 1. Fit models
  med.fit <- lm(f_conf_W2 ~ over_avv + edad + educ_group + 
                  prop_women + prop_under_10 + inter + neigh, 
                data = data)
  
  out.fit <- lm(loss_confidence_W3 ~ over_avv + f_conf_W2 + edad + 
                  educ_group + prop_women + prop_under_10 + 
                  inter + neigh, 
                data = data)
  
  # 2. Run mediation
  med.out <- mediate(med.fit, out.fit, 
                     treat = "over_avv", 
                     mediator = "f_conf_W2",
                     sims = 1000,
                     boot = TRUE)
  
  # 3. Run sensitivity
  sens.out <- medsens(med.out, rho.by = 0.1)
  
  # 4. Print results and plot
  print("Results for Loss of Confidence")
  print(summary(med.out))
  print(summary(sens.out))
  plot(sens.out, main = "Sensitivity Analysis for Loss of Confidence")
  
  return(sens.out)
}

# Run analyses
dysphoria_sens <- dysphoria_med(women_dat)
social_sens <- social_med(women_dat)
confidence_sens <- confidence_med(women_dat)


# Run analyses
dysphoria_sens <- dysphoria_med(men_dat)
social_sens <- social_med(men_dat)
confidence_sens <- confidence_med(men_dat)


# Model 5, with intevention in wave 2 ---------------------------------------------------------

model_serial3 <- '
  # First mediator (family conflicts)
  f_conf_W2 ~ a1 * over_avv + 
              dy1 * dysphoria +    # Only Wave 1 dysphoria
              c1 * edad + c2 * educ_group + 
              c3 * total_integrantes_hogar + c4 * prop_women + 
              c5 * prop_under_10 + c6 * inter + c7 * neigh
  
  # Second mediator (space satisfaction) 
  space_W2  ~ a2 * over_avv + d * f_conf_W2 +     
              dy3 * dysphoria +    # Only Wave 1 dysphoria
              d1 * edad + d2 * educ_group + 
              d3 * total_integrantes_hogar + d4 * prop_women + 
              d5 * prop_under_10 + d6 * inter + d7 * neigh
  
  # Outcome
  dysphoria_W3 ~ c * over_avv + c2 * over_avv_W2 + 
                 b1 * f_conf_W2 +    
                 b2 * space_W2 +     
                 dy5 * dysphoria + dy6 * dysphoria_W2 +  # Both prior waves of dysphoria
                 e1 * edad + e2 * educ_group + 
                 e3 * total_integrantes_hogar + e4 * prop_women + 
                 e5 * prop_under_10 + e6 * inter + e7 * inter_W2 + e8 * neigh
  
  # Indirect effects
  indirect_conflicts := a1 * b1                  
  indirect_satisfaction := a2 * b2               
  indirect_serial := a1 * d * b2                 
  
  # Total effects
  total_indirect := indirect_conflicts + indirect_satisfaction + indirect_serial
  total := c + (a1 * b1) + (a2 * b2) + (a1 * d * b2)
'

# Fit model with fewer bootstraps but parallel processing
fit_serial3 <- sem(model_serial3, data = woman_dat, 
                   missing = "fiml",
                   se = "bootstrap",
                   bootstrap = 1000,  
                   parallel = "snow",
                   ncpus = ncores)

# Get results
summary(fit_serial3, standardized = TRUE, ci = TRUE)

# Get specific indirect effects
indirect_effects <- parameterEstimates(fit_serial3, 
                                       standardized = TRUE, 
                                       ci = TRUE) %>%
  filter(op == ":=")
print(indirect_effects)




# Model 6: Multilevel structural equation model  -------------------------------------------------------------------------------------


model_msem <- '
  # Between-level (random intercepts for individuals across waves)
  
  f_conf_latent =~ 1*f_conf + 1*f_conf_W2 + 1*f_conf_W3
  dysphoria_latent =~ 1*dysphoria + 1*dysphoria_W2 + 1*dysphoria_W3
  over_avv_latent =~ 1*over_avv + 1*over_avv_W2 + 1*over_avv_W3
  
  # First mediator (family conflicts, across waves)
  
  f_conf_latent ~ a1*over_avv + a1b*over_avv_W2 + a1c*over_avv_W3 + 
                  c1*edad + c2*educ_group + 
                  c3*total_integrantes_hogar + c4*prop_women + 
                  c5*prop_under_10 + c6*inter + c7*neigh
  
  # Second mediator (space satisfaction, across waves)
  
  space_W2  ~ a2*over_avv + a2b*over_avv_W2 + a2c*over_avv_W3 + 
              d*f_conf_latent + 
              d1*edad + d2*educ_group + 
              d3*total_integrantes_hogar + d4*prop_women + 
              d5*prop_under_10 + d6*inter + d7*neigh

  # Outcome (dysphoria, across waves)
  
  dysphoria_latent ~ c*over_avv + over_avv
                     b1*f_conf_latent + b2*space_W2 +    
                     e1*edad + e2*educ_group + 
                     e3*total_integrantes_hogar + e4*prop_women + 
                     e5*prop_under_10 + e6*inter + e7*neigh

  # Indirect effects (across waves)
  
  indirect_conflicts := a1*b1                   
  indirect_satisfaction := a2*b2               
  indirect_serial := a1*d*b2                 
  
  # Total effects (across waves)
  total_indirect := indirect_conflicts + indirect_satisfaction + indirect_serial
  total := c + (a1*b1) + (a2*b2) + (a1*d*b2)
'


# Fit model with fewer bootstraps but parallel processing
fit_msem <- sem(model_msem, data = woman_dat, 
                  missing = "fiml",
                  se = "bootstrap",
                  bootstrap = 1000,  
                  parallel = "snow",
                  ncpus = ncores)

# Get results
summary(fit_msem, standardized = TRUE, ci = TRUE)

# Get specific indirect effects
indirect_effects <- parameterEstimates(fit_serial, 
                                       standardized = TRUE, 
                                       ci = TRUE) %>%
  filter(op == ":=")
print(indirect_effects)



# Model 5: Interaction -------------------------------------------------------------------------------------

covariates <- "edad + educ_group + neigh + inter + prop_women + prop_under_10"

run_mediation_interaction <- function(mediator_var, outcome_var, treat_var, mediator_name, dat) {
  mediator_formula <- paste(mediator_var, "~", treat_var, "+", covariates)
  outcome_formula <- paste(outcome_var, "~", treat_var, "*", mediator_var, "+", covariates)
  print(paste("Mediator formula:", mediator_formula))
  print(paste("Outcome formula:", outcome_formula))
  over.mediator <- eval(parse(text = paste0("lm(", mediator_formula, ", dat)")))
  overfit.dv <- eval(parse(text = paste0("lm(", outcome_formula, ", dat)")))
  overresults <- mediation::mediate(over.mediator, overfit.dv, treat = treat_var, mediator = mediator_name, boot = TRUE)
  summary(overresults)
}

treat_var <- 'hacin_dormitorioscat'

run_mediation_interaction("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", mediation_dat)
run_mediation_interaction("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", mediation_dat)
run_mediation_interaction("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", mediation_dat)

#Standardized

run_mediation_interaction("f_conf_W2", "zdysphoria_W3", treat_var, "f_conf_W2", mediation_dat)
run_mediation_interaction("f_conf_W2", "zsocial_dysfunction_W3", treat_var, "f_conf_W2", mediation_dat)
run_mediation_interaction("f_conf_W2", "zloss_confidence_W3", treat_var, "f_conf_W2", mediation_dat)

# Privacy
run_mediation_interaction("F4_W2", "zdysphoria_W3", treat_var, "F4_W2", mediation_dat)
run_mediation_interaction("F4_W2", "zsocial_dysfunction_W3", treat_var, "F4_W2", mediation_dat)
run_mediation_interaction("F4_W2", "zloss_confidence_W3", treat_var, "F4_W2", mediation_dat)

# Competing by space use
run_mediation_interaction("F5_W2_rev", "zdysphoria_W3", treat_var, "F5_W2_rev", mediation_dat)
run_mediation_interaction("F5_W2_rev", "zsocial_dysfunction_W3", treat_var, "F5_W2_rev", mediation_dat)
run_mediation_interaction("F5_W2_rev", "zloss_confidence_W3", treat_var, "F5_W2_rev", mediation_dat)

# Inviting
run_mediation_interaction("F5_W2", "zdysphoria_W3", treat_var, "F5_W2", mediation_dat)
run_mediation_interaction("F5_W2", "zsocial_dysfunction_W3", treat_var, "F5_W2", mediation_dat)
run_mediation_interaction("F5_W2", "zloss_confidence_W3", treat_var, "F5_W2", mediation_dat)


#Model second mediator

#dysphoria
over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = mediation_dat)
overfit.dv2 <- lm(dysphoria_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = mediation_dat)
overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)
summary(overresults2) 
#social dysfunction
over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = mediation_dat)
overfit.dv2 <- lm(social_dysfunction_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = mediation_dat)
overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)
summary(overresults2) 
#loss confidence
over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = mediation_dat)
overfit.dv2 <- lm(loss_confidence_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = mediation_dat)
overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)
summary(overresults2) 

#multimediation
variables_needed <- c("hacin_dormitorioscat", "f_conf_W2", "space_W2", "dysphoria_W3", 
                      "edad", "educ_group", "neigh", "inter", "prop_women", "prop_under_10")

mediation_dat_complete <- mediation_dat[complete.cases(mediation_dat[, variables_needed]), ]

# Then use mediation_dat_complete in all your models
mediator1_model <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                      + prop_women + prop_under_10, data = mediation_dat_complete)

mediator2_model <- lm(space_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                      + prop_women + prop_under_10, data = mediation_dat_complete)

outcome_model <- lm(dysphoria_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                    + neigh + inter + prop_women + prop_under_10, data = mediation_dat_complete)


multi_med_results <- mediate(mediator1_model, outcome_model, treat = 'hacin_dormitorioscat', 
                             mediator = 'f_conf_W2', sims = 1000, boot = TRUE)

multi_med_results2 <- mediate(mediator2_model, outcome_model, treat = 'hacin_dormitorioscat', 
                              mediator = 'space_W2', sims = 1000, boot = TRUE)


# Summarize results
summary(multi_med_results)
summary(multi_med_results2)

total_indirect_effect <- multi_med_results$d0 + multi_med_results2$d0

print(paste("Total Indirect Effect:", total_indirect_effect))

library(lavaan)


model <- '
  # Direct effects
  dysphoria_W3 ~ c*hacin_dormitorioscat
  
  # Mediator variables
  f_conf_W2 ~ a1*hacin_dormitorioscat
  space_W2 ~ a2*hacin_dormitorioscat
  
  # Outcome variable - note the direction
  dysphoria_W3 ~ b1*f_conf_W2
  dysphoria_W3 ~ b2*space_W2
  
  # Indirect effects
  indirect1 := a1*b1
  indirect2 := a2*b2
  total_indirect := indirect1 + indirect2
  
  # Total effect
  total := c + (a1*b1) + (a2*b2)
'

# Fit the model
fit <- sem(model, data = mediation_dat)


nodeLabels <- c("Anx/dep", "family conf", "space", "overcrow")    # Anxiety/Depression (dysphoria_W3)

# Plot the path diagram with no boxes around nodes
semPaths(fit, "std", 
         whatLabels = "std", 
         edge.color = "black", 
         layout = "circle", 
         edge.label.cex = 1.2, 
         label.cex = 1.5,            # Increase label size
         nodeLabels = nodeLabels,   # Apply custom labels
         node.width = 3,            # Increase box width (optional)
         style = "lisrel",          # Remove boxed lines around nodes
         residuals = FALSE)
# All sample ----------------------------------------------------------------------------------


#Stratify by GENDER

women_dat <- dat  %>% filter(H3 == "Woman")
men_dat <- dat%>% filter(H3 == "Man")

set.seed(123) #confidence interval are based in simulation, we need to set this to replicate results


# table  2 initial model -------------------------------------------------------------------------------------


#Family conflict as mediator

##### Anx-Dep symptoms / Dysphoria 

#women

over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter, women_dat)
overfit.dv <- lm(dysphoria_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter + alone, men_dat )
overfit.dv <- lm(dysphoria_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter + alone, men_dat )
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#####    Social dysfunction

#women 
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter, women_dat)
overfit.dv <- lm(social_dysfunction_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter, men_dat )
overfit.dv <- lm(social_dysfunction_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter, men_dat )
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 



####     Loss of confidence

#women
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter, women_dat)
overfit.dv <- lm(loss_confidence_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter, men_dat)
overfit.dv <- lm(loss_confidence_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter, men_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 


# table 3: household composition --------------------------------------------------------------


##### Anx-Dep symptoms / Dysphoria 

#women

over.mediator <- lm(f_conf_W2 ~ over_avv + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, women_dat)
overfit.dv <- lm(dysphoria_W3 ~  over_avv + f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='over_avv', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, men_dat )
overfit.dv <- lm(dysphoria_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, men_dat )
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#####    Social dysfunction

#women 
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, women_dat)
overfit.dv <- lm(social_dysfunction_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, men_dat )
overfit.dv <- lm(social_dysfunction_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, men_dat )
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 


####     Loss of confidence

#women
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, women_dat)
overfit.dv <- lm(loss_confidence_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, men_dat)
overfit.dv <- lm(loss_confidence_W3 ~  hacin_dormitorioscat + f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, men_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults)


# table 4 : interaction XM -------------------------------------------------------------------------------------


##### Anx-Dep symptoms / Dysphoria 

#women

over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, women_dat)
overfit.dv <- lm(dysphoria_W3 ~  hacin_dormitorioscat*f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, men_dat )
overfit.dv <- lm(dysphoria_W3 ~  hacin_dormitorioscat*f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, men_dat )
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#####    Social dysfunction

#women 
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, women_dat)
overfit.dv <- lm(social_dysfunction_W3 ~  hacin_dormitorioscat*f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, men_dat )
overfit.dv <- lm(social_dysfunction_W3 ~  hacin_dormitorioscat*f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, men_dat )
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 


####  Loss of confidence

#women
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, women_dat)
overfit.dv <- lm(loss_confidence_W3 ~  hacin_dormitorioscat*f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, women_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults) 

#men
over.mediator <- lm(f_conf_W2 ~ hacin_dormitorioscat + edad + educ_group + neigh + inter
                    + prop_women + prop_under_10, men_dat)
overfit.dv <- lm(loss_confidence_W3 ~  hacin_dormitorioscat*f_conf_W2 + edad + educ_group + neigh + inter
                 + prop_women + prop_under_10, men_dat)
overresults <- mediation::mediate(over.mediator, overfit.dv, treat ='hacin_dormitorioscat', 
                                  mediator ='f_conf_W2', boot = T)
summary(overresults)


# table 5 second mediator-------------------------------------------------------------------------------------

#dysphoria

#women

over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = women_dat)

overfit.dv2 <- lm(dysphoria_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = women_dat)

overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)

summary(overresults2)

#men

over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = men_dat)

overfit.dv2 <- lm(dysphoria_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = men_dat)

overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)

summary(overresults2)

#social dysfunction

#women

over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = women_dat)

overfit.dv2 <- lm(social_dysfunction_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = women_dat)

overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)

summary(overresults2)

#men

over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = men_dat)

overfit.dv2 <- lm(social_dysfunction_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = men_dat)

overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)

summary(overresults2)


#loss confidence 

#women

over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = women_dat)

overfit.dv2 <- lm(loss_confidence_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = women_dat)

overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)

summary(overresults2)

#men

over.mediator2 <- lm(space_W2 ~ hacin_dormitorioscat + f_conf_W2 + edad + educ_group 
                     + neigh + inter + prop_women + prop_under_10, data = men_dat)

overfit.dv2 <- lm(loss_confidence_W3 ~ hacin_dormitorioscat + f_conf_W2 + space_W2 + edad + educ_group 
                  + neigh + inter + prop_women + prop_under_10, data = men_dat)

overresults2 <- mediation::mediate(model.m = over.mediator2, model.y = overfit.dv2, 
                                   treat = 'hacin_dormitorioscat', mediator = 'space_W2', 
                                   boot = TRUE)

summary(overresults2)






# Exploratory plots ---------------------------------------------------------------------------


dat %>% ggplot(aes(x = H3, y = prop_women)) +
  geom_boxplot()

plot1 <- dat  %>% 
  ggplot(aes(as.factor(H3), total_likert))+
  geom_boxplot()+
  labs(x = " Sex",
       y = "GHQ-12")+
  theme_minimal()+
  theme(axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 45))+
  ylim(0,36) 


plot2 <- dat  %>% 
  ggplot(aes(as.factor(age_group), total_likert))+
  geom_boxplot()+
  labs(x = " Age groups")+
  theme_minimal()+
  theme(axis.text.y = element_blank(),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 45))+
  ylim(0,36)

plot3 <- dat  %>% 
  ggplot(aes(as.factor(educ_group), total_likert))+
  geom_boxplot()+
  labs(x = "Education")+
  theme_minimal()+
  theme(axis.text.y = element_blank(),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 45, v = 0.5))+
  ylim(0,36)


plotghq <- ggarrange(plot1, plot2, plot3,
                     ncol = 3, nrow = 1)


plot4 <- dat  %>% 
  ggplot(aes(as.factor(H3), SD3))+
  geom_boxplot()+
  labs(x = " Sex",
       y = "PHQ-2")+
  theme_minimal()+
  theme(axis.text.x = element_blank())+
  ylim(0,6) 


plot5 <- dat  %>% 
  ggplot(aes(as.factor(age_group), SD3))+
  geom_boxplot()+
  labs(x = " Age groups")+
  theme_minimal()+
  theme(axis.text.y = element_blank(),
        axis.title.y = element_blank(),
        axis.text.x = element_blank())+
  ylim(0,6)

plot6 <- dat  %>% 
  ggplot(aes(as.factor(educ_group), SD3))+
  geom_boxplot()+
  labs(x = "Education")+
  theme_minimal()+
  theme(axis.text.y = element_blank(),
        axis.title.y = element_blank(),
        axis.text.x = element_blank())+
  ylim(0,6)


plotphq <- ggarrange(plot4, plot5, plot6,
                     ncol = 3, nrow = 1)



ggarrange(plotghq, plotphq,
          ncol = 1, nrow = 2)




#Phq cut off >=3 - GHQ 12 - SR

dat  %>% 
  ggplot(aes(as.factor(H3), total_likert, fill = PHQ_cat))+
  geom_boxplot()+
  labs(x = " Sex",
       y = "GHQ-12")+
  theme_minimal()+
  theme(axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 45))+
  ylim(0,36) 


dat  %>% 
  filter(PHQ_cat != "NA") %>% 
  ggplot(aes(factor(SA1), total_likert))+
  geom_boxplot()+
  geom_jitter(aes(color= PHQ_cat))+
  labs(color = "PHQ 2 => 3",
       x = "Self-report health",
       y = "GHQ-12")+
  theme_minimal()+
  theme(axis.text.x = element_text(angle = 45))+
  scale_color_manual(values = c("gray", "black"))








# transform Long structure data -----------------------------------------------------------------------------------
long_dat <- wide_dat %>% gather(wave, dys, dysphoria_W3:dysphoria, factor_key=TRUE)

long_dat$wave <- factor(long_dat$wave, 
                        levels = c("dysphoria",  "dysphoria_W2", "dysphoria_W3"),
                        labels = c("1", "2", "3"))


long_dat %>% 
  ggplot(aes(x = wave, y = dys,  group = id_per, color = educ_group)) +
  geom_line()+ 
  stat_summary(fun = mean, na.rm = TRUE, geom = "line")+
  facet_grid(folio_villa ~ DE13)




## ALL names of this code need to be review , because variables names likely changed


dat <- dat %>% 
  mutate(wave = 1, 
         Estado_intervencion = estado_intervencion) %>% 
  select(-GHQ_dg) %>% 
  select(-GHQ_dg_cat1)

W2 <- W2 %>% 
  mutate(wave = 2) 

#select only followed cases

filter_id_per <- dat$id_per


W2 <- W2 %>% 
  filter(id_per %in% filter_id_per)



longdat <- bind_rows(dat, W2)


#Plot


longdat %>% 
  filter(folio_villa == "Bdm") %>% 
  ggplot(aes(factor(wave), total_likert,
             color = as.factor(Estado_intervencion)))+
  geom_boxplot()+
  geom_line(aes(group=id_per), alpha = 0.5)+
  labs(x = "Wave" )+
  theme_minimal()+
  theme(axis.title.y = element_blank())


longdat %>% 
  filter(folio_villa == "Bdm", 
         Estado_intervencion != 3) %>% 
  ggplot(aes(factor(wave), total_likert))+
  geom_boxplot()+
  geom_line(aes(group=id_per), alpha = 0.3)+
  labs(x = "Wave" )+
  facet_wrap(~as.factor(Estado_intervencion))+
  theme_minimal()+
  theme(axis.title.y = element_blank())






# more models-------------------------------------------------------------------------------------


# Define the modified simple model
model_modified_simple <- '
# Latent variables for mental health subdimensions (Wave 1)
Dysphoria_W1 =~ DE2 + DE5 + DE6 + DE9
Social_dysfunction_W1 =~ DE1 + DE3 + DE4 + DE7 + DE8 + DE12
Loss_of_confidence_W1 =~ DE10 + DE11

# Latent variables for mental health subdimensions (Wave 2)
Dysphoria_W2 =~ DE2_W2 + DE5_W2 + DE6_W2 + DE9_W2
Social_dysfunction_W2 =~ DE1_W2 + DE3_W2 + DE4_W2 + DE7_W2 + DE8_W2 + DE12_W2
Loss_of_confidence_W2 =~ DE10_W2 + DE11_W2

# Latent variables for mental health subdimensions (Wave 3)
Dysphoria_W3 =~ DE2_W3 + DE5_W3 + DE6_W3 + DE9_W3
Social_dysfunction_W3 =~ DE1_W3 + DE3_W3 + DE4_W3 + DE7_W3 + DE8_W3 + DE12_W3
Loss_of_confidence_W3 =~ DE10_W3 + DE11_W3

# Higher-order mental health variable
MH_1 =~ Dysphoria_W1 + Social_dysfunction_W1 + Loss_of_confidence_W1
MH_2 =~ Dysphoria_W2 + Social_dysfunction_W2 + Loss_of_confidence_W2
MH_3 =~ Dysphoria_W3 + Social_dysfunction_W3 + Loss_of_confidence_W3

# Latent variables for family conflict
FC_1 =~ F4 + F5 + F6
FC_2 =~ F4_W2 + F5_W2 + F6_W2
FC_3 =~ F4_W3 + F5_W3 + F6_W3

# Cross-lagged effects
FC_2 ~ MH_1
FC_3 ~ MH_2
MH_2 ~ FC_1
MH_3 ~ FC_2

# Autoregressive effects
MH_2 ~ MH_1
MH_3 ~ MH_2
FC_2 ~ FC_1
FC_3 ~ FC_2
'

# Fit the modified simple model
fit_modified_simple <- sem(model_modified_simple, data = dat_clpm)
summary(fit_modified_simple, standardized = TRUE)


# Load necessary libraries
library(lavaan)
library(semPlot)

# Define the simplified model with only the Dysphoria latent variable
model_dysphoria_only <- '
# Latent variables for Dysphoria (Wave 1)
Dysphoria_W1 =~ DE2 + DE5 + DE6 + DE9

# Latent variables for Dysphoria (Wave 2)
Dysphoria_W2 =~ DE2_W2 + DE5_W2 + DE6_W2 + DE9_W2

# Latent variables for Dysphoria (Wave 3)
Dysphoria_W3 =~ DE2_W3 + DE5_W3 + DE6_W3 + DE9_W3

# Latent variables for family conflict
FC_1 =~ F4 + F5 + F6
FC_2 =~ F4_W2 + F5_W2 + F6_W2
FC_3 =~ F4_W3 + F5_W3 + F6_W3

# Cross-lagged effects
FC_2 ~ Dysphoria_W1
FC_3 ~ Dysphoria_W2
Dysphoria_W2 ~ FC_1
Dysphoria_W3 ~ FC_2

# Autoregressive effects
Dysphoria_W2 ~ Dysphoria_W1
Dysphoria_W3 ~ Dysphoria_W2
FC_2 ~ FC_1
FC_3 ~ FC_2
'

# Fit the simplified model
fit_dysphoria_only <- sem(model_dysphoria_only, data = dat_clpm)
summary(fit_dysphoria_only, standardized = TRUE)

# Define the layout for visualization
layout_dysphoria_only <- matrix(c(
  -2,  1,  # Dysphoria_W1
  0,  1,  # Dysphoria_W2
  2,  1,  # Dysphoria_W3
  -2, -1,  # FC_1
  0, -1,  # FC_2
  2, -1   # FC_3
), ncol = 2, byrow = TRUE)

# Define custom labels
latentVars_dysphoria_only <- c("Dysphoria_W1", "Dysphoria_W2", "Dysphoria_W3", "FC_1", "FC_2", "FC_3")

# Get parameter estimates
param_estimates_dysphoria_only <- parameterEstimates(fit_dysphoria_only)

# Filter to get only regression paths
regression_paths_dysphoria_only <- param_estimates_dysphoria_only[param_estimates_dysphoria_only$op == "~", ]

# Define edge colors based on coefficient sign
edge_colors_dysphoria_only <- ifelse(regression_paths_dysphoria_only$std.all < 0, "red", "black")

# Generate the plot with only latent variables
semPaths(fit_dysphoria_only, what = "paths", layout = layout_dysphoria_only, edge.label.cex = 0.8, 
         sizeLat = 10, sizeMan = 5, nCharNodes = 0, intercepts = FALSE, residuals = FALSE, 
         whatLabels = "std", label.cex = 0.7, style = "ram", 
         layoutSplit = FALSE, title = FALSE, nodeLabels = latentVars_dysphoria_only, 
         groups = "latent", structural = TRUE, color = list(lat = "white", man = "white"),
         edge.label.position = 0.55, edge.color = edge_colors_dysphoria_only)





# Define the extended model with Social Dysfunction latent variable and additional parameters
model_social_dysfunction_extended <- '
# Latent variable for Social Dysfunction (Wave 1)
Social_dysfunction_W1 =~ DE1 + DE3 + DE4 + DE7 + DE8 + DE12

# Latent variable for Social Dysfunction (Wave 2)
Social_dysfunction_W2 =~ DE1_W2 + DE3_W2 + DE4_W2 + DE7_W2 + DE8_W2 + DE12_W2

# Latent variable for Social Dysfunction (Wave 3)
Social_dysfunction_W3 =~ DE1_W3 + DE3_W3 + DE4_W3 + DE7_W3 + DE8_W3 + DE12_W3

# Latent variables for other constructs (if any)
# Example: Latent variables for Family Conflict
FC_W1 =~ F4 + F5 + F6
FC_W2 =~ F4_W2 + F5_W2 + F6_W2
FC_W3 =~ F4_W3 + F5_W3 + F6_W3

# Cross-lagged effects
Social_dysfunction_W2 ~ FC_W1
Social_dysfunction_W3 ~ FC_W2
FC_W2 ~ Social_dysfunction_W1
FC_W3 ~ Social_dysfunction_W2

# Autoregressive effects
Social_dysfunction_W2 ~ Social_dysfunction_W1
Social_dysfunction_W3 ~ Social_dysfunction_W2
FC_W2 ~ FC_W1
FC_W3 ~ FC_W2
'

# Fit the extended model
fit_social_dysfunction_extended <- sem(model_social_dysfunction_extended, data = dat_clpm)
summary(fit_social_dysfunction_extended, standardized = TRUE)

# Define the layout for visualization
layout_social_dysfunction_extended <- matrix(c(
  -2,  1,  # Social_dysfunction_W1
  0,  1,   # Social_dysfunction_W2
  2,  1,   # Social_dysfunction_W3
  -2, -1,  # FC_W1
  0, -1,   # FC_W2
  2, -1    # FC_W3
), ncol = 2, byrow = TRUE)

# Define custom labels
latentVars_social_dysfunction_extended <- c("Social_dysfunction_W1", "Social_dysfunction_W2", "Social_dysfunction_W3", "FC_W1", "FC_W2", "FC_W3")

# Get parameter estimates
param_estimates_social_dysfunction_extended <- parameterEstimates(fit_social_dysfunction_extended)

# Filter to get only regression paths
regression_paths_social_dysfunction_extended <- param_estimates_social_dysfunction_extended[param_estimates_social_dysfunction_extended$op == "~", ]

# Define edge colors based on coefficient sign
edge_colors_social_dysfunction_extended <- ifelse(regression_paths_social_dysfunction_extended$std.all < 0, "red", "black")

# Generate the plot with extended model
semPaths(fit_social_dysfunction_extended, what = "paths", layout = layout_social_dysfunction_extended, edge.label.cex = 0.8, 
         sizeLat = 10, sizeMan = 5, nCharNodes = 0, intercepts = FALSE, residuals = FALSE, 
         whatLabels = "std", label.cex = 0.7, style = "ram", 
         layoutSplit = FALSE, title = FALSE, nodeLabels = latentVars_social_dysfunction_extended, 
         groups = "latent", structural = TRUE, color = list(lat = "white", man = "white"),
         edge.label.position = 0.55, edge.color = edge_colors_social_dysfunction_extended)







# Two variables M and Y -------------------------------------------------------------------------------

model_simple <- '

#mental health (Y)

# Latent variables
Y_1 =~ DE2 + DE5 + DE6 +  DE9        
Y_2 =~ DE2_W2 + DE5_W2 + DE9_W2
Y_3 =~ DE2_W3 + DE5_W3 + DE9_W3

#Family conflict (M)
 
M_1 =~ F4 + F5 + F6                 
M_2 =~ F4_W2 + F5_W2 + F6_W2
M_3 =~ F4_W3 + F5_W3 + F6_W3

# Cross-lagged effects
M_2 ~ Y_1
M_3 ~ Y_2
Y_2 ~ M_1
Y_3 ~ M_2

# Autoregressive effects
Y_2 ~ Y_1
Y_3 ~ Y_2
M_2 ~ M_1
M_3 ~ M_2
'

# Fit the model
fit_simple <- sem(model_simple, data = dat_clpm)
summary(fit_simple, standardized = TRUE)


layout_simple <- matrix(c(
  -2,  1,  # MH_1
  0,  1,  # MH_2
  2,  1,  # MH_3
  -2, -1,  # FC_W1
  0, -1,  # FC_W2
  2, -1   # FC_W3
), ncol = 2, byrow = TRUE)


# Define custom labels
latentVars_simple <- c("Y_1", "Y_2", "Y_3", "M_1", "M_2", "M_3")  # Corrected X_3 to Y_3




# #Table 2 Bivariate analysis ---------------------------------------------------------------------------------

#Dysphoria


spearman.ci(dat$dysphoria, dat$dysphoria_W2)
spearman.ci(as.numeric(dat$f_conf), dat$dysphoria_W2)
spearman.ci(dat$space, dat$dysphoria_W2)
spearman.ci(dat$noise, dat$dysphoria_W2)
spearman.ci(as.numeric(dat$V1), dat$dysphoria_W2)


spearman.ci(dat$dysphoria, dat$dysphoria_W3)
spearman.ci(as.numeric(dat$f_conf), dat$dysphoria_W3)
spearman.ci(dat$space, dat$dysphoria_W3)
spearman.ci(dat$noise, dat$dysphoria_W3)
spearman.ci(as.numeric(dat$V1), dat$dysphoria_W3)


spearman.ci(dat$dysphoria_W2, dat$dysphoria_W3)
spearman.ci(as.numeric(dat$f_conf_W2), dat$dysphoria_W3)
spearman.ci(dat$space_W2, dat$dysphoria_W3)
spearman.ci(dat$noise_W2, dat$dysphoria_W3)
spearman.ci(as.numeric(dat$V1_W2), dat$dysphoria_W3)



#Social dysfunction

spearman.ci(dat$social_dysfunction, dat$social_dysfunction_W2)
spearman.ci(as.numeric(dat$f_conf), dat$social_dysfunction_W2)
spearman.ci(dat$space, dat$social_dysfunction_W2)
spearman.ci(dat$noise, dat$social_dysfunction_W2)
spearman.ci(as.numeric(dat$V1), dat$social_dysfunction_W2)


spearman.ci(dat$social_dysfunction, dat$social_dysfunction_W3)
spearman.ci(as.numeric(dat$f_conf), dat$social_dysfunction_W3)
spearman.ci(dat$space_W2, dat$social_dysfunction_W3)
spearman.ci(dat$noise_W2, dat$social_dysfunction_W3)
spearman.ci(as.numeric(dat$V1), dat$social_dysfunction_W3)


spearman.ci(dat$social_dysfunction_W2, dat$social_dysfunction_W3)
spearman.ci(as.numeric(dat$f_conf_W2), dat$social_dysfunction_W3)
spearman.ci(dat$space_W2, dat$social_dysfunction_W3)
spearman.ci(dat$noise_W2, dat$social_dysfunction_W3)
spearman.ci(as.numeric(dat$V1_W2), dat$social_dysfunction_W3)



# Get parameter estimates
param_estimates <- parameterEstimates(fit_simple)

# Filter to get only regression paths
regression_paths <- param_estimates[param_estimates$op == "~", ]

# Initialize a color vector for edges
edge_colors <- rep("black", nrow(regression_paths))

# Assign colors: Purple for autoregressive and green for cross-lagged
for(i in 1:nrow(regression_paths)) {
  if(grepl("Y_", regression_paths$lhs[i]) && grepl("Y_", regression_paths$rhs[i])) {
    edge_colors[i] <- "purple"  # Autoregressive effect within 'Y'
  } else if(grepl("M_", regression_paths$lhs[i]) && grepl("M_", regression_paths$rhs[i])) {
    edge_colors[i] <- "purple"  # Autoregressive effect within 'M'
  } else {
    edge_colors[i] <- "green"   # Cross-lagged effects
  }
}

# Generate the plot with only latent variables, with increased edge label size
semPaths(fit_simple, what = "paths", layout = layout_simple, edge.label.cex = 1.04,  # Updated edge.label.cex to 1.04 (0.8 * 1.3)
         sizeLat = 10, sizeMan = 5, nCharNodes = 0, intercepts = FALSE, residuals = FALSE, 
         whatLabels = "std", label.cex = 0.7, style = "ram", 
         layoutSplit = FALSE, title = FALSE, nodeLabels = latentVars_simple, 
         groups = "latent", structural = TRUE, color = list(lat = "white", man = "white"),
         edge.label.position = c(0.6, 0.4, 0.6, 0.4, 0.6, 0.4, 0.6, 0.4, 0.6, 0.4, 0.6, 0.4), 
         edge.color = edge_colors)


# Change order exposure mediator --------------------------------------------------------------

# STEP 1 : Total effect 
fit.totaleffect <- lm(dysphoria_W3 ~ f_conf, dat)
summary(fit.totaleffect)

# STEP 2  Effect IV on mediator
fit.mediator <- lm(space_W2 ~ f_conf, dat)
summary(fit.mediator)

#STEP 3 Effect mediator in DV
fit.dv <- lm(dysphoria_W3 ~ space_W2 + f_conf, dat)
summary(fit.dv)

results <- mediation::mediate(fit.mediator, fit.dv, treat ='f_conf', mediator ='space_W2', boot = T)
summary(results) 



# NOISE SATISFACTION

noisefit.mediator <- lm(f_conf_W2 ~ noise, dat)
noisefit.dv <- lm(dysphoria_W3 ~  noise + f_conf_W2, dat)
noiseresults <- mediation::mediate(noisefit.mediator, noisefit.dv, treat ='noise', mediator ='f_conf_W2', boot = T)
summary(noiseresults) 


# GENERAL HOUSING SATISFACTION 

housingfit.mediator <- lm(f_conf_W2 ~ V1, dat)
housingfit.dv <- lm(dysphoria_W3 ~  V1 + f_conf_W2, dat)
housingresults <- mediation::mediate(housingfit.mediator, housingfit.dv, treat ='V1', mediator ='f_conf_W2', boot = T)
summary(housingresults) 


#strafied by gender to Social dysfunction

women_dat <- dat %>% filter(H3 == "Woman")

s.wommen_fit.mediator <- lm(f_conf_W2 ~ space, women_dat)
s.wommen_fit.dv <- lm(social_dysfunction_W3  ~ space + f_conf_W2, women_dat)
s.wommen_results <- mediation::mediate(s.wommen_fit.mediator,s.wommen_fit.dv, treat ='space', mediator ='f_conf_W2', boot = T)
summary(s.wommen_results) 


s.men_fit.mediator <- lm(f_conf_W2 ~ space, men_dat)
s.men_fit.dv <- lm(social_dysfunction_W3 ~ space + f_conf_W2, men_dat)
s.men_results <- mediation::mediate(s.men_fit.mediator, s.men_fit.dv , treat ='space', mediator ='f_conf_W2', boot = T)
summary(s.men_results) 


#strafied by gender to PHQ-2 DEPRESSIVE SYMPTOMS  

####### NOT WORKING CAUSE DO NO MATCH MODELS

women_dat <- dat %>% filter(H3 == "Woman") %>% 
  drop_na(SD3_W3)

phq.wommen_fit.mediator <- lm(f_conf_W2 ~ space, women_dat)
phq.wommen_fit.dv <- lm(SD3_W3  ~ space + f_conf_W2, women_dat)
phq.wommen_results <- mediation::mediate(phq.wommen_fit.mediator, phq.wommen_fit.dv, treat ='space', mediator ='f_conf_W2', boot = T)
summary(phq.wommen_results) 


men_dat <- dat %>% filter(H3 == "Man") %>% 
  drop_na(SD3_W3)

phq.men_fit.mediator <- lm(f_conf_W2 ~ space, men_dat)
phq.men_fit.dv <- lm(SD3_W3 ~ space + f_conf_W2, men_dat)
phq.men_results <- mediation::mediate(phq.men_fit.mediator, phq.men_fit.dv , treat ='space', mediator ='f_conf_W2', boot = T)
summary(phq.men_results) 


#income
## Total income categories. 

# Create a new variable to compare both village because they have different variables names and: 
# Caution: intervals are note equal then, compute class mark

# example for MB

(0 + 50000)/2
(51000 + 100000)/2
(100000 + 149000)/2
(151000  +  200000)/2
(201000  +  250000)/2
(251000  +  300000)/2
(301000  +  350000)/2
(351000  +  400000)/2
(401000  +  450000)/2
(451000  +  500000)/2
(501000 + 600000)/2
(601000 + 700000)/2
(701000 + 800000)/2
(801000 + 900000)/2
(901000 + 1000000)/2
(1001000 + 1250000)/2
(1250000 + 2500000)/2

##create new variable of class mark

dat_1 <- dat_1 %>% 
  mutate(total_incomemb = ifelse(O20 == 1, 25000,
                                 ifelse(O20 == 2, 75500,
                                        ifelse(O20 == 3,125500,
                                               ifelse(O20 == 4,175500,
                                                      ifelse(O20 == 5,225500,
                                                             ifelse(O20 == 6,275500,
                                                                    ifelse(O20 == 7,325500,
                                                                           ifelse(O20 == 8,375500,
                                                                                  ifelse(O20 == 9,425500,
                                                                                         ifelse(O20 == 10,475500,
                                                                                                ifelse(O20 == 11,550500,
                                                                                                       ifelse(O20 == 12,650500,
                                                                                                              ifelse(O20 == 13,750500,
                                                                                                                     ifelse(O20 == 14,850500,
                                                                                                                            ifelse(O20 == 15,950500,
                                                                                                                                   ifelse(O20 == 16,1125500,
                                                                                                                                          ifelse(O20 == 17, 1875000, 
                                                                                                                                                 "NA"))))))))))))))))))


dat_1 <- dat_1 %>% 
  mutate(total_incomebdm = ifelse(O20_w1 == 1, 25000,
                                  ifelse(O20_w1 == 2, 75500,
                                         ifelse(O20_w1 == 3,125500,
                                                ifelse(O20_w1 == 4,175500,
                                                       ifelse(O20_w1 == 5,225500,
                                                              ifelse(O20_w1 == 6,275500,
                                                                     ifelse(O20_w1 == 7,325500,
                                                                            ifelse(O20_w1 == 8,375500,
                                                                                   ifelse(O20_w1 == 9,425500,
                                                                                          ifelse(O20_w1 == 10,475500,
                                                                                                 ifelse(O20_w1 == 11,550500,
                                                                                                        ifelse(O20_w1 == 12,650500,
                                                                                                               ifelse(O20_w1 == 13,750500,
                                                                                                                      ifelse(O20_w1 == 14,850500,
                                                                                                                             ifelse(O20_w1 == 15,950500,
                                                                                                                                    ifelse(O20_w1 == 16,1125500,
                                                                                                                                           ifelse(O20_w1 == 17, 1875000,
                                                                                                                                                  "NA"))))))))))))))))))


#to numeric     

dat_1 <- dat_1 %>%
  mutate(total_incomebdm = as.numeric(dat_1$total_incomebdm),
         total_incomemb = as.numeric(dat_1$total_incomemb)) 




dat <- dat %>% 
  mutate(total_income = as.numeric(ifelse(!is.na(total_incomemb) , total_incomemb,
                                          ifelse(!is.na(total_incomebdm) , total_incomebdm,
                                                 NA))))



factor_to_numeric <- function(x) {
  case_when(
    x == "always" ~ 1,
    x == "almost always" ~ 2,
    x == "sometimes" ~ 3,
    x == "almost never" ~ 4,
    x == "never" ~ 5,
    x %in% c("NA", "NS", "NR") ~ NA_real_,
    TRUE ~ as.numeric(x)
  )
}

dat %>% 
  mutate(F4 = factor_to_numeric(as.character(F4)),
         F5 = factor_to_numeric(as.character(F5)),
         F6 = factor_to_numeric(as.character(F6)))









# Prepare the data
women_dat_long <- women_dat_long %>%
  mutate(
    id_per = as.factor(id_per),
    season = as.factor(season)
  )

# Create dummy variables for educ_group
# Assuming educ_group has levels. Adjust if necessary.
women_dat_long <- women_dat_long %>%
  mutate(
    educ_group_factor = as.factor(educ_group),
    educ_group_2 = as.numeric(educ_group_factor == levels(educ_group_factor)[2]),
    educ_group_3 = as.numeric(educ_group_factor == levels(educ_group_factor)[3])
  )

# Specify the model
model <- '
  level: 1
    f_conf ~ a*hacin_dormitorioscat + edad + educ_group_2 + educ_group_3 + season
    dysphoria ~ b*f_conf + c*hacin_dormitorioscat + edad + educ_group_2 + educ_group_3 + season

  level: 2
    f_conf ~ hacin_dormitorioscat + edad + educ_group_2 + educ_group_3
    dysphoria ~ f_conf + hacin_dormitorioscat + edad + educ_group_2 + educ_group_3

  # Indirect effect (a*b)
  ab := a*b
'

# Fit the model
fit <- sem(model, data = women_dat_long, cluster = "id_per")

# Summarize the results
summary(fit, standardized = TRUE, ci = TRUE)

# Calculate the indirect effect
parameterEstimates(fit, boot.ci.type = "bca.simple", level = 0.95, ci = TRUE)


# Load necessary libraries
library(semPlot)
library(lavaan)

# Assuming 'fit' is your fitted lavaan model from the previous step

# Create the plot
semPaths(fit, 
         what = "std", # Plot standardized coefficients
         edge.label.cex = 0.8, # Adjust text size for edge labels
         sizeMan = 10, # Adjust size of manifest variable nodes
         edge.width = 0.5, # Adjust width of edges
         layout = "tree", # Use a tree layout
         intercepts = FALSE, # Don't show intercepts
         residuals = FALSE, # Don't show residuals
         thresholds = FALSE, # Don't show thresholds
         edge.color = "black", # Set edge color
         borders = FALSE) # Remove borders around nodes



#mediation with CASEN cut-off

treat_var <- 'hacin_dormitorioscat'

run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", woman_dat)

#STANDARIZED OUTCOMES

run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", woman_dat)


# Conflict by space mediators -----------------------------------------------------------------


#UN standarized 
run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", woman_dat)

#STANDARIZED OUTCOMES

run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", woman_dat)


treat_var <- 'hacin_dormitorioscat'

# Testing one model using the function
run_mediation("F4_W2", "zdysphoria_W3", treat_var, "F4_W2", woman_dat)
run_mediation("F4_W2", "zsocial_dysfunction_W3", treat_var, "F4_W2", woman_dat)
run_mediation("F4_W2", "zloss_confidence_W3", treat_var, "F4_W2", woman_dat)

# Competing by space use
run_mediation("F5_W2_rev", "zdysphoria_W3", treat_var, "F5_W2_rev", woman_dat)
run_mediation("F5_W2_rev", "zsocial_dysfunction_W3", treat_var, "F5_W2_rev", woman_dat)
run_mediation("F5_W2_rev", "zloss_confidence_W3", treat_var, "F5_W2_rev", woman_dat)

# Celeb Inviting
run_mediation("F6_W2", "zdysphoria_W3", treat_var, "F6_W2", woman_dat)
run_mediation("F6_W2", "zsocial_dysfunction_W3", treat_var, "F6_W2", woman_dat)
run_mediation("F6_W2", "zloss_confidence_W3", treat_var, "F6_W2", woman_dat)




# Plot with not alone people only women scale corrected ---------------------------------------


mediation_dat <- mediation_dat %>%              #scale but standardized only by women data
  mutate(zdysphoria = scale(dysphoria),
         zdysphoria_W2 = scale(dysphoria_W2),
         zdysphoria_W3 = scale(dysphoria_W3),
         zsocial_dysfunction = scale(social_dysfunction),
         zsocial_dysfunction_W2 = scale(social_dysfunction_W2),
         zsocial_dysfunction_W3 = scale(social_dysfunction_W3),
         zloss_confidence = scale(loss_confidence),
         zloss_confidence_W2 = scale(loss_confidence_W2),
         zloss_confidence_W3 = scale(loss_confidence_W3))

#compare z score
dat %>% filter(H3 == "Woman",
               alone == 0) %>%
  dplyr::select(zdysphoria, zdysphoria_W2, zdysphoria_W3,
                zsocial_dysfunction, zsocial_dysfunction_W2, zsocial_dysfunction_W3,
                zloss_confidence, zloss_confidence_W2, zloss_confidence_W3) %>% 
  psych::describe() 

mediation_dat %>%
  dplyr::select(zdysphoria, zdysphoria_W2, zdysphoria_W3,
                zsocial_dysfunction, zsocial_dysfunction_W2, zsocial_dysfunction_W3,
                zloss_confidence, zloss_confidence_W2, zloss_confidence_W3) %>% 
  psych::describe() 


create_plot <- function(data, variable_prefix, title) {
  # Create long format data
  dat_long <- data %>%
    filter(!is.na(overcrow_tcat)) %>%
    dplyr::select(overcrow_tcat, starts_with(variable_prefix)) %>%
    melt(id.vars = c("overcrow_tcat"),
         variable.name = "Wave",
         value.name = "Value")
  
  # Summarize data
  dat_summary <- dat_long %>%
    group_by(overcrow_tcat, Wave) %>%
    summarise(
      mean_value = mean(Value, na.rm = TRUE),
      se_value = sd(Value, na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    ) %>% 
    mutate(
      overcrow_tcat = factor(overcrow_tcat, 
                             levels = c("0", "1", "2", "3"),
                             labels = c("Never", "Decreasing", "Increasing", "Always")),
      Wave = factor(Wave, 
                    levels = c(variable_prefix, paste0(variable_prefix, "_W2"), paste0(variable_prefix, "_W3")),
                    labels = c("Wave 1", "Wave 2", "Wave 3"))
    )
  
  # Create plot
  ggplot(dat_summary, aes(x = Wave, y = mean_value, color = overcrow_tcat, group = overcrow_tcat)) +
    geom_point(position = position_dodge(width = 0.2), size = 3) +
    geom_line(position = position_dodge(width = 0.2), size = 1.2) +
    geom_errorbar(aes(ymin = mean_value - se_value, ymax = mean_value + se_value), 
                  width = 0.1, position = position_dodge(width = 0.2)) +
    ylim(-1.5, 1.5) + 
    labs(title = title,
         x = "", y = "", color = "Overcrowding") +
    theme_minimal() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          legend.position = "bottom",
          text = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    labs(x = NULL, y = NULL) +
    theme(axis.text.x = element_blank())
}

# Use the function to create plots
p_dysphoria <- create_plot(mediation_dat, "zdysphoria", "Anx/dep symp.")
p_social_dysfunction <- create_plot(mediation_dat, "zsocial_dysfunction", "Social Dysfunction")
p_loss_confidence <- create_plot(mediation_dat, "zloss_confidence", "Loss of Confidence")
p_fconf <- create_plot(mediation_dat, "zfconf", "Family Conflicts")

# Combine the plots
combined_plot <- (p_dysphoria + p_social_dysfunction + p_loss_confidence + p_fconf) + 
  plot_layout(ncol = 4, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)



# separate by neighborhoods

create_plot <- function(data, variable_prefix, title) {
  # Create long format data
  dat_long <- data %>%
    filter(!is.na(overcrow_tcat)) %>%
    dplyr::select(folio_villa, overcrow_tcat, starts_with(variable_prefix)) %>%
    melt(id.vars = c("folio_villa", "overcrow_tcat"),
         variable.name = "Wave",
         value.name = "Value")
  
  # Summarize data
  dat_summary <- dat_long %>%
    group_by(folio_villa, overcrow_tcat, Wave) %>%
    summarise(
      mean_value = mean(Value, na.rm = TRUE),
      se_value = sd(Value, na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    ) %>% 
    mutate(
      overcrow_tcat = factor(overcrow_tcat, 
                             levels = c("0", "1", "2", "3"),
                             labels = c("Never", "Decreasing", "Increasing", "Always")),
      Wave = factor(Wave, 
                    levels = paste0(variable_prefix, c("", "_W2", "_W3")),
                    labels = c("Wave 1", "Wave 2", "Wave 3"))
    )
  
  # Create plot
  ggplot(dat_summary, aes(x = Wave, y = mean_value, color = overcrow_tcat, group = overcrow_tcat)) +
    geom_point(position = position_dodge(width = 0.2), size = 3) +
    geom_line(position = position_dodge(width = 0.2), size = 1.2) +
    geom_errorbar(aes(ymin = mean_value - se_value, ymax = mean_value + se_value), 
                  width = 0.1, position = position_dodge(width = 0.2)) +
    facet_wrap(~ folio_villa, ncol = 1, scales = "free_y") +
    ylim(-1.5, 1.5) + 
    labs(title = title,
         x = "", y = "", color = "Overcrowding") +
    theme_minimal() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          legend.position = "bottom",
          text = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    labs(x = NULL, y = NULL) +
    theme(axis.text.x = element_blank())
}

# Use the function to create plots
p_dysphoria <- create_plot(mediation_dat, "zdysphoria", "Anx/dep symp.")
p_social_dysfunction <- create_plot(mediation_dat, "zsocial_dysfunction", "Social Dysfunction")
p_loss_confidence <- create_plot(mediation_dat, "zloss_confidence", "Loss of Confidence")
p_fconf <- create_plot(mediation_dat, "zfconf", "Family Conflicts")

# Combine the plots
combined_plot <- (p_dysphoria + p_social_dysfunction + p_loss_confidence + p_fconf) + 
  plot_layout(ncol = 4, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)



#plot avv by neighborhoods

create_plot_AVV <- function(data, variable_prefix, title) {
  # Create long format data
  dat_long <- data %>%
    filter(!is.na(overavv_t_cat)) %>%
    dplyr::select(folio_villa, overavv_t_cat, starts_with(variable_prefix)) %>%
    melt(id.vars = c("folio_villa", "overavv_t_cat"),
         variable.name = "Wave",
         value.name = "Value")
  
  # Summarize data
  dat_summary <- dat_long %>%
    group_by(folio_villa, overavv_t_cat, Wave) %>%
    summarise(
      mean_value = mean(Value, na.rm = TRUE),
      se_value = sd(Value, na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    ) %>% 
    mutate(
      overavv_t_cat = factor(overavv_t_cat, 
                             levels = c("0", "1", "2", "3"),
                             labels = c("Never", "Decreasing", "Increasing", "Always")),
      Wave = factor(Wave, 
                    levels = paste0(variable_prefix, c("", "_W2", "_W3")),
                    labels = c("Wave 1", "Wave 2", "Wave 3"))
    )
  
  # Create plot
  ggplot(dat_summary, aes(x = Wave, y = mean_value, color = overavv_t_cat, group = overavv_t_cat)) +
    geom_point(position = position_dodge(width = 0.2), size = 3) +
    geom_line(position = position_dodge(width = 0.2), size = 1.2) +
    geom_errorbar(aes(ymin = mean_value - se_value, ymax = mean_value + se_value), 
                  width = 0.1, position = position_dodge(width = 0.2)) +
    facet_wrap(~ folio_villa, ncol = 1, scales = "free_y") +
    ylim(-1.5, 1.5) + 
    labs(title = title,
         x = "", y = "", color = "Overcrowding") +
    theme_minimal() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          legend.position = "bottom",
          text = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    labs(x = NULL, y = NULL) +
    theme(axis.text.x = element_blank())
}

# Use the function to create plots
p_dysphoria <- create_plot(mediation_dat, "zdysphoria", "Anx/dep symp.")
p_social_dysfunction <- create_plot(mediation_dat, "zsocial_dysfunction", "Social Dysfunction")
p_loss_confidence <- create_plot(mediation_dat, "zloss_confidence", "Loss of Confidence")
p_fconf <- create_plot(mediation_dat, "zfconf", "Family Conflicts")

# Combine the plots
combined_plot <- (p_dysphoria + p_social_dysfunction + p_loss_confidence + p_fconf) + 
  plot_layout(ncol = 4, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)



# Use the function to create plots
p_dysphoria <- create_plot_AVV(dat, "zdysphoria", "Anx/dep symp.")
p_social_dysfunction <- create_plot_AVV(dat, "zsocial_dysfunction", "Social Dysfunction")
p_loss_confidence <- create_plot_AVV(dat, "zloss_confidence", "Loss of Confidence")
p_fconf <- create_plot_AVV(dat, "zfconf", "Family Conflicts")

# Combine the plots
combined_plot <- (p_dysphoria + p_social_dysfunction + p_loss_confidence + p_fconf) + 
  plot_layout(ncol = 4, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)

#women by neighborhood

dat_notalone_woman <- dat %>% filter(alone == 0,
                                     H3 == "Woman") #select  not alone people 

create_plot_AVV_neigh <- function(data, variable_prefix, title) {
  # Create long format data
  dat_long <- data %>%
    filter(!is.na(overavv_t_cat)) %>%
    dplyr::select(folio_villa, overavv_t_cat, starts_with(variable_prefix)) %>%
    melt(id.vars = c("folio_villa", "overavv_t_cat"),
         variable.name = "Wave",
         value.name = "Value")
  
  # Summarize data
  dat_summary <- dat_long %>%
    group_by(folio_villa, overavv_t_cat, Wave) %>%
    summarise(
      mean_value = mean(Value, na.rm = TRUE),
      se_value = sd(Value, na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    ) %>% 
    mutate(
      overavv_t_cat = factor(overavv_t_cat, 
                             levels = c("0", "1", "2", "3", "4","5"),
                             labels = c("Never", "Decreasing", "Temp.inc.", "Temp.dec", "Increasing", "Always")),
      Wave = factor(Wave, 
                    levels = paste0(variable_prefix, c("", "_W2", "_W3")),
                    labels = c("Wave 1", "Wave 2", "Wave 3"))
    )
  
  # Create plot
  ggplot(dat_summary, aes(x = Wave, y = mean_value, color = overavv_t_cat, group = overavv_t_cat)) +
    geom_point(position = position_dodge(width = 0.2), size = 3) +
    geom_line(position = position_dodge(width = 0.2), size = 1.2) +
    geom_errorbar(aes(ymin = mean_value - se_value, ymax = mean_value + se_value), 
                  width = 0.1, position = position_dodge(width = 0.2)) +
    facet_wrap(~ folio_villa, ncol = 1, scales = "free_y") +
    ylim(-1.5, 1.5) + 
    labs(title = title,
         x = "", y = "", color = "Overcrowding") +
    theme_minimal() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          legend.position = "bottom",
          text = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    labs(x = NULL, y = NULL) +
    theme(axis.text.x = element_blank())
}

# Use the function to create plots
p_dysphoria <- create_plot_AVV_neigh(dat_notalone_woman , "zdysphoria", "Anx/dep symp.")
p_social_dysfunction <- create_plot_AVV_neigh(dat_notalone_woman , "zsocial_dysfunction", "Social Dysfunction")
p_loss_confidence <- create_plot_AVV_neigh(dat_notalone_woman , "zloss_confidence", "Loss of Confidence")
p_fconf <- create_plot_AVV_neigh(dat_notalone_woman , "zfconf", "Family Conflicts")

# Combine the plots
combined_plot <- (p_dysphoria + p_social_dysfunction + p_loss_confidence + p_fconf) + 
  plot_layout(ncol = 4, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)





#casen criteria

create_plot <- function(data, variable_prefix, title) {
  # Create long format data
  dat_long <- data %>%
    filter(!is.na(overcrow_tcat)) %>%
    dplyr::select(H3, overcrow_tcat, starts_with(variable_prefix)) %>%
    melt(id.vars = c("H3", "overcrow_tcat"),
         variable.name = "Wave",
         value.name = "Value") %>% 
    mutate(H3 = factor(H3, levels = c("Woman", "Man")))
  
  # Summarize data
  dat_summary <- dat_long %>%
    group_by(H3, overcrow_tcat, Wave) %>%
    summarise(
      mean_value = mean(Value, na.rm = TRUE),
      se_value = sd(Value, na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    ) %>% 
    mutate(Wave = factor(Wave, 
                    levels = paste0(variable_prefix, c("", "_W2", "_W3")),
                    labels = c("Wave 1", "Wave 2", "Wave 3"))
    )
  
  # Create plot
  ggplot(dat_summary, aes(x = Wave, y = mean_value, color = overcrow_tcat, group = overcrow_tcat)) +
    geom_point(position = position_dodge(width = 0.2), size = 3) +
    geom_line(position = position_dodge(width = 0.2), size = 1.2) +
    geom_errorbar(aes(ymin = mean_value - se_value, ymax = mean_value + se_value), 
                  width = 0.1, position = position_dodge(width = 0.2)) +
    facet_wrap(~ H3, ncol = 1, scales = "free_y") +
    ylim(-1.5, 1.5) + 
    labs(title = title,
         x = "", y = "", color = "Overcrowding") +
    theme_minimal() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          legend.position = "bottom",
          text = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    labs(x = NULL, y = NULL) +
    theme(axis.text.x = element_blank())
}

# Use the function to create plots
p_dysphoria <- create_plot(dat, "zdysphoria", "Anx/dep symp.")
p_social_dysfunction <- create_plot(dat, "zsocial_dysfunction", "Social Dysfunction")
p_loss_confidence <- create_plot(dat, "zloss_confidence", "Loss of Confidence")
p_fconf <- create_plot(dat, "zfconf", "Family Conflicts")

# Combine the plots
combined_plot <- (p_dysphoria + p_social_dysfunction + p_loss_confidence + p_fconf) + 
  plot_layout(ncol = 4, guides = "collect") & 
  theme(legend.position = "right")

# Print the combined plot
print(combined_plot)



# Define the covariates formula
covariates <- "edad + educ_group + neigh + inter + total_integrantes_hogar"

# Refactored function to run mediation analysis
run_mediation <- function(mediator_var, outcome_var, treat_var, mediator_name, dat) {
  # Create mediator model formula
  mediator_formula <- paste(mediator_var, "~", treat_var, "+", covariates)
  
  # Create outcome model formula
  outcome_formula <- paste(outcome_var, "~", treat_var, "+", mediator_var, "+", covariates)
  
  # Fit models using eval and parse to ensure correct formula parsing
  over.mediator <- eval(parse(text = paste0("lm(", mediator_formula, ", dat)")))
  overfit.dv <- eval(parse(text = paste0("lm(", outcome_formula, ", dat)")))
  
  # Run mediation analysis
  overresults <- mediation::mediate(over.mediator, overfit.dv, treat = treat_var, mediator = mediator_name, boot = TRUE)
  
  # Print summary
  summary(overresults)
}

treat_var <- 'hacin_dormitorioscat'

#UN standarized 
run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", woman_dat)

#STANDARIZED OUTCOMES

run_mediation("f_conf_W2", "dysphoria_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "social_dysfunction_W3", treat_var, "f_conf_W2", woman_dat)
run_mediation("f_conf_W2", "loss_confidence_W3", treat_var, "f_conf_W2", woman_dat)

