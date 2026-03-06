vict <- read.csv("/Users/icd/Desktop/UMN/Research/Projects/FYPR/data/final_all.csv")

library(tidyverse)
library(lubridate)
library(polycor)
library(psych)
library(GPArotation)
library(ggplot2)
library(reshape2)
library(bsrc)
library(gtsummary)
library(tableone)
library(writexl)
library(compareGroups)


####get outcome measures#####
delinq <- read.csv("/Users/icd/Desktop/UMN/Research/Projects/FYPR/abcd-data-release-5.1/substudies/social-development/sd_y_rd.csv")
peer <- read.csv("/Users/icd/Desktop/UMN/Research/Projects/FYPR/abcd-data-release-5.1/substudies/social-development/sd_y_pb.csv")
temperament <- read.csv("/Users/icd/Desktop/UMN/Research/Projects/FYPR/abcd-data-release-5.1/substudies/social-development/sd_y_pd.csv")
ders <- read.csv("/Users/icd/Desktop/UMN/Research/Projects/FYPR/abcd-data-release-5.1/substudies/social-development/sd_y_ders.csv")

peer <-peer %>% filter(eventname=="sd_wave1_arm_3")
peer <- peer %>% select(-eventname)
column_names <- paste0("socialdev_crd_", sprintf("%02d", 1:48))

delinq <- delinq %>% select(src_subject_id, eventname, one_of(column_names)) %>% filter(eventname=="sd_wave1_arm_3")
delinq[delinq==99]<-NA
delinq[delinq==98]<-NA
delinq[delinq==999]<-NA
vict_delinq <- delinq %>% left_join(peer, by="src_subject_id")
temperament <- temperament[, 1:122]
temperament <- temperament %>% filter(eventname=="sd_wave1_arm_3")

temperament<-temperament %>% mutate(
  socialdev_cpd_035r=4-socialdev_cpd_035, socialdev_cpd_049r=4-socialdev_cpd_049, socialdev_cpd_023r=4-socialdev_cpd_023)
temperament <- temperament %>% mutate(ypi_discharm = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("006", "033", "014", "038", "027"))]))==0, 
                                               rowSums(temperament[paste0("socialdev_cpd_", c("006", "033", "014", "038", "027"))]),NA),
                   ypi_grandiosity = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("010","037","041", "019","030"))]))==0, 
                                       rowSums(temperament[paste0("socialdev_cpd_", c("010","037","041", "019","030"))]),NA),
                   ypi_lying = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("043","024","050","047","007"))]))==0, 
                                             rowSums(temperament[paste0("socialdev_cpd_", c("043","024","050","047","007"))]),NA),
                   ypi_manipulation = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("015", "031","011","046","020"))]))==0, 
                                           rowSums(temperament[paste0("socialdev_cpd_", c("015", "031","011","046","020"))]),NA),
                   ypi_remorse = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("044","008","028","048","021"))]))==0, 
                                            rowSums(temperament[paste0("socialdev_cpd_", c("044","008","028","048","021"))]),NA),
                   ypi_unemo = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("002","036","025","045","039"))]))==0, 
                                         rowSums(temperament[paste0("socialdev_cpd_", c("002","036","025","045","039"))]),NA),
                   ypi_callous = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("012", "017", "035r", "049r", "023r"))]))==0, 
                                            rowSums(temperament[paste0("socialdev_cpd_", c("012", "017", "035r", "049r", "023r"))]),NA),
                   ypi_thrill = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("001","022","042","029","004"))]))==0, 
                                      rowSums(temperament[paste0("socialdev_cpd_", c("001","022","042","029","004"))]),NA),
                   ypi_impulse = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("003","026","032","018","009"))]))==0, 
                                             rowSums(temperament[paste0("socialdev_cpd_", c("003","026","032","018","009"))]),NA),
                   ypi_irrespon = ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("005","040","013","016","034"))]))==0, 
                                        rowSums(temperament[paste0("socialdev_cpd_", c("005","040","013","016","034"))]),NA))

temperament <- temperament %>% 
  dplyr::mutate(
    cadsl = ifelse(
      rowSums(is.na(temperament[paste0("socialdev_cpd_", c("051_cads", "052_cads", "053_cads", "054_cads", "059_cads", 
                                                           "060_cads", "061_cads", "063_cads", "069_cads", "071_cads", 
                                                           "072_cads"))])) == 0,
      rowSums(temperament[paste0("socialdev_cpd_", c("051_cads", "052_cads", "053_cads", "054_cads", "059_cads", 
                                                     "060_cads", "061_cads", "063_cads", "069_cads", "071_cads", 
                                                     "072_cads"))]),
      ifelse(
        rowSums(is.na(temperament[paste0("socialdev_cpd_", c("051_cads", "052_cads", "053_cads", "054_cads", "059_cads", 
                                                             "060_cads", "061_cads", "063_cads", "069_cads", "071_cads", 
                                                             "072_cads"))])) == 1,
        round(rowSums(temperament[paste0("socialdev_cpd_", c("051_cads", "052_cads", "053_cads", "054_cads", "059_cads", 
                                                             "060_cads", "061_cads", "063_cads", "069_cads", "071_cads", 
                                                             "072_cads"))], na.rm = TRUE) * 11 / 10), 
        NA
      )
    )
  )


temperament<-temperament %>% mutate(
  socialdev_cpd_062_icur=4-socialdev_cpd_062_icu, socialdev_cpd_064_icur=4-socialdev_cpd_064_icu, socialdev_cpd_065_icur=4-socialdev_cpd_065_icu,
  socialdev_cpd_066_icur=4-socialdev_cpd_066_icu, socialdev_cpd_073_icur=4-socialdev_cpd_073_icu, socialdev_cpd_074_icur=4-socialdev_cpd_074_icu,
  socialdev_cpd_075_icur=4-socialdev_cpd_075_icu)

temperament<-temperament %>% mutate(
  icu=ifelse(rowSums(is.na(temperament[paste0("socialdev_cpd_", c("055_icu", "056_icu", "057_icu", "058_icu", "062_icur",
                                                                    "064_icur", "065_icur", "066_icur", "067_icu", "070_icu",
                                                                    "073_icur", "074_icur", "075_icur", "076_icu" ,"077_icu"))]))==0,
               rowSums(temperament[paste0("socialdev_cpd_", c("055_icu", "056_icu", "057_icu", "058_icu", "062_icur",
                                                              "064_icur", "065_icur", "066_icur", "067_icu", "070_icu",
                                                              "073_icur", "074_icur", "075_icur", "076_icu","077_icu"))]),ifelse(
                                                                rowSums(is.na(temperament[paste0("socialdev_cpd_", c("055_icu", "056_icu", "057_icu", "058_icu", "062_icur",
                                                                                                                     "064_icur", "065_icur", "066_icur", "067_icu", "070_icu",
                                                                                                                     "073_icur", "074_icur", "075_icur", "076_icu","077_icu"))]))==1,
                                                                round(rowSums(temperament[paste0("socialdev_cpd_", c("055_icu", "056_icu", "057_icu", "058_icu", "062_icur",
                                                                                                                     "064_icur", "065_icur", "066_icur", "067_icu", "070_icu",
                                                                                                                     "073_icur", "074_icur", "075_icur", "076_icu","077_icu"))],na.rm=T)*14/13), NA))
)

temperament <- temperament %>% select(src_subject_id, ypi_discharm, ypi_grandiosity, ypi_lying, ypi_manipulation,
                                      ypi_remorse, ypi_unemo, ypi_callous, ypi_thrill, ypi_impulse, ypi_irrespon, cadsl, icu)

vict_temperament <- vict_delinq %>% left_join(temperament, by="src_subject_id")

vict_temperament <- vict_temperament %>%
  rowwise() %>%
  mutate(pb_pro = ifelse(all(!is.na(c_across(paste0("socialdev_cpb_", c("01","03","05","07","09","12","14","16"))))),
                         sum(c_across(paste0("socialdev_cpb_", c("01","03","05","07","09","12","14","16")))), 
                         NA_real_)) %>%
  ungroup()

vict_temperament <- vict_temperament %>%
  rowwise() %>%
  mutate(pb_anti = ifelse(all(!is.na(c_across(paste0("socialdev_cpb_", c("02","06","10", "13","17"))))),
                         sum(c_across(paste0("socialdev_cpb_", c("02","06","10", "13","17")))), 
                         NA_real_)) %>%
  ungroup()

vict_temperament <- vict_temperament %>%
  rowwise() %>%
  mutate(pb_sub = ifelse(all(!is.na(c_across(paste0("socialdev_cpb_", c("04","08","11","15"))))),
                          sum(c_across(paste0("socialdev_cpb_", c("04","08","11","15")))), 
                          NA_real_)) %>%
  ungroup()

vict_temperament <- vict_temperament %>%
  select(-c(53:86))

#1 in school detention #2 suspension #3 expelled #7sent home for bad behavior
#27(fightsibling) #34(stopped by police) #35 (arrested) #38 (being loud)
delinq_vars<-paste0("socialdev_crd_",c("04","05","06","08","09",
                                      10:26,28:33, 36,37, 39:48))

vict_temperament<-vict_temperament %>% mutate(
  delinq=ifelse(rowSums(is.na(vict_temperament[delinq_vars]))==0, rowSums(vict_temperament[delinq_vars]),ifelse(
    rowSums(is.na(vict_temperament))==1, round(rowSums(vict_temperament[delinq_vars],na.rm=T)*48/47),ifelse(
      rowSums(is.na(vict_temperament))==2,round(rowSums(vict_temperament[delinq_vars],na.rm=T)*48/46),ifelse(
        rowSums(is.na(vict_temperament))==3,round(rowSums(vict_temperament[delinq_vars],na.rm=T)*48/45),ifelse(
          rowSums(is.na(vict_temperament))==4,round(rowSums(vict_temperament[delinq_vars],na.rm=T)*48/44), ifelse(
            rowSums(is.na(vict_temperament))==5,round(rowSums(vict_temperament[delinq_vars],na.rm=T)*48/43),NA))))))
)

vict_temperament <- vict_temperament %>% select(1,53:66)
ders <- ders %>% filter(eventname=="sd_wave1_arm_3")
ders <- ders %>%
  mutate(socialdev_cders_20R=6-socialdev_cders_20,
         socialdev_cders_24R=6-socialdev_cders_24,
         socialdev_cders_2R=6-socialdev_cders_02,
         socialdev_cders_6R=6-socialdev_cders_06,
         socialdev_cders_8R=6-socialdev_cders_08,
         socialdev_cders_10R=6-socialdev_cders_10,
         socialdev_cders_17R=6-socialdev_cders_17,
         socialdev_cders_34R=6-socialdev_cders_34,
         socialdev_cders_22R=6-socialdev_cders_22,
         socialdev_cders_1R=6-socialdev_cders_01,
         socialdev_cders_7R=6-socialdev_cders_07)

ders <- ders %>%mutate(ders_nonacceptance = ifelse(rowSums(is.na(ders[paste0("socialdev_cders_", c(25, 21, 12, 11, 23,29))]))==0, 
                                               rowSums(ders[paste0("socialdev_cders_", c(25, 21, 12, 11, 23,29))]),NA),
                   ders_goals = ifelse(rowSums(is.na(ders[paste0("socialdev_cders_", c(13,18,'20R',26,33))]))==0, 
                                       rowSums(ders[paste0("socialdev_cders_", c(13,18,'20R',26,33))]),NA),
                   ders_imupsitivty = ifelse(rowSums(is.na(ders[paste0("socialdev_cders_", c('03', 14, 19, '24R', 27, 32))]))==0, 
                                             rowSums(ders[paste0("socialdev_cders_", c('03', 14, 19, '24R', 27, 32))]),NA),
                   ders_awareness = ifelse(rowSums(is.na(ders[paste0("socialdev_cders_", c('2R', '6R', '8R', '10R', '17R', '34R'))]))==0, 
                                           rowSums(ders[paste0("socialdev_cders_", c('2R', '6R', '8R', '10R', '17R', '34R'))]),NA),
                   ders_strategies = ifelse(rowSums(is.na(ders[paste0("socialdev_cders_", c(15, 16, '22R', 28, 30, 31, 35, 36))]))==0, 
                                            rowSums(ders[paste0("socialdev_cders_", c(15, 16, '22R', 28, 30, 31, 35, 36))]),NA),
                   ders_clarity = ifelse(rowSums(is.na(ders[paste0("socialdev_cders_", c('1R', '04', '05', '7R', '09'))]))==0, 
                                         rowSums(ders[paste0("socialdev_cders_", c('1R', '04', '05', '7R', '09'))]),NA))

ders <- ders %>% 
  mutate_at(vars(paste0("socialdev_cders_", c(25, 21, 12, 11, 23, 29, 13, 18, '20R', 26, 33, '03', 14, 19, '24R', 27, 32, '2R', '6R', '8R', '10R', '17R', '34R', 15, 
                                              16, '22R', 28, 30, 31, 35, 36, '1R', '04', '05', '7R', '09'))), as.numeric) %>%
  mutate(
    ders_total = ifelse(
      rowSums(is.na(ders[paste0("socialdev_cders_", c(25, 21, 12, 11, 23, 29, 13, 18, '20R', 26, 33, '03', 14, 19, '24R', 27, 32, '2R', '6R', '8R', '10R', '17R', '34R', 15, 
                                                      16, '22R', 28, 30, 31, 35, 36, '1R', '04', '05', '7R', '09'))])) == 0,
      rowSums(ders[paste0("socialdev_cders_", c(25, 21, 12, 11, 23, 29, 13, 18, '20R', 26, 33, '03', 14, 19, '24R', 27, 32, '2R', '6R', '8R', '10R', '17R', '34R', 15, 
                                                16, '22R', 28, 30, 31, 35, 36, '1R', '04', '05', '7R', '09'))]),
      NA
    )
  )

ders <- ders %>% select(1, 86:92) 

vict_ders<-vict_temperament %>% left_join(ders, by="src_subject_id")
vict_ders <- vict_ders %>% 
  rename(ID = src_subject_id)
victall<-vict%>% left_join(vict_ders, by="ID")

write.csv(victall, "/Users/icd/Desktop/UMN/Research/Projects/FYPR/data/measurement_f.csv")

####Cronbach####
library(psych)

# Create the vector of item names
cads_items <- paste0("socialdev_cpd_", c("051_cads", "052_cads", "053_cads", "054_cads", 
                                         "059_cads", "060_cads", "061_cads", "063_cads", 
                                         "069_cads", "071_cads", "072_cads"))

# Run Cronbach's alpha
alpha(temperament[, cads_items])

# Define ICU item names
icu_items <- paste0("socialdev_cpd_", c("055_icu", "056_icu", "057_icu", "058_icu", 
                                        "062_icur", "064_icur", "065_icur", "066_icur", 
                                        "067_icu", "070_icu", "073_icur", "074_icur", 
                                        "075_icur", "076_icu", "077_icu"))

# Run Cronbach's alpha
alpha(temperament[, icu_items])

pbpro_items <- paste0("socialdev_cpb_", c("01","03","05","07","09","12","14","16"))

# Run Cronbach's alpha
alpha(vict_temperament[, pbpro_items])
# Define PBANTI item names
pbanti_items <- paste0("socialdev_cpb_", c("02", "06", "10", "13", "17"))

# Run Cronbach's alpha
alpha(vict_temperament[, pbanti_items])
# Define PBSUB item names
pbsub_items <- paste0("socialdev_cpb_", c("04","08","11","15"))

# Run Cronbach's alpha
alpha(vict_temperament[, pbsub_items])


vict_delinq_subset <- vict_delinq[, delinq_vars]

vict_delinq_subset_clean <- vict_delinq_subset %>%
  select(-socialdev_crd_42, -socialdev_crd_41)

# Run alpha with pairwise complete obs
alpha(vict_delinq_subset_clean, use = "pairwise.complete.obs")


# Combine and build item names
ders_items <- paste0("socialdev_cders_", 
                     c(25, 21, 12, 11, 23, 29, 13, 18, '20R', 26, 33, '03', 14, 19, 
                       '24R', 27, 32, '2R', '6R', '8R', '10R', '17R', '34R', 15, 16, 
                       '22R', 28, 30, 31, 35, 36, '1R', '04', '05', '7R', '09'))
# Create numeric version of those variables
ders_numeric <- ders %>%
  select(all_of(ders_items)) %>%
  mutate(across(everything(), ~ as.numeric(as.character(.))))
# Compute Cronbach's alpha
alpha(ders_numeric, use = "pairwise.complete.obs")
