####SET UP#####
vict_date <- read.csv("/Users/icd/Desktop/UMN/RESEARCH/Projects/FYPR/abcd-data-release-5.1/substudies/social-development/sd_p_vt.csv")
visit_date <- read.csv("/Users/icd/Desktop/UMN/RESEARCH/Projects/FYPR/abcd-data-release-5.1/core/abcd-general/abcd_y_lt.csv")
youth_sub <- read.csv("/Users/icd/Desktop/UMN/RESEARCH/Projects/FYPR/data/youth_sui.csv")
youth_sub2 <- read.csv("/Users/icd/Desktop/UMN/RESEARCH/Projects/FYPR/abcd-data-release-5.1/core/substance-use/su_y_sui.csv")

library(tidyverse)
library(lubridate)
library(polycor)
library(psych)
library(GPArotation)
library(ggplot2)
library(reshape2)
library(gtsummary)
library(tableone)
library(writexl)
library(compareGroups)
library(na.tools)
library(tableone)
library(tidyr)
library(tibble)
library(purrr)

###CLEAN DATA#####
#getting the dates of social dev visits

vict_date <-vict_date %>% filter(eventname=="sd_wave1_arm_3") %>%
  select(src_subject_id, socialdev_visit_date)

vict_date <- vict_date %>% mutate(sd_date=date(socialdev_visit_date))
visit_date <- visit_date %>% select(src_subject_id, eventname, interview_date, interview_age)

IDlist<- vict_date$src_subject_id

####Baseline youth substance use####
youth_sub2 <- youth_sub2 %>% filter(src_subject_id %in% IDlist)
youth_sub2_base <- youth_sub2 %>% filter(eventname=="baseline_year_1_arm_1")
ysub_vars <- c(
  "tlfb_alc_sip",
  "tlfb_alc_use",
  "tlfb_tob_puff",
  "tlfb_cig_use",
  "tlfb_ecig_use",
  "tlfb_chew_use",
  "tlfb_cigar_use",
  "tlfb_hookah_use",
  "tlfb_pipes_use",
  "tlfb_nicotine_use",
  "tlfb_mj_puff",
  "tlfb_mj_use",
  "tlfb_blunt_use",
  "tlfb_edible_use",
  "tlfb_mj_conc_use",
  "tlfb_mj_drink_use",
  "tlfb_tincture_use",
  "tlfb_mj_synth_use",
  "tlfb_coc_use",
  "tlfb_bsalts_use",
  "tlfb_meth_use",
  "tlfb_mdma_use",
  "tlfb_ket_use",
  "tlfb_ghb_use",
  "tlfb_opi_use",
  "tlfb_hall_use",
  "tlfb_shrooms_use",
  "tlfb_salvia_use",
  "tlfb_steroids_use",
  "tlfb_bitta_use",
  "tlfb_sniff_use",
  "tlfb_inhalant_use",
  "tlfb_amp_use",
  "tlfb_tranq_use",
  "tlfb_vicodin_use",
  "tlfb_cough_use",
  "tlfb_other_use"
)

youth_sub2_base <- youth_sub2_base %>% 
  select(src_subject_id, all_of(ysub_vars))

youth_sub2_base <- youth_sub2_base %>%
  mutate(totalyouthsu_base = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_base <- youth_sub2_base %>% select(ID=src_subject_id, totalyouthsu_base)

youth_sub <- youth_sub %>% filter(src_subject_id %in% IDlist)
visit_date <- visit_date %>%filter(src_subject_id %in% IDlist)
youth_sub <- youth_sub %>%
  filter(eventname != "baseline_year_1_arm_1")

###more visit organizing###
visit_date <- visit_date %>%
  mutate(visitdate = mdy(interview_date))
visit_date <- visit_date %>% select(-interview_date)
youth_visit <- youth_sub %>% left_join(visit_date, by=c("src_subject_id","eventname"))
vict_date<-vict_date %>% select(-socialdev_visit_date)
youth_vict <- youth_visit %>% left_join(vict_date, by="src_subject_id")

youth_vict <- youth_vict %>% select(src_subject_id, eventname, visitdate, sd_date,everything())

youth_vict <- youth_vict%>% group_by(src_subject_id) %>% mutate(datedif=visitdate-sd_date, datedifabs=abs(visitdate-sd_date))
youth_vict <- youth_vict %>% group_by(src_subject_id) %>% mutate(mindif=min(datedif), minabs=min(datedifabs))


youth_0day <- youth_vict %>%
  filter(minabs >= 0 & minabs <= 90)

youth_0day <- youth_0day %>%
  group_by(src_subject_id) %>%
  slice_min(datedifabs, n = 1, with_ties = FALSE) %>%
  ungroup()


IDlist2_0to90 <- youth_0day$src_subject_id

youth_vict2 <- youth_vict %>%
  filter(!src_subject_id %in% IDlist2_0to90)

# 0) (optional but recommended) coerce to numeric in case they're character
youth_vict2 <- youth_vict2 %>%
  mutate(
    src_subject_id = trimws(src_subject_id),
    minabs  = as.numeric(minabs),
    datedif = as.numeric(datedif)
  )

# 1) find the IDs that have ANY matching row
ids_to_anyabsmatch <- youth_vict2 %>%
  group_by(src_subject_id) %>%
  summarise(has_match = any(minabs == datedif, na.rm = TRUE), .groups = "drop") %>%
  filter(has_match) %>%
  pull(src_subject_id)

# 2) remove ALL rows for those IDs
youth_vict2_filtered <- youth_vict2 %>%
  filter(!src_subject_id %in% ids_to_anyabsmatch)

youth_vict2_filter2<-youth_vict2 %>%
  filter(src_subject_id %in% ids_to_anyabsmatch)

youth_vict2_filter2 <- youth_vict2_filter2 %>% filter(datedif==minabs)

youth_vict3 <- youth_vict2_filtered %>%      # just in case
  group_by(src_subject_id) %>%
  mutate(any_pos = any(datedif > 0, na.rm = TRUE)) %>%  # does this ID have any positive datedif?
  filter(!(any_pos & datedif < 0)) %>%             # if yes, drop the negative rows; otherwise keep all
  ungroup() %>%
  select(-any_pos)

youth_vict4 <- youth_vict3 %>%
  group_by(src_subject_id) %>%
  slice_min(datedifabs, n = 1, with_ties = FALSE) %>%
  ungroup()

youth_vict5 <- youth_vict4 %>% filter(datedif>80)

all_ids <- bind_rows(
  youth_vict5  %>% select(src_subject_id) %>% mutate(source = "youth_vict5"),
  youth_vict2_filter2 %>% select(src_subject_id) %>% mutate(source = "youth_vict2_filter2"),
  youth_0day   %>% select(src_subject_id) %>% mutate(source = "youth_0day")
)

# Count how many datasets each ID appears in
dup_summary <- all_ids %>%
  distinct() %>%
  count(src_subject_id, sort = TRUE)

# See IDs that appear in more than one dataset
dup_summary %>%
  filter(n > 1)
combined <- rbind(youth_vict5, youth_vict2_filter2, youth_0day)

###incrementally adding up YSUB#####
#year 1
combined_y1 <- combined %>% filter(eventname=="1_year_follow_up_y_arm_1")
y1list <-combined_y1$src_subject_id

youth_sub2_y1 <- youth_sub2 %>% filter(src_subject_id %in% y1list) %>% filter(eventname=="1_year_follow_up_y_arm_1")

ysub_vars_l <- c(
  "tlfb_alc_sip_l",
  "tlfb_alc_use_l",
  "tlfb_tob_puff_l",
  "tlfb_cig_use_l",
  "tlfb_ecig_use_l",
  "tlfb_chew_use_l",
  "tlfb_cigar_use_l",
  "tlfb_hookah_use_l",
  "tlfb_pipes_use_l",
  "tlfb_nicotine_use_l",
  "tlfb_mj_puff_l",
  "tlfb_mj_use_l",
  "tlfb_blunt_use_l",
  "tlfb_edible_use_l",
  "tlfb_mj_conc_use_l",
  "tlfb_mj_drink_use_l",
  "tlfb_tincture_use_l",
  "tlfb_mj_synth_use_l",
  "tlfb_coc_use_l",
  "tlfb_bsalts_use_l",
  "tlfb_meth_use_l",
  "tlfb_mdma_use_l",
  "tlfb_ket_use_l",
  "tlfb_ghb_use_l",
  "tlfb_opi_use_l",
  "tlfb_lsd_use_l",
  "tlfb_shrooms_use_l",
  "tlfb_salvia_use_l",
  "tlfb_steroids_use_l",
  "tlfb_bitta_use_l",
  "tlfb_inhalant_use_l",
  "tlfb_amp_use_l",
  "tlfb_tranq_use_l",
  "tlfb_vicodin_use_l",
  "tlfb_cough_use_l",
  "tlfb_other_use_l"
)

youth_sub2_y1 <- youth_sub2_y1 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y1 <- youth_sub2_y1 %>%
  mutate(totalyouthsu_y1 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y1 <- youth_sub2_y1 %>% select(ID=src_subject_id, totalyouthsu_y1)

#Year 2
combined_y2 <- combined %>% filter(eventname=="2_year_follow_up_y_arm_1")
y2list <-combined_y2$src_subject_id

youth_sub2_y2 <- youth_sub2 %>% filter(src_subject_id %in% y2list) %>% filter(eventname=="2_year_follow_up_y_arm_1")
youth_sub2_y2 <- youth_sub2_y2 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y2 <- youth_sub2_y2 %>%
  mutate(totalyouthsu_y2 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y2 <- youth_sub2_y2 %>% select(ID=src_subject_id, totalyouthsu_y2)

#Year 1 of year 2

youth_sub2_y2_y1 <- youth_sub2 %>% filter(src_subject_id %in% y2list) %>% filter(eventname=="1_year_follow_up_y_arm_1")

youth_sub2_y2_y1 <- youth_sub2_y2_y1 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y2_y1 <- youth_sub2_y2_y1 %>%
  mutate(totalyouthsu_y2_y1 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y2_y1 <- youth_sub2_y2_y1 %>%
  select(ID=src_subject_id, totalyouthsu_y2_y1)

#combine y1 and y2
youth_combined <- youth_sub2_base %>% left_join(youth_sub2_y1, by="ID")
youth_combined_y2 <- youth_combined %>% left_join(youth_sub2_y2, by="ID")
youth_combined_y2_y1 <- youth_combined_y2 %>% left_join(youth_sub2_y2_y1, by="ID")

###Year 3
combined_y3 <- combined %>% filter(eventname=="3_year_follow_up_y_arm_1")
y3list <-combined_y3$src_subject_id

youth_sub2_y3 <- youth_sub2 %>% filter(src_subject_id %in% y3list) %>% filter(eventname=="3_year_follow_up_y_arm_1")
youth_sub2_y3 <- youth_sub2_y3 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y3 <- youth_sub2_y3 %>%
  mutate(totalyouthsu_y3 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y3 <- youth_sub2_y3 %>% select(ID=src_subject_id, totalyouthsu_y3)

#Year 1 of year 3

youth_sub2_y3_y1 <- youth_sub2 %>% filter(src_subject_id %in% y3list) %>% filter(eventname=="1_year_follow_up_y_arm_1")

youth_sub2_y3_y1 <- youth_sub2_y3_y1 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y3_y1 <- youth_sub2_y3_y1 %>%
  mutate(totalyouthsu_y3_y1 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y3_y1 <- youth_sub2_y3_y1 %>%
  select(ID=src_subject_id, totalyouthsu_y3_y1)
#year 2 of year 3
youth_sub2_y3_y2 <- youth_sub2 %>% filter(src_subject_id %in% y3list) %>% filter(eventname=="2_year_follow_up_y_arm_1")

youth_sub2_y3_y2 <- youth_sub2_y3_y2 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y3_y2 <- youth_sub2_y3_y2 %>%
  mutate(totalyouthsu_y3_y2 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y3_y2 <- youth_sub2_y3_y2 %>%
  select(ID=src_subject_id, totalyouthsu_y3_y2)

youth_combined_y3 <- youth_combined_y2_y1 %>% left_join(youth_sub2_y3, by="ID") %>%
  left_join(youth_sub2_y3_y1,    by = "ID") %>%
  left_join(youth_sub2_y3_y2, by = "ID")

#year 4
combined_y4 <- combined %>% filter(eventname=="4_year_follow_up_y_arm_1")
y4list <-combined_y4$src_subject_id

youth_sub2_y4 <- youth_sub2 %>% filter(src_subject_id %in% y4list) %>% filter(eventname=="4_year_follow_up_y_arm_1")
youth_sub2_y4 <- youth_sub2_y4 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y4 <- youth_sub2_y4 %>%
  mutate(totalyouthsu_y4 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y4 <- youth_sub2_y4 %>% select(ID=src_subject_id, totalyouthsu_y4)

#Year 1 of year 4

youth_sub2_y4_y1 <- youth_sub2 %>% filter(src_subject_id %in% y4list) %>% filter(eventname=="1_year_follow_up_y_arm_1")

youth_sub2_y4_y1 <- youth_sub2_y4_y1 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y4_y1 <- youth_sub2_y4_y1 %>%
  mutate(totalyouthsu_y4_y1 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y4_y1 <- youth_sub2_y4_y1 %>%
  select(ID=src_subject_id, totalyouthsu_y4_y1)
#year 2 of year 4
youth_sub2_y4_y2 <- youth_sub2 %>% filter(src_subject_id %in% y4list) %>% filter(eventname=="2_year_follow_up_y_arm_1")

youth_sub2_y4_y2 <- youth_sub2_y4_y2 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y4_y2 <- youth_sub2_y4_y2 %>%
  mutate(totalyouthsu_y4_y2 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y4_y2 <- youth_sub2_y4_y2 %>%
  select(ID=src_subject_id, totalyouthsu_y4_y2)
#year 3 of year 4
youth_sub2_y4_y3 <- youth_sub2 %>% filter(src_subject_id %in% y4list) %>% filter(eventname=="3_year_follow_up_y_arm_1")

youth_sub2_y4_y3 <- youth_sub2_y4_y3 %>% 
  select(src_subject_id, all_of(ysub_vars_l))

youth_sub2_y4_y3 <- youth_sub2_y4_y3 %>%
  mutate(totalyouthsu_y4_y3 = rowSums(select(., 2:37), na.rm = TRUE))

youth_sub2_y4_y3 <- youth_sub2_y4_y3 %>%
  select(ID=src_subject_id, totalyouthsu_y4_y3)


youth_combined_y4 <- youth_combined_y3 %>% left_join(youth_sub2_y4, by="ID") %>%
  left_join(youth_sub2_y4_y2,  by = "ID") %>%
  left_join(youth_sub2_y4_y1, by = "ID")%>%
  left_join(youth_sub2_y4_y3, by = "ID")

youth_combined_y4 <- youth_combined_y4 %>%
  mutate(totalyouthsu_f = rowSums(select(., 2:12), na.rm = TRUE))

youth_combined_y4 <- youth_combined_y4 %>% select(ID, totalyouthsu_f)
df <- read.csv("/Users/icd/Desktop/UMN/Research/Projects/FYPR/data/measurement_f2.csv", stringsAsFactors = F)
df <- df %>% left_join(youth_combined_y4, by="ID")
write.csv(df,"/Users/icd/Desktop/UMN/Research/Projects/FYPR/data/measurement_f2.csv")

