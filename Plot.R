library(tidyr)
library(posterior)
library(tidyverse)
library(psych)
library(viridis)
library(brms)
library(loo)
library(tidybayes)
library(bayesplot)
library(cowplot)
library(purrr)
library(modelr)
library(caret)
library(ggmcmc)
library(ggthemes)
library(ggridges)
library(ggplot2)
library(lmerTest)
library(broom)
library(writexl)
library(lme4)
library(cvms)

####Main Effects####
# Extract posterior samples for fit4 models
posterior_4_trf1 <- as_draws_df(fit4_trf1) %>%
  select(`b_icustd_scalef1`, `b_cadslstd_scalef1`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "4_trf1", Predictor = "f1", Response = case_when(
    Parameter == "b_icustd_scalef1" ~ "icu_std",
    Parameter == "b_cadslstd_scalef1" ~ "cadsl_std"
  ))

posterior_4_trf2 <- as_draws_df(fit4_trf2) %>%
  select(`b_icustd_scalef2`, `b_cadslstd_scalef2`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "4_trf2", Predictor = "f2", Response = case_when(
    Parameter == "b_icustd_scalef2" ~ "icu_std",
    Parameter == "b_cadslstd_scalef2" ~ "cadsl_std"
  ))

posterior_4_trf3 <- as_draws_df(fit4_trf3) %>%
  select(`b_icustd_scalef3`, `b_cadslstd_scalef3`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "4_trf3", Predictor = "f3", Response = case_when(
    Parameter == "b_icustd_scalef3" ~ "icu_std",
    Parameter == "b_cadslstd_scalef3" ~ "cadsl_std"
  ))

# Extract posterior samples for fit5 models
posterior_5_trf1 <- as_draws_df(fit5_trf1) %>%
  select(`b_pbprostd_scalef1`, `b_pbantistd_scalef1`, `b_pbsubstd_scalef1`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "5_trf1", Predictor = "f1", Response = case_when(
    Parameter == "b_pbprostd_scalef1" ~ "pb_pro",
    Parameter == "b_pbantistd_scalef1" ~ "pb_anti",
    Parameter == "b_pbsubstd_scalef1" ~ "pb_sub"
  ))

posterior_5_trf2 <- as_draws_df(fit5_trf2) %>%
  select(`b_pbprostd_scalef2`, `b_pbantistd_scalef2`, `b_pbsubstd_scalef2`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "5_trf2", Predictor = "f2", Response = case_when(
    Parameter == "b_pbprostd_scalef2" ~ "pb_pro",
    Parameter == "b_pbantistd_scalef2" ~ "pb_anti",
    Parameter == "b_pbsubstd_scalef2" ~ "pb_sub"
  ))

posterior_5_trf3 <- as_draws_df(fit5_trf3) %>%
  select(`b_pbprostd_scalef3`, `b_pbantistd_scalef3`, `b_pbsubstd_scalef3`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "5_trf3", Predictor = "f3", Response = case_when(
    Parameter == "b_pbprostd_scalef3" ~ "pb_pro",
    Parameter == "b_pbantistd_scalef3" ~ "pb_anti",
    Parameter == "b_pbsubstd_scalef3" ~ "pb_sub"
  ))

# Extract posterior samples for fit6 models
posterior_6 <- bind_rows(
  as_draws_df(fit6_trf1) %>%
    select(`b_scalef1`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f1", Model = "6_trf1", Response = "delinq"),
  as_draws_df(fit6_trf2) %>%
    select(`b_scalef2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f2", Model = "6_trf2", Response = "delinq"),
  as_draws_df(fit6_trf3) %>%
    select(`b_scalef3`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f3", Model = "6_trf3", Response = "delinq")
)

# Extract posterior samples for fit7 models
posterior_7 <- bind_rows(
  as_draws_df(fit7_trf1) %>%
    select(`b_scalef1`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f1", Model = "7_trf1", Response = "ders"),
  as_draws_df(fit7_trf2) %>%
    select(`b_scalef2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f2", Model = "7_trf2", Response = "ders"),
  as_draws_df(fit7_trf3) %>%
    select(`b_scalef3`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f3", Model = "7_trf3", Response = "ders")
)

# Extract posterior samples for fit7 models
posterior_8 <- bind_rows(
  as_draws_df(fit8_trf1) %>%
    select(`b_scalef1`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f1", Model = "8_trf1", Response = "youthsu"),
  as_draws_df(fit8_trf2) %>%
    select(`b_scalef2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f2", Model = "8_trf2", Response = "youthsu"),
  as_draws_df(fit8_trf3) %>%
    select(`b_scalef3`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f3", Model = "8_trf3", Response = "youthsu")
)


# Combine all posterior samples
all_posterior_data <- bind_rows(
  posterior_4_trf1,
  posterior_4_trf2,
  posterior_4_trf3,
  posterior_5_trf1,
  posterior_5_trf2,
  posterior_5_trf3,
  posterior_6,
  posterior_7,
  posterior_8
)

library(ggridges)
library(ggplot2)

# Step 1: Rename and reorder the variables for `Response` and `Predictor`
all_posterior_data <- all_posterior_data %>%
  mutate(
    Response = factor(
      Response,
      levels = rev(c("ders", "cadsl_std", "icu_std", "delinq", "youthsu", "pb_pro", "pb_anti", "pb_sub")),
      labels = rev(c("DERS", "CADS", "ICU", "DELINQ", "YSUB", "PBPRO", "PBANTI", "PBSUB"))
    ),
    Predictor = factor(
      Predictor,
      levels = c("f1", "f3", "f2"),
      labels = c("Direct Violence",  "Peer Victimization","Environmental Violence")
    )
  )



# Step 2: Plot
ggplot(all_posterior_data, aes(x = Estimate, y = Response, fill = Predictor)) +
  geom_density_ridges(alpha = 0.7, scale = 1.2, rel_min_height = 0.01) +  # Adjust scale for ridges
  geom_vline(xintercept = 0.0, linetype = "dashed", color = "black") +  # Vertical dashed line at 0
  facet_wrap(~ Predictor, nrow = 1) +
  labs(
    x = "Posterior Estimate",
    y = "Developmental Characteristics",
    title = "Posterior Estimates from Bayesian Models",
    subtitle = "Multivariate Main Effects Linking Victimization Factors to Developmental Characteristics"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "none",
    axis.text.y = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

##### Sex Moderation####
# Extract posterior samples for fit4 models
posterior_4_trf1m <- as_draws_df(fit4_trf1sx) %>%
  select(`b_icustd_scalef1:sex2`, `b_cadslstd_scalef1:sex2`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "4_trf1", Predictor = "f1", Response = case_when(
    Parameter == "b_icustd_scalef1:sex2" ~ "icu_std",
    Parameter == "b_cadslstd_scalef1:sex2" ~ "cadsl_std"
  ))

posterior_4_trf2m <- as_draws_df(fit4_trf2sx) %>%
  select(`b_icustd_scalef2:sex2`, `b_cadslstd_scalef2:sex2`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "4_trf2", Predictor = "f2", Response = case_when(
    Parameter == "b_icustd_scalef2:sex2" ~ "icu_std",
    Parameter == "b_cadslstd_scalef2:sex2" ~ "cadsl_std"
  ))

posterior_4_trf3m <- as_draws_df(fit4_trf3sx) %>%
  select(`b_icustd_scalef3:sex2`, `b_cadslstd_scalef3:sex2`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "4_trf3", Predictor = "f3", Response = case_when(
    Parameter == "b_icustd_scalef3:sex2" ~ "icu_std",
    Parameter == "b_cadslstd_scalef3:sex2" ~ "cadsl_std"
  ))

# Extract posterior samples for fit5 models
posterior_5_trf1m <- as_draws_df(fit5_trf1sx) %>%
  select(`b_pbprostd_scalef1:sex2`, `b_pbantistd_scalef1:sex2`, `b_pbsubstd_scalef1:sex2`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "5_trf1", Predictor = "f1", Response = case_when(
    Parameter == "b_pbprostd_scalef1:sex2" ~ "pb_pro",
    Parameter == "b_pbantistd_scalef1:sex2" ~ "pb_anti",
    Parameter == "b_pbsubstd_scalef1:sex2" ~ "pb_sub"
  ))

posterior_5_trf2m <- as_draws_df(fit5_trf2sx) %>%
  select(`b_pbprostd_scalef2:sex2`, `b_pbantistd_scalef2:sex2`, `b_pbsubstd_scalef2:sex2`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "5_trf2", Predictor = "f2", Response = case_when(
    Parameter == "b_pbprostd_scalef2:sex2" ~ "pb_pro",
    Parameter == "b_pbantistd_scalef2:sex2" ~ "pb_anti",
    Parameter == "b_pbsubstd_scalef2:sex2" ~ "pb_sub"
  ))

posterior_5_trf3m <- as_draws_df(fit5_trf3sx) %>%
  select(`b_pbprostd_scalef3:sex2`, `b_pbantistd_scalef3:sex2`, `b_pbsubstd_scalef3:sex2`) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(Model = "5_trf3", Predictor = "f3", Response = case_when(
    Parameter == "b_pbprostd_scalef3:sex2" ~ "pb_pro",
    Parameter == "b_pbantistd_scalef3:sex2" ~ "pb_anti",
    Parameter == "b_pbsubstd_scalef3:sex2" ~ "pb_sub"
  ))

# Extract posterior samples for fit6 models
posterior_6m <- bind_rows(
  as_draws_df(fit6_trf1sx) %>%
    select(`b_scalef1:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f1", Model = "6_trf1", Response = "delinq"),
  as_draws_df(fit6_trf2sx) %>%
    select(`b_scalef2:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f2", Model = "6_trf2", Response = "delinq"),
  as_draws_df(fit6_trf3sx) %>%
    select(`b_scalef3:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f3", Model = "6_trf3", Response = "delinq")
)

# Extract posterior samples for fit7 models
posterior_7m <- bind_rows(
  as_draws_df(fit7_trf1sx) %>%
    select(`b_scalef1:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f1", Model = "7_trf1", Response = "ders"),
  as_draws_df(fit7_trf2sx) %>%
    select(`b_scalef2:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f2", Model = "7_trf2", Response = "ders"),
  as_draws_df(fit7_trf3sx) %>%
    select(`b_scalef3:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f3", Model = "7_trf3", Response = "ders")
)

# Extract posterior samples for fit7 models
posterior_8m <- bind_rows(
  as_draws_df(fit8_trf1sx) %>%
    select(`b_scalef1:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f1", Model = "8_trf1", Response = "youthsu"),
  as_draws_df(fit8_trf2sx) %>%
    select(`b_scalef2:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f2", Model = "8_trf2", Response = "youthsu"),
  as_draws_df(fit8_trf3sx) %>%
    select(`b_scalef3:sex2`) %>%
    pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
    mutate(Predictor = "f3", Model = "8_trf3", Response = "youthsu")
)
# Combine all posterior samples
all_posterior_data_m <- bind_rows(
  posterior_4_trf1m,
  posterior_4_trf2m,
  posterior_4_trf3m,
  posterior_5_trf1m,
  posterior_5_trf2m,
  posterior_5_trf3m,
  posterior_6m,
  posterior_7m,
  posterior_8m
)


# Step 1: Rename and reorder the variables for `Response` and `Predictor`
all_posterior_data_m <- all_posterior_data_m %>%
  mutate(
    Response = factor(
      Response,
      levels = c("ders", "cadsl_std", "icu_std","delinq","youthsu", "pb_pro", "pb_anti", "pb_sub"),
      labels = c("DERS", "CADS", "ICU", "DELINQ","YSUB","PBPRO", "PBANTI", "PBSUB")
    ),
    Predictor = factor(
      Predictor,
      levels = c("f1", "f3", "f2"),
      labels = c("Direct Violence",  "Peer Victimization","Environmental Violence")
    )
  )

# Step 1: Reverse the factor levels for Response (manually enforce top-to-bottom order)
all_posterior_data_m <- all_posterior_data_m %>%
  mutate(
    Response = factor(Response, levels = c("PBSUB", "PBANTI", "PBPRO","YSUB", "DELINQ", "ICU", "CADS", "DERS"))
  )

# Step 2: Plot
ggplot(all_posterior_data_m, aes(x = Estimate, y = Response, fill = Predictor)) +
  geom_density_ridges(alpha = 0.6, scale = 1.2, rel_min_height = 0.01) +  # Adjust scale for ridges
  geom_vline(xintercept = 0.0, linetype = "dashed", color = "black") +  # Vertical dashed line at 0
  facet_wrap(~ Predictor, nrow = 1) +
  labs(
    x = "Posterior Estimate",
    y = "Developmental Characteristics",
    title = "Posterior Estimates from Bayesian Models",
    subtitle = "Biological Sex Interactions: Victimization Factors & Developmental Characteristics"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "none",
    axis.text.y = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )




####three model graph####
# --- fit4_tr: ICU and CADS
post_emo <- as_draws_df(fit4_tr) %>%
  select(b_icustd_scalef1, b_icustd_scalef2, b_icustd_scalef3,
         b_cadslstd_scalef1, b_cadslstd_scalef2, b_cadslstd_scalef3) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(
    Predictor = case_when(
      str_detect(Parameter, "scalef1") ~ "Direct Violence",
      str_detect(Parameter, "scalef2") ~ "Environmental Violence",
      str_detect(Parameter, "scalef3") ~ "Peer Victimization"
    ),
    Outcome = case_when(
      str_detect(Parameter, "icustd") ~ "ICU",
      str_detect(Parameter, "cadslstd") ~ "CADS"
    )
  )

# --- fit5_tr: PBPRO, PBANTI, PBSUB
post_pb <- as_draws_df(fit5_tr) %>%
  select(b_pbprostd_scalef1, b_pbprostd_scalef2, b_pbprostd_scalef3,
         b_pbantistd_scalef1, b_pbantistd_scalef2, b_pbantistd_scalef3,
         b_pbsubstd_scalef1, b_pbsubstd_scalef2, b_pbsubstd_scalef3) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(
    Predictor = case_when(
      str_detect(Parameter, "scalef1") ~ "Direct Violence",
      str_detect(Parameter, "scalef2") ~ "Environmental Violence",
      str_detect(Parameter, "scalef3") ~ "Peer Victimization"
    ),
    Outcome = case_when(
      str_detect(Parameter, "pbprostd") ~ "PBPRO",
      str_detect(Parameter, "pbantistd") ~ "PBANTI",
      str_detect(Parameter, "pbsubstd") ~ "PBSUB"
    )
  )


# --- fit6_tr: DELINQ
post_delinq <- as_draws_df(fit6_tr) %>%
  select(b_scalef1, b_scalef2, b_scalef3) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(
    Predictor = case_when(
      str_detect(Parameter, "scalef1") ~ "Direct Violence",
      str_detect(Parameter, "scalef2") ~ "Environmental Violence",
      str_detect(Parameter, "scalef3") ~ "Peer Victimization"
    ),
    Outcome = "DELINQ"
  )

# --- fit7_tr: DERS
post_ders <- as_draws_df(fit7_tr) %>%
  select(b_scalef1, b_scalef2, b_scalef3) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(
    Predictor = case_when(
      str_detect(Parameter, "scalef1") ~ "Direct Violence",
      str_detect(Parameter, "scalef2") ~ "Environmental Violence",
      str_detect(Parameter, "scalef3") ~ "Peer Victimization"
    ),
    Outcome = "DERS"
  )

post_youthsu <- as_draws_df(fit8_tr) %>%
  select(b_scalef1, b_scalef2, b_scalef3) %>%
  pivot_longer(cols = everything(), names_to = "Parameter", values_to = "Estimate") %>%
  mutate(
    Predictor = case_when(
      str_detect(Parameter, "scalef1") ~ "Direct Violence",
      str_detect(Parameter, "scalef2") ~ "Environmental Violence",
      str_detect(Parameter, "scalef3") ~ "Peer Victimization"
    ),
    Outcome = "YSUB"
  )


# 2. Combine all into one dataframe

library(forcats)  # make sure forcats is loaded

post_all <- bind_rows(post_emo, post_pb, post_delinq, post_ders, post_youthsu) %>%
  mutate(
    Outcome = factor(Outcome, levels = c("DERS", "CADS", "ICU", "DELINQ","YSUB", "PBPRO", "PBANTI", "PBSUB")),
    Outcome = forcats::fct_rev(Outcome),  # 🔥 reverse the factor for plotting
    Predictor = factor(Predictor, levels = c("Direct Violence", "Peer Victimization", "Environmental Violence"))
  )

ggplot(post_all, aes(x = Estimate, y = Outcome, fill = Predictor)) +
  geom_density_ridges(alpha = 0.7, scale = 1.2, rel_min_height = 0.01, color = "black") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  facet_wrap(~ Predictor, nrow = 1) +
  labs(
    x = "Posterior Estimate",
    y = "Developmental Characteristics",
    title = "Posterior Estimates from Bayesian Models",
    subtitle = "Main Effects Linking All Victimization Factors Simultaneously to Developmental Characteristics"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "none",
    axis.text.y = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )




