###Recodage
b <- b %>%
  mutate(Num6 = case_when(
    Num6 %in% c("Je ne sais pas", "Je ne me rappelle pas") ~ "Non-réponse",
    TRUE ~ Num6
  ))

b <- b %>%
  mutate(Ami5 = if_else(Ami5 %in% "Je ne sais pas",
                        NA_character_,
                        Num6))

b <- b %>%
  mutate(Soc3_2 = recode(Soc3_2,
                         "Pas du tout d’accord" = 2,
                         "Plutôt pas d’accord" = 1,
                         "Neutre / Ne me prononce pas" = 0,
                         "Plutôt d’accord" = -1,
                         "Tout à fait d’accord" = -2))
a <- a %>%
  mutate(Adu2 = recode(Adu2,
                       "Oui" = 1,
                       "Non" = 0))
b <- b %>%
  mutate(Inc1_4 = as.numeric(Inc1_4))
a <- a %>%
  mutate(Adu_sum = Adu1 + Adu2)
b <- b %>%
  mutate(Soc3_avg = rowMeans(select(., starts_with("Soc3_")), na.rm = TRUE))
b <- b %>%
  mutate(Soc3_avg_centered = Soc3_avg - median(Soc3_avg, na.rm = TRUE))
b <- b %>%
  mutate(Soc3_avg = rowMeans(select(., starts_with("Soc3_")), na.rm = TRUE))
b <- b %>%
  mutate(Soc3_avg_centered = Soc3_avg - median(Soc3_avg, na.rm = TRUE))
irec(b$Soc3_2)

irec(b$Soc3_2)
## Recoding b$Soc3_2 into b$Soc3_2_rec
b$Soc3_2_rec <- as.character(b$Soc3_2)
b$Soc3_2_rec[b$Soc3_2 == "-2"] <- "2"
b$Soc3_2_rec[b$Soc3_2 == "-1"] <- "1"
b$Soc3_2_rec[b$Soc3_2 == "1"] <- "-1"
b$Soc3_2_rec[b$Soc3_2 == "2"] <- "-2"
b$Soc3_2 <- b$Soc3_2_rec
b$Soc3_2 <- as.numeric(b$Soc3_2_rec)

irec(b$Soc3_10)
## Recoding b$Soc3_10 into b$Soc3_10_rec
b$Soc3_10_rec <- as.character(b$Soc3_10)
b$Soc3_10_rec[b$Soc3_10 == "-2"] <- "2"
b$Soc3_10_rec[b$Soc3_10 == "-1"] <- "1"
b$Soc3_10_rec[b$Soc3_10 == "1"] <- "-1"
b$Soc3_10_rec[b$Soc3_10 == "2"] <- "-2"
## Recoding b$Soc3_10_rec into b$Soc3_10
b$Soc3_10 <- b$Soc3_10_rec

irec(b$Soc3_2)
## Recoding b$Soc3_2 into b$Soc3_2_rec
b$Soc3_2_rec <- b$Soc3_2
b$Soc3_2_rec[b$Soc3_2 == "-2"] <- "2"
b$Soc3_2_rec[b$Soc3_2 == "-1"] <- "1"
b$Soc3_2_rec[b$Soc3_2 == "1"] <- "-1"
b$Soc3_2_rec[b$Soc3_2 == "2"] <- "-2"

b <- b %>%
  mutate(Soc3_8 = as.numeric(Soc3_8))

icut(b$Soc3_avg_centered)
## Cutting b$Soc3_avg_centered into b$Soc3_avg_centered_rec
b$Soc3_avg_centered_rec <- cut(
  b$Soc3_avg_centered,
  breaks = c(-Inf, -1.5, -1, -0.5, 0, 0.5, 1, Inf),
  include.lowest = TRUE,
  right = FALSE
)## Cutting b$Soc3_avg_centered into b$Soc3_avg_centered_rec

b$Soc3_avg_centered_rec <- cut(b$Soc3_avg_centered,
                               include.lowest = TRUE,
                               right = FALSE,
                               dig.lab = 4,
                               breaks = c(-1.5, -1, -0.5, 0, 0.5, 1))
                               
b$Soc3_avg_grouped <- cut(b$Soc3_avg,
                          breaks = c(-Inf, -0.5, 0.5, Inf),
                          labels = c("Faible", "Moyen", "Élevé"),
                          include.lowest = TRUE)

icut(H4.1$Soc3_avg_centered)
## Cutting H4.1$Soc3_avg_centered into H4.1$Soc3_avg_centered_rec
H4.1$Soc3_avg_centered_rec <- cut(H4.1$Soc3_avg_centered,
                                  include.lowest = TRUE,
                                  right = FALSE,
                                  dig.lab = 4,
                                  breaks = c(-1.5, -1.34203296703297, -1.30357142857143, 0.1875, 0.616071428571429)
)

H4.2_prop <- H4.2
H4.2_prop[, 1:3] <- H4.2_prop[, 1:3] / rowSums(H4.2_prop[, 1:3]) * 100

H2 <-H2[, c(ncol(df), 1:(ncol(df)-1))]  # Reorder to put "Sexe" first
# Reorder factor for Frequence
data$Frequence <- factor(data$Frequence, levels = c("Jamais ou presque jamais", "Parfois", "Souvent"))

iorder(a$Traj1)
## Reordering a$Traj1
a$Traj1 <- factor(a$Traj1,
                  levels = c(
                    "Moins de 5 minutes", "Entre 5 et 15 minutes", "Entre 15 et 30 minutes",
                    "Plus de 30 minutes"))

# Reshape to long format and set level order
H4.2_long_prop <- pivot_longer(H4.2_prop, cols = c(Faible, Moyen, Élevé),
                               names_to = "Niveau", values_to = "Pourcentage") %>%
  mutate(Niveau = factor(Niveau, levels = c("Faible", "Moyen", "Élevé")))

# Reorder factor for Frequence
data$Frequence <- factor(data$Frequence, levels = c("Jamais ou presque jamais", "Parfois", "Souvent"))

# Order levels
data$Frequence <- factor(data$Frequence, levels = c("Jamais ou presque jamais", "Parfois", "Souvent"))

table_summary <- H5.3 %>%
  select(Sex, Inc5_1_rec, Inc5_2_rec, Inc5_3_rec, Inc5_4_rec, Inc5_5_rec, Inc5_6_rec, Inc5_7_rec) %>%
  mutate(across(starts_with("Inc5_"), ~ . == "Oui")) %>%   # Convert to logical: TRUE if "Oui"
  group_by(Sex) %>%
  summarise(across(everything(), sum, na.rm = TRUE)) 

# Convert to percentages
H4.2_prop <- H4.2
H4.2_prop[, 1:3] <- H4.2_prop[, 1:3] / rowSums(H4.2_prop[, 1:3]) * 100

                               