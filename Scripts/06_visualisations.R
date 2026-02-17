# Plot


kable(tab1, caption = "Contingency Table: Sexe vs Inc5_1_rec")


kable(df_scaled, caption = " Te sens-tu en sécurité dans les lieux suivantes?") %>%
  kable_styling(full_width = FALSE, position = "center", bootstrap_options = c("striped", "hover")) %>%
  footnote(general = "Note: les réponses représentent un pourcentage de réponses positives à la question", 
           general_title = "")

df_scaled<-df_scaled*100
df_scaled <- df_scaled %>%
  mutate(Sexe = c("Un garçon", "Une fille"))
df_scaled <- df_scaled %>%
  relocate(Sexe, .before = everything())
H4.1_tab

df <- data.frame(
  Réponse = c("Non", "Oui"),
  `Très faible` = c(0, 6),
  Faible = c(10, 9),
  Moyenne = c(10, 0),
  Élevé = c(15, 2)
)

# Convert to long format
df_long <- tidyr::pivot_longer(df, -Réponse, names_to = "Catégorie", values_to = "Valeur")

# Plot
ggplot(H4.2, aes(x = Catégorie, y = Valeur, fill = Réponse)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Relation entre qualité des relations sociales et harcèlement en ligne",
    x = "Qualité des relations sociales",
    y = "Nombre de réponses",
    fill = "Harcèlement en ligne"
  ) +
  scale_fill_manual(values = c("Non" = "lightblue", "Oui" = "violet")) +
  theme_minimal()

df <- data.frame(
  Réponse = c("Non", "Oui"),
  `Très faible` = c(0, 6),
  Faible = c(10, 9),
  Moyenne = c(10, 0),
  Élevé = c(15, 2)
)

# Convert to long format
df_long <- tidyr::pivot_longer(df, -Réponse, names_to = "Catégorie", values_to = "Valeur")

# Plot
ggplot(H4.2, aes(x = Catégorie, y = Valeur, fill = Réponse)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Répartition des réponses par niveau perçu",
    x = "Niveau",
    y = "Nombre de réponses",
    fill = "Réponse"
  ) +
  scale_fill_manual(values = c("Non" = "lightblue", "Oui" = "violet")) +
  theme_minimal()

H4.2

H4.2 <- data.frame(
  Faible = c(0, 0, 0, 1, 17, 2, 12),  # Faible values for each Sexe
  Moyen = c(21, 27, 23, 70, 8, 4, 1),  # Moyen values
  Élevé = c(0, 43, 10, 24, 3, 9, 7)    # Élevé values
)
H5.1_visual <- data.frame(
  Sex = rep(c("Un garçon", "Une fille"), each = 2),
  Response = rep(c("Non", "Oui"), 2),
  Count = c(25, 49, 24, 116)
)

# Calculate percentages within each group
H5.1_visual_percent <- H5.1_visual %>%
  group_by(Sex) %>%
  mutate(Percent = Count / sum(Count) * 100)

# Plot as stacked bars
ggplot(H5.1_visual_percent, aes(x = Sex, y = Percent, fill = Response)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Non" = "lightblue", "Oui" = "violet")) +
  labs(
    title = "As-tu un adulte de confiance au collège en cas de problème personnel ou scolaire?",
    subtitle = "p = 0.009 | Cramér's V = 0.188",
    x = "",
    y = "Pourcentage des réponses",
    fill = "Réponse"
  ) +
  theme_minimal()

H5.2_visual <- data.frame(
  Sex = rep(c("Un garçon", "Une fille"), each = 2),
  Response = rep(c("Non", "Oui"), 2),
  Count = c(120, 13, 104, 45)
)

# Calculate percentages
H5.2_visual_percent <- H5.2_visual %>%
  group_by(Sex) %>%
  mutate(Percent = Count / sum(Count) * 100)

# Plot
ggplot(H5.2_visual_percent, aes(x = Sex, y = Percent, fill = Response)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Non" = "lightblue", "Oui" = "violet")) +
  labs(
    title = "Il y a au moins un(e) élève dans ma classe dont j'ai peur?",
    subtitle = "p = 0.001 | Cramér's V = 0.25",
    x = "",
    y = "Pourcentage des réponses",
    fill = "Réponse"
  ) +
  theme_minimal()



Lieu <- c(
  "Salles de classe", "Les cours d’EPS", "Les couloirs",
  "Réfectoire / Cantine", "la cour de récréation", "CDI", "Les abords du collège"
)

Garcon <- c(86.47, 86.47, 86.47, 86.47, 86.47, 91.73, 86.47)
Fille <- c(84.56, 73.83, 61.07, 66.44, 65.10, 90.60, 71.81)

df_manual <- data.frame(
  Lieu = rep(Lieu, times = 2),
  Pourcentage = c(Garcon, Fille),
  Sexe = rep(c("Un garçon", "Une fille"), each = length(Lieu))
)

# Plot
ggplot(df_manual, aes(x = Lieu, y = Pourcentage, fill = Sexe)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("Un garçon" = "lightblue", "Une fille" = "violet")) +
  labs(
    title = "Tu sens-tu en sécurité dans les lieux suivantes?",
    x = "Lieu",
    y = "Pourcentage de réponses positives",
    fill = "Sexe"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

H4.2
H4.2 <- data.frame(
  Faible = c(0, 0, 0, 1, 17, 2, 12),
  Moyen = c(21, 27, 23, 70, 8, 4, 1),
  Élevé = c(0, 43, 10, 24, 3, 9, 7)
)

# Add a row identifier (e.g., as "Groupe")
H4.2$Groupe <- as.factor(1:7)

# Convert to long format
H4.2_long <- tidyr::pivot_longer(H4.2, cols = c("Faible", "Moyen", "Élevé"),
                                 names_to = "Niveau", values_to = "Valeur")

# Plot
ggplot(H4.2_long, aes(x = Groupe, y = Valeur, fill = Niveau)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Relation entre qualité des relations sociales et harcelement en ligne",
    x = "Experience de hercèlment phisique",
    y = "Nombre de réponses",
    fill = "Qualité des relations sociales"
  ) +
  scale_fill_manual(values = c("Faible" = "#98FF98", "Moyen" = "lightblue", "Élevé" = "#EE82EE")) +
  theme_minimal()
H4.2
# Original data
H4.2 <- data.frame(
  Faible = c(0, 0, 0, 1, 17, 2, 12),
  Moyen = c(21, 27, 23, 70, 8, 4, 1),
  Élevé = c(0, 43, 10, 24, 3, 9, 7),
  Groupe = factor(1:7)
)

# Convert to percentages
H4.2 <- data.frame(
  Faible = c(0, 0, 0, 1, 17, 2, 12),
  Moyen = c(21, 27, 23, 70, 8, 4, 1),
  Élevé = c(0, 43, 10, 24, 3, 9, 7),
  Groupe = factor(1:7)
)

# Convert to percentages
H4.2_prop <- H4.2
H4.2_prop[, 1:3] <- H4.2_prop[, 1:3] / rowSums(H4.2_prop[, 1:3]) * 100

# Reshape to long format and set level order
H4.2_long_prop <- pivot_longer(H4.2_prop, cols = c(Faible, Moyen, Élevé),
                               names_to = "Niveau", values_to = "Pourcentage") %>%
  mutate(Niveau = factor(Niveau, levels = c("Faible", "Moyen", "Élevé")))

# Plot
ggplot(H4.2_long_prop, aes(x = Groupe, y = Pourcentage, fill = Niveau)) +
  geom_bar(stat = "identity", position = "stack", width = 0.6) +
  scale_fill_manual(
    values = c("Faible" = "#98FF98", "Moyen" = "lightblue", "Élevé" = "violet")
  ) +
  labs(
    title = "Relation entre qualité des relations sociales et harcèlement physique",
    subtitle = "p = 0.001 | Cramér's V = 0.58",
    x = "Expérience de harcèlement physique (1 = jamais, 7 = très souvent)",
    y = "Pourcentage",
    fill = "Qualité des relations sociales"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16),
    plot.subtitle = element_text(size = 12),
    axis.title.x = element_text(size = 11, margin = margin(t = 10)),
    axis.title.y = element_text(size = 11, margin = margin(r = 10)),
    axis.text = element_text(size = 10),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    legend.position = "right",
    panel.grid.major.y = element_line(color = "grey85"),
    panel.grid.minor = element_blank()
  )

colnames(H2)[1] <- "0"
rownames(H2) <- c("Sexe", "Un garçon", "Une fille")
H2
H2 <- as.data.frame(H2)       # Make sure it's a data frame
H2$Sexe <- rownames(df)             # Add row names as a new column
H2 <-H2[, c(ncol(df), 1:(ncol(df)-1))]  # Reorder to put "Sexe" first
rownames(df) <- NULL 

colnames(harcelement_regroupe) <- c("")
colnames(harcelement_regroupe) <- c("Sexe", "Jamais ou presque jamais", "Parfois", "Souvent")

ggplot(data_long, aes(x = "", y = Nombre, fill = Fréquence)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  facet_wrap(~Sexe) +
  labs(title = "Répartition du harcèlement physique par sexe",
       x = NULL, y = NULL) +
  theme_void() +
  theme(legend.position = "right")
library(tidyr)
data_long <- harcelement_regroupe %>%
  pivot_longer(cols = -Sexe, names_to = "Fréquence", values_to = "Nombre") %>%
  group_by(Sexe) %>%
  mutate(Percentage = Nombre / sum(Nombre) * 100)  # Calculate percentage

# Set custom colors for your pie chart
custom_colors <- c(
  "Jamais ou presque jamais" = "lightsalmon",
  "Parfois" = "lightblue",
  "Souvent" = "violet")

subtitle = "p = 0.001 | Cramér's V = 0.57",


ggplot(data_long, aes(x = "", y = Percentage, fill = Fréquence)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar(theta = "y") +
  facet_wrap(~Sexe) +
  scale_fill_manual(values = custom_colors) +
  labs(
    title = expression(bold("Répartition du harcèlement physique par sexe")),
    subtitle = "Comparaison des réponses selon le sexe",
    caption = "Note : 0-1 = 'Jamais ou presque jamais', 2-3 = 'Parfois', 4-5-6 = 'Souvent'",
    fill = "Fréquence"
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    plot.caption = element_text(size = 9, hjust = 0.5, face = "italic"),
    strip.text = element_text(size = 12)
  ) +
  geom_text(aes(label = paste0(round(Percentage, 1), "%")),
            position = position_stack(vjust = 0.5), size = 4)



data_long <- data.frame(
  Sexe = c("Un garçon", "Un garçon", "Un garçon", "Une fille", "Une fille", "Une fille"),
  Frequence = c("Jamais ou presque jamais", "Parfois", "Souvent",
                "Jamais ou presque jamais", "Parfois", "Souvent"),
  Percentage = c(18.5, 43.1, 38.5, 8.8, 25.3, 65.9)
)

data_long$Frequence <- factor(
  data_long$Frequence,
  levels = c("Jamais ou presque jamais", "Parfois", "Souvent")
)

# Compute label positions for each gender
data_long$ypos <- NA

# Manually calculate midpoint positions for each gender
for (sex in unique(data_long$Sexe)) {
  idx <- which(data_long$Sexe == sex)
  cumulative <- cumsum(data_long$Percentage[idx])
  data_long$ypos[idx] <- cumulative - data_long$Percentage[idx] / 2
}

# Custom colors
custom_colors <- c("Jamais ou presque jamais" = "violet",
                   "Parfois" = "lightblue",
                   "Souvent" = "mediumpurple")

# Plot
ggplot(data_long, aes(x = "", y = Percentage, fill = Frequence)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar("y") +
  facet_wrap(~Sexe) +
  scale_fill_manual(values = custom_colors) +
  geom_text(
    aes(y = ypos, label = paste0(round(Percentage, 1), "%")),
    size = 3.5, fontface = "bold"
  ) +
  labs(
    title = expression(bold("Répartition du harcèlement physique par sexe")),
    subtitle = "Comparaison des réponses selon le sexe",
    caption = "Note : 0-1 = 'Jamais ou presque jamais', 2-3 = 'Parfois', 4-5-6 = 'Souvent'",
    fill = "Fréquence"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    plot.caption = element_text(size = 9, hjust = 0.5, face = "italic"),
    strip.text = element_text(size = 12)
  )

data <- data.frame(
  Sexe = c("Un garçon", "Un garçon", "Un garçon",
           "Une fille", "Une fille", "Une fille"),
  Frequence = c("Jamais ou presque jamais", "Parfois", "Souvent",
                "Jamais ou presque jamais", "Parfois", "Souvent"),
  Percentage = c(18.5, 43.1, 38.5, 8.8, 25.3, 65.9)
)

# Reorder factor for Frequence
data$Frequence <- factor(data$Frequence, levels = c("Jamais ou presque jamais", "Parfois", "Souvent"))

# Compute position of labels per Sexe group
data <- data %>%
  group_by(Sexe) %>%
  arrange(Frequence) %>%
  mutate(ypos = cumsum(Percentage) - 0.5 * Percentage)

# Custom colors
custom_colors <- c("Jamais ou presque jamais" = "violet",
                   "Parfois" = "lightblue",
                   "Souvent" = "mediumpurple")

# Plot
data <- data.frame(
  Sexe = c("Un garçon", "Un garçon", "Un garçon",
           "Une fille", "Une fille", "Une fille"),
  Frequence = c("Jamais ou presque jamais", "Parfois", "Souvent",
                "Jamais ou presque jamais", "Parfois", "Souvent"),
  Percentage = c(18.5, 43.1, 38.5, 8.8, 25.3, 65.9)
)

# Order levels
data$Frequence <- factor(data$Frequence, levels = c("Jamais ou presque jamais", "Parfois", "Souvent"))

# Prepare data with correct label angle and position
data <- data %>%
  group_by(Sexe) %>%
  arrange(Frequence) %>%
  mutate(
    end = cumsum(Percentage),
    start = lag(end, default = 0),
    mid = (start + end) / 2,
    angle = 90 - 360 * mid / sum(Percentage),
    hjust = ifelse(angle < -90, 1, 0),
    angle = ifelse(angle < -90, angle + 180, angle),
    label = paste0(round(Percentage, 1), "%")
  )

# Colors
custom_colors <- c("Jamais ou presque jamais" = "violet",
                   "Parfois" = "lightblue",
                   "Souvent" = "mediumpurple")


ggplot(data, aes(x = "", y = Percentage, fill = Frequence)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar(theta = "y") +
  facet_wrap(~Sexe) +
  scale_fill_manual(values = custom_colors,
                    labels = c("Jamais ou presque jamais (0–1)", 
                               "Parfois (2–3)", 
                               "Souvent (4–6)")) +
  labs(
    title = expression(bold("Répartition du harcèlement physique par sexe")),
    subtitle = "Catégories regroupées selon la fréquence des actes subis",
    caption = "Note :\n- Garçons : Jamais ou presque jamais = 18.5 %, Parfois = 43.1 %, Souvent = 38.5 %\n- Filles : Jamais ou presque jamais = 8.8 %, Parfois = 25.3 %, Souvent = 65.9 %",
    fill = "Fréquence"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    plot.caption = element_text(size = 9.5, hjust = 0, face = "italic", margin = margin(t = 10)),
    strip.text = element_text(size = 12),
    legend.position = "right",
    legend.text = element_text(size = 10)
  )

kable(H8, caption = "Qualité des relations sociales") %>%
  kable_styling(full_width = FALSE, position = "center", bootstrap_options = c("striped", "hover"))

data2 <- data.frame(
  Sexe = c("Un garçon", "Un garçon", "Un garçon",
           "Une fille", "Une fille", "Une fille"),
  Niveau = c("Faible", "Moyen", "Élevé",
             "Faible", "Moyen", "Élevé"),
  Count = c(18, 61, 54, 14, 93, 42)
)

total_boys <- sum(data2$Count[1:3])  # Total for boys
total_girls <- sum(data2$Count[4:6])  # Total for girls
data2$Percentage <- c(
  data2$Count[1] / total_boys * 100,
  data2$Count[2] / total_boys * 100,
  data2$Count[3] / total_boys * 100,
  data2$Count[4] / total_girls * 100,
  data2$Count[5] / total_girls * 100,
  data2$Count[6] / total_girls * 100
)
data2$Niveau <- factor(data2$Niveau, levels = c("Faible", "Moyen", "Élevé"))

custom_colors2 <- c("Faible" = "violet", 
                    "Moyen" = "lightblue", 
                    "Élevé" = "mediumpurple")

ggplot(data2, aes(x = "", y = Percentage, fill = Niveau)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar(theta = "y") +
  facet_wrap(~Sexe) +
  scale_fill_manual(values = custom_colors2,
                    labels = c("Faible", "Moyen", "Élevé")) +
  labs(
    title = expression(bold("Qualité des relations sociales")),
    subtitle = "Catégories de qualité des relations sociales par fréquence (Faible, Moyen, Élevé)",
    caption = "Note :\n- Garçons : Faible = 13%, Moyen = 46%, Élevé = 41%\n- Filles : Faible = 9%, Moyen = 62%, Élevé = 28%",
    fill = "Niveau"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5),
    plot.caption = element_text(size = 9.5, hjust = 0, face = "italic", margin = margin(t = 10)),
    strip.text = element_text(size = 12),
    legend.position = "right",
    legend.text = element_text(size = 10)
  )

ggplot(H5.2_visual_percent, aes(x = Sex, y = Percent, fill = Response)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Non" = "lightblue", "Oui" = "violet")) +
  labs(
    title = "Il y a au moins un(e) élève dans ma classe dont j'ai peur?",
    subtitle = "p = 0.001 | Cramér's V = 0.25",
    x = "",
    y = "Pourcentage des réponses",
    fill = "Réponse"
  ) +
  theme_minimal()

# Create the raw data
H3_1 <- data.frame(
  Sex = c("Un garçon", "Un garçon", "Une fille", "Une fille"),
  Response = c("Non", "Oui", "Non", "Oui"),
  Count = c(25, 49, 24, 116)
)
H3
H3_1
# Calculate percentages
H3_1_visual <- H3_1 |>
  dplyr::group_by(Sex) |>
  dplyr::mutate(Percent = Count / sum(Count) * 100)

ggplot(H3_1_visual, aes(x = Sex, y = Percent, fill = Response)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Non" = "lightblue", "Oui" = "violet")) +
  labs(
    title = "As-tu un adulte de confiance au collège en cas de problème personnel ou scolaire?",
    subtitle = "p = 0.009 | V de Cramér = 0.188",
    x = "",
    y = "Pourcentage des réponses",
    fill = "Réponse"
  ) +
  theme_minimal()


