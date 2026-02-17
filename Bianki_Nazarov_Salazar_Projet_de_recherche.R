#methodes quanti project
install.packages("questionr")
library("questionr")
install.packages("dplyr")
library("dplyr")
install.packages("readxl")
library("readxl")
install.packages('ggplot2')
library('ggplot2')
a<-read_excel("/Users/vasily/Desktop/R/Methodes_quanti/Données/extraction_donnees.xlsx")
base_complete<-merge(x=a,
                     y=b,
                     by.x="Coll1",
                     by.y="Libelle_etab",
                     all.x=T)
tab<-table(a$Soc1,a$Traj1)
cprop(tab)
rprop(tab)
lprop(tab)
iorder(a$Traj1)
## Reordering a$Traj1
a$Traj1 <- factor(a$Traj1,
  levels = c(
    "Moins de 5 minutes", "Entre 5 et 15 minutes", "Entre 15 et 30 minutes",
    "Plus de 30 minutes"))

chisq.test(tab) #p value is calculated, showing the probability of being false about nulle hypothese
#the table should be 5 cellules 

#test cramer
tab<-table(a$Log2, a$Log3)
cramer.v(tab)#to see in the presentation

b<-a%>%
  select(Sex,Num6,Num7,Num8,Inc4,Inc5,Inc5_1,Inc5_2,Inc5_3,Inc5_4,Inc5_5,Inc5_6,Inc5_7, Inc1_1, Inc1_2, Inc1_3, Inc1_4,Inc2_1,Inc2_2,Inc2_3,Inc2_4,Soc3_1,Soc3_2,Soc3_3,Soc3_4,Soc3_5,Soc3_6,Soc3_7,Soc3_8,Soc3_9,Soc3_10,Soc3_11,Soc3_12,Soc3_13,Soc3_14,Ami5)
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
  select(-Soc3_avg) #you can remove an object by doing that
b <- b %>%
  select(-Soc3_3,-Soc3_7,-Soc3_14,-Soc3_9,-Soc3_11,-Soc3_12,-Soc3_13)
b <- b %>%
  mutate(Soc3_avg = rowMeans(select(., starts_with("Soc3_")), na.rm = TRUE))
b <- b %>%
  mutate(Soc3_avg_centered = Soc3_avg - median(Soc3_avg, na.rm = TRUE))
irec(b$Soc3_2)

## Recoding b$Soc3_2 into b$Soc3_2_rec
b$Soc3_2_rec <- as.character(b$Soc3_2)
b$Soc3_2_rec[b$Soc3_2 == "-2"] <- "2"
b$Soc3_2_rec[b$Soc3_2 == "-1"] <- "1"
b$Soc3_2_rec[b$Soc3_2 == "1"] <- "-1"
b$Soc3_2_rec[b$Soc3_2 == "2"] <- "-2"
irec(b$Soc3_10)


## Recoding b$Soc3_10 into b$Soc3_10_rec
b$Soc3_10_rec <- as.character(b$Soc3_10)
b$Soc3_10_rec[b$Soc3_10 == "-2"] <- "2"
b$Soc3_10_rec[b$Soc3_10 == "-1"] <- "1"
b$Soc3_10_rec[b$Soc3_10 == "1"] <- "-1"
b$Soc3_10_rec[b$Soc3_10 == "2"] <- "-2"

irec(b$Soc3_2)
## Recoding b$Soc3_2 into b$Soc3_2_rec
b$Soc3_2_rec <- b$Soc3_2
b$Soc3_2_rec[b$Soc3_2 == "-2"] <- "2"
b$Soc3_2_rec[b$Soc3_2 == "-1"] <- "1"
b$Soc3_2_rec[b$Soc3_2 == "1"] <- "-1"
b$Soc3_2_rec[b$Soc3_2 == "2"] <- "-2"
b <- b %>%
  select(-Soc3_2,-Soc3_10)
irec(b$Soc3_10_rec)
## Recoding b$Soc3_10_rec into b$Soc3_10
b$Soc3_10 <- b$Soc3_10_rec


b$Soc3_2 <- b$Soc3_2_rec
b$Soc3_2 <- as.numeric(b$Soc3_2_rec)
b <- b %>%
  mutate(Soc3_8 = as.numeric(Soc3_8))
b <- b %>%
  select(-Soc3_10_rec,-Soc3_2_rec)
H1.1<-table(b$Sex,b$Num6)
H1.2<-table(b$Sex,b$Num7)
H2<-table(b$Sex,b$Inc1_sum)
H2
H3<-table(a$Sex,a$Adu_sum)
H1
lprop(H1.1)
summary(H1.1)
lprop(H1.2)
chisq.test(H1.1)
chisq.test(H1.2)
cramer.v(H1.1)
cramer.v(H1.2)


#the chisq test has 4 etapes 
#etap 1 - measuring significance p
chisq.test(H1.1)
#etap 2 - creating contingency and independance table. Independance table is used to see what result is expected with nulle hypothesis
H1.2_result<-chisq.test(H1.2)
H1.2_result$expected
#(effectif observé-effectif theorique)square/effectif theorique
((13-32.45)*(13-32.45)/32.45)+((36-16.55)*(36-16.55)/16.55)+((87-67.55)*(87-67.55)/67.55)+((15-34.45)*(15-34.45)/34.45) #51.0977
#etap 3 - degres de liberte
#has to be calculated like that: (Nombre de lignes-1)*(Nombre de colonnes-1)
(2-1)*(2-1) #=1
#etape 4 - checking if we're rejecting the nulle hypothesis
#for that etape, we've got Khi2=51.097 ddl=1 p=0.001
#checking with the table if we're rejecting the nulle hypothesis


#Test du Cramer

H4.1<-table(H4.1$Num7,H4.1$Soc3_avg_centered_rec)
H4.1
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
  breaks = c(-1.5, -1, -0.5, 0, 0.5, 1)
)cramer.v(H1.1) #relation tres forte

H4
cramer.v(H3)
chisq.test(H3)

H4.1 <- b %>%
  select(Num7, Soc3_avg_centered) %>%
  filter(Num7 %in% c("Oui", "Non"))
icut(H4.1$Soc3_avg_centered)
## Cutting H4.1$Soc3_avg_centered into H4.1$Soc3_avg_centered_rec
H4.1$Soc3_avg_centered_rec <- cut(H4.1$Soc3_avg_centered,
  include.lowest = TRUE,
  right = FALSE,
  dig.lab = 4,
  breaks = c(-1.5, -1.34203296703297, -1.30357142857143, 0.1875, 0.616071428571429)
)
H4.1_tab<-table(H4.1$Num7,H4.1$Soc3_avg_centered_rec)
cramer.v(H4.1_tab)
chisq.test(H4.1_tab)
b$Soc3_avg_grouped <- cut(b$Soc3_avg,
                          breaks = c(-Inf, -0.5, 0.5, Inf),
                          labels = c("Faible", "Moyen", "Élevé"),
                          include.lowest = TRUE)
H4.2<-table(b$Inc1_sum,b$Soc3_avg_grouped)
H4.2
cramer.v(H4.2)
chisq.test(H4.2)


H5.2<-table(b$Sex, b$Inc5)
H5.2
cramer.v(H5.2)
chisq.test(H5.2)
H5.3 <- b %>%
  select(Sex, Inc5_1, Inc5_2, Inc5_3, Inc5_4, Inc5_5, Inc5_6, Inc5_7)
H5.3 <- H5.3 %>%
  select(-Inc5_7)
table(H5.3$Sex,H5.3$Inc5_1_rec)
#Salle de classe 

library(dplyr)

# Assuming b is your data frame and variables are all character ("Oui"/"Non")
table_summary <- H5.3 %>%
  select(Sex, Inc5_1_rec, Inc5_2_rec, Inc5_3_rec, Inc5_4_rec, Inc5_5_rec, Inc5_6_rec, Inc5_7_rec) %>%
  mutate(across(starts_with("Inc5_"), ~ . == "Oui")) %>%   # Convert to logical: TRUE if "Oui"
  group_by(Sex) %>%
  summarise(across(everything(), sum, na.rm = TRUE)) 

df <- data.frame(
  Sexe = c("Un garçon", "Une fille"),
  Inc5_1 = c(115, 126),
  Inc5_2 = c(115, 110),
  Inc5_3 = c(115, 91),
  Inc5_4 = c(115, 99),
  Inc5_5 = c(115, 97),
  Inc5_6 = c(122, 135),
  Inc5_7 = c(115, 107)
)

# Define divisors per row
divisors <- c(133, 149)

# Load dplyr
library(dplyr)

# Apply row-wise division
df_scaled <- df %>%
  mutate(across(starts_with("Inc5"), ~ . / divisors[row_number()]))

df_scaled <- df_scaled %>%
  mutate(Inc5_7 = as.numeric(Inc5_7))
df_scaled <- df_scaled %>%
  select(-Sexe)
chisq.test(df_scaled)
cramer.v(df_scaled)
df_scaled <- df_scaled[, -1]
chisq.test(H4.1_tab)
df_scaled$Sexe <- df$Sexe

install.packages("ggplot2")
H1.1
library(ggplot2)
H3_visual <- data.frame(
  Sex = rep(c("Un garçon", "Une fille"), each = 2),
  Response = rep(c("Non", "Oui"), 2),
  Count = c(25, 49, 24, 116)
)

# Calculate percentages
H3_visual_percent <- H3_visual %>%
  group_by(Sex) %>%
  mutate(Percent = Count / sum(Count) * 100)

# Plot
ggplot(H3_visual_percent, aes(x = Response, y = Percent, fill = Sex)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c("Un garçon" = "lightblue", "Une fille" = "violet")) +
  labs(
    title = "As-tu un adulte de confiance au collège en cas de problème personnel ou scolaire?",
    subtitle = paste0("p = 0.009 | Cramér's V = 0.188"),
    x = "",
    y = "Pourcentage des réponses",
    fill = "Sexe"
  ) +
  theme_minimal()+
  theme(
    plot.title = element_text(size = 12)) 


H3_visual <- data.frame(
  Sex = rep(c("Un garçon", "Une fille"), each = 2),
  Category = rep(c("0", "2"), 2),
  Count = c(25, 49, 24, 116)  # Counts for Un garçon and Une fille
)

# Calculate percentages by dividing each count by the total for that sex and multiplying by 100
H5.1 <- data.frame(
  Sex = c("Un garçon", "Une fille"),
  Non = c(131, 108),
  Oui = c(2, 41)
)

# Convert counts to percentages row-wise
H5.1_percent <- H5.1
H5.1_percent[, 2:3] <- H5.1_percent[, 2:3] / rowSums(H5.1[, 2:3]) * 100
H5.1_long <- pivot_longer(H5.1_percent, cols = Non:Oui, names_to = "Response", values_to = "Percent")
p_value <- 0.001
cramer_v <- 0.36

# Plot
install.packages("gplots")
library(gplots)
install.packages("knitr")
library(knitr)
install.packages("kableExtra")
library(kableExtra)

kable(tab1, caption = "Contingency Table: Sexe vs Inc5_1_rec")
library(kableExtra)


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
  H5.2
  library(ggplot2)
  library(dplyr)
  
  # Updated data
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
   library(reshape2)
   
   library(ggplot2)
   library(tidyr)
   
   # Convert to long format
   library(ggplot2)
   install.packages("tidyr")
   library(tidyr)
   library(dplyr)
   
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
H4.2   
H2
table(b$Soc3_avg_grouped)
icut(b$Soc3_avg)
H1
H1.1
table(a$Num6, a$Sex)
H1.2
H2
H3
H5.2
H8
H5.1_vis
cramer.v(H5.1_vis)
H5.3 <- H5.3[, -1]

df_scaled
chisq.test(H5.3)
irec(H5.3)
## Recoding H5.3$Inc5_1_rec
H5.3$Inc5_7_rec[H5.3$Inc5_7_rec == "Non"] <- "0"
H5.3$Inc5_7_rec[H5.3$Inc5_7_rec == "Oui"] <- "1"
H5.3$Inc5_7_rec <- as.numeric(H5.3$Inc5_7_rec)table1<-(a$Sex$a$Inc5_7)
H5.3[] <- lapply(df, function(x) as.numeric(as.character(x)))
H5.3 <- a %>%
  select(Sex, Inc5_1, Inc5_2, Inc5_3, Inc5_4, Inc5_5, Inc5_6, Inc5_7)
H5.3
df <- df[, -1]
df
install.packages("questionr")
library(questionr)
cramer.v(df_scaled)
chisq.test(df_scaled)
chisq.test(table_summary)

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

H5.3
H4.1_tab
H8<-table(b$Sex, b$Soc3_avg_grouped)
cramer.v(H8)
kable(H8, caption = "Qualité des relations sociales") %>%
  kable_styling(full_width = FALSE, position = "center", bootstrap_options = c("striped", "hover"))
H8
cramer.v(H8)
chisq.test(H8)
#0.02
#16.5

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
H8

H3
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
b$Soc3_1
table(b$Soc3_1)

