
#Ensemble des démarches pour simplifier mes données (fait dans ma console et recopier ici pour la transparence)

# 1. Importation des données

revenus <- read.csv2(
  "data/revenus_2021.csv",
  skip = 15,
  nrows = 4,
  header = FALSE,
  fileEncoding = "UTF-8"
)

# 2. Renommer les colonnes

colnames(revenus) <- c(
  "type_revenu",
  "total_non_immigrants",
  "hommes_non_immigrants",
  "femmes_non_immigrantes",
  "total_immigrants",
  "hommes_immigrants",
  "femmes_immigrantes"
)

# 3. Nettoyage des données

revenus$type_revenu <- c(
  "Revenu total",
  "Revenu d'emploi",
  "Salaires, traitements et commissions",
  "Revenu de travail autonome"
)

revenus[2:7] <- lapply(
  revenus[2:7],
  function(x) as.numeric(gsub("[^0-9]", "", x))
)

# 4. Sélection du revenu d'emploi

revenu_emploi <- subset(
  revenus,
  type_revenu == "Revenu d'emploi"
)

# 5. Calcul des écarts en dollars

ecart_immigrants <- revenu_emploi$hommes_immigrants -
  revenu_emploi$femmes_immigrantes

ecart_non_immigrants <- revenu_emploi$hommes_non_immigrants -
  revenu_emploi$femmes_non_immigrantes

# 6. Calcul des écarts en pourcentage

pourcentage_immigrants <-
  (ecart_immigrants / revenu_emploi$hommes_immigrants) * 100

pourcentage_non_immigrants <-
  (ecart_non_immigrants / revenu_emploi$hommes_non_immigrants) * 100

round(pourcentage_immigrants, 2)
round(pourcentage_non_immigrants, 2)

# 7. Chargement du package

library(ggplot2)

# 8. Assignation des données pour les graphiques

donnees_graphique <- data.frame(
  statut = c(
    "Immigrants", "Immigrants",
    "Non-immigrants", "Non-immigrants"
  ),
  genre = c(
    "Hommes+", "Femmes+",
    "Hommes+", "Femmes+"
  ),
  revenu = c(
    revenu_emploi$hommes_immigrants,
    revenu_emploi$femmes_immigrantes,
    revenu_emploi$hommes_non_immigrants,
    revenu_emploi$femmes_non_immigrantes
  )
)

# Graphique 1 : comparaison générale entre immigrants et non-immigrants selon le revenu


# Graphique 1 : comparaison général entre immigrants et non-immigrants selon le revenu 

graphique1 <- ggplot(
  donnees_graphique,
  aes(x = statut, y = revenu, fill = genre)
) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_text(
    aes(label = paste(revenu, "$")),
    position = position_dodge(0.8),
    vjust = -0.5
  ) +
  scale_fill_manual(values = c(
    "Hommes+" = "#497CA5",
    "Femmes+" = "#CE8FA5"
  )) +
  scale_y_continuous(limits = c(0, 50000)) +
  labs(
    title = "Revenu d'emploi médian selon le genre",
    subtitle = "Comparaison selon le statut d'immigrant au Canada, 2020",
    x = "Statut d'immigrant",
    y = "Revenu d'emploi médian ($)",
    fill = "Genre",
    caption = "Source : Statistique Canada, Recensement de 2021"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(graphique1)

# Graphique 2 : Comparaison entre les femmes immigrantes et les hommes immigrants

graphique2 <- ggplot(
  subset(donnees_graphique, statut == "Immigrants"),
  aes(x = genre, y = revenu, fill = genre)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste(revenu, "$")),
    vjust = -0.5
  ) +
  scale_fill_manual(values = c(
    "Hommes+" = "#497CA5",
    "Femmes+" = "#CE8FA5"
  )) +
  scale_x_discrete(limits = c("Hommes+", "Femmes+")) +
  scale_y_continuous(limits = c(0, 50000)) +
  labs(
    title = "Revenu d'emploi médian des personnes immigrantes",
    x = "Genre",
    y = "Revenu d'emploi médian ($)",
    caption = "Source : Statistique Canada, Recensement de 2021"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(graphique2)

# Graphique 3 : seulement les personnes non-immigrantes 
graphique3 <- ggplot(
  subset(donnees_graphique, statut == "Non-immigrants"),
  aes(x = genre, y = revenu, fill = genre)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste(revenu, "$")),
    vjust = -0.5
  ) +
  scale_fill_manual(values = c(
    "Hommes+" = "#497CA5",
    "Femmes+" = "#CE8FA5"
  )) +
  scale_x_discrete(limits = c("Hommes+", "Femmes+")) +
  scale_y_continuous(limits = c(0, 50000)) +
  labs(
    title = "Revenu d'emploi médian des personnes non immigrantes",
    x = "Genre",
    y = "Revenu d'emploi médian ($)",
    caption = "Source : Statistique Canada, Recensement de 2021"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(graphique3)

# Enregistrement des graphiques 
ggsave(
  "images/comparaison_revenus.png",
  plot = graphique1,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "images/revenus_immigrants.png",
  plot = graphique2,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "images/revenus_non_immigrants.png",
  plot = graphique3,
  width = 10,
  height = 6,
  dpi = 300
)


# Graphique 4 : Dernier ajout : comparaison des écarts de revenu en pourcentage

donnees_ecarts <- data.frame(
  statut = c("Immigrants", "Non-immigrants"),
  ecart = c(
    pourcentage_immigrants,
    pourcentage_non_immigrants
  )
)
graphique4 <- ggplot(
  donnees_ecarts,
  aes(x = statut, y = ecart, fill = statut)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste(round(ecart, 2), "%")),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(values = c(
    "Immigrants" = "#477F83",
    "Non-immigrants" = "#A4BFC0"
  )) +
  scale_y_continuous(
    limits = c(0, 35),
    breaks = seq(0, 35, 5)
  ) +
  labs(
    title = "Écart de revenu d'emploi médian\nentre les hommes et les femmes",
    subtitle = "Selon le statut d'immigrant au Canada, 2020",
    x = "Statut d'immigrant",
    y = "Écart de revenu (%)",
    caption = "Source : Statistique Canada, Recensement de 2021"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      hjust = 0.5, size = 14, face = "bold"
    ),
    plot.subtitle = element_text(
      hjust = 0.5, size = 11
    )
  )

print(graphique4)

ggsave(
  "images/ecart_revenus4.png",
  plot = graphique4,
  width = 10,
  height = 6,
  dpi = 300
) 


