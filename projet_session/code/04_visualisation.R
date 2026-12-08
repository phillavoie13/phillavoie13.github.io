
# Projet de session - POL-6078
# Philippe Lavoie
# Visualisation des données

library(dplyr)
library(ggplot2)
library(scales)

# Importation des données

petitions <- readRDS("data/petitions_nettoyees.rds")

dir.create("images", showWarnings = FALSE)

# Palette de couleurs

bleu_fonce <- "#245D7A"
bleu_moyen <- "#397FA3"
bleu_pale <- "#A8CFE0"

# Format français des nombres

nombre_fr <- label_number(
  big.mark = " ",
  decimal.mark = ","
)

pourcentage_fr <- label_percent(
  accuracy = 1,
  decimal.mark = ",",
  suffix = " %"
)

# Graduations logarithmiques

graduations <- 10^(1:7)

# Source commune

source_graphique <- paste0(
  "Source : Parlement britannique, données collectées le 7 décembre 2026.\n",
  "Échantillon : ", nombre_fr(nrow(petitions)),
  " pétitions fermées."
)

# Correction des catégories

petitions$categorie_signatures <- factor(
  petitions$categorie_signatures,
  levels = c(
    "Moins de 1 000",
    "1 000 a 9 999",
    "10 000 a 99 999",
    "100 000 et plus"
  ),
  labels = c(
    "Moins de 1 000",
    "1 000 à 9 999",
    "10 000 à 99 999",
    "100 000 et plus"
  )
)

# Thème graphique commun

theme_projet <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      colour = bleu_fonce,
      size = 17
    ),
    plot.subtitle = element_text(
      colour = "grey35",
      size = 11,
      margin = margin(b = 12)
    ),
    plot.caption = element_text(
      colour = "grey40",
      hjust = 0,
      size = 9,
      margin = margin(t = 15)
    ),
    axis.title = element_text(size = 11),
    axis.text = element_text(
      size = 10,
      colour = "grey25"
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(15, 20, 15, 15)
  )

# Graphique 1 : distribution des signatures

graphique1 <- ggplot(
  petitions,
  aes(x = signatures)
) +
  geom_histogram(
    bins = 40,
    fill = bleu_moyen,
    colour = "white"
  ) +
  geom_vline(
    xintercept = 100000,
    colour = bleu_fonce,
    linetype = "dashed",
    linewidth = 1
  ) +
  annotate(
    "text",
    x = 100000,
    y = Inf,
    label = "Seuil de 100 000",
    hjust = -0.1,
    vjust = 1.5,
    colour = bleu_fonce,
    size = 3.5
  ) +
  scale_x_log10(
    breaks = graduations,
    labels = nombre_fr
  ) +
  scale_y_continuous(
    labels = nombre_fr
  ) +
  labs(
    title = "Distribution du nombre de signatures",
    subtitle = "Une mobilisation citoyenne fortement asymétrique",
    x = "Nombre de signatures (échelle logarithmique)",
    y = "Nombre de pétitions",
    caption = source_graphique
  ) +
  theme_projet

ggsave(
  "images/graphique1_distribution.png",
  graphique1,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Graphique 2 : taux de débat par catégorie

categories <- petitions |>
  group_by(categorie_signatures) |>
  summarise(
    nombre = n(),
    nombre_debats = sum(debat),
    taux = mean(debat),
    .groups = "drop"
  ) |>
  mutate(
    etiquette = paste0(
      percent(
        taux,
        accuracy = 0.01,
        decimal.mark = ",",
        suffix = " %"
      ),
      "\n",
      nombre_fr(nombre_debats),
      " / ",
      nombre_fr(nombre)
    )
  )

graphique2 <- ggplot(
  categories,
  aes(
    x = categorie_signatures,
    y = taux,
    fill = categorie_signatures
  )
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = etiquette),
    vjust = -0.4,
    size = 3.8,
    fontface = "bold",
    colour = bleu_fonce
  ) +
  scale_fill_manual(
    values = c(
      bleu_pale,
      bleu_pale,
      bleu_pale,
      bleu_fonce
    )
  ) +
  scale_y_continuous(
    labels = pourcentage_fr,
    breaks = seq(0, 1, 0.25),
    limits = c(0, 1.12)
  ) +
  labs(
    title = "Taux de débat selon le nombre de signatures",
    subtitle = "Une forte association autour du seuil institutionnel",
    x = "Catégorie de signatures",
    y = "Proportion de pétitions débattues",
    caption = source_graphique
  ) +
  theme_projet +
  theme(legend.position = "none")

ggsave(
  "images/graphique2_categories.png",
  graphique2,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Graphique 3 : comparaison des distributions

n_non <- sum(petitions$debat == 0)
n_oui <- sum(petitions$debat == 1)

graphique3 <- ggplot(
  petitions,
  aes(
    x = factor(debat),
    y = signatures,
    fill = factor(debat)
  )
) +
  geom_boxplot(
    width = 0.45,
    alpha = 0.85,
    outlier.alpha = 0.25,
    outlier.size = 1.5,
    linewidth = 0.7
  ) +
  geom_hline(
    yintercept = 100000,
    colour = bleu_fonce,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  annotate(
    "text",
    x = 1.5,
    y = 100000,
    label = "Seuil de 100 000 signatures",
    vjust = -0.8,
    colour = bleu_fonce,
    size = 3.5
  ) +
  scale_y_log10(
    breaks = graduations,
    labels = nombre_fr
  ) +
  scale_x_discrete(
    labels = c(
      paste0(
        "Non débattues\n(n = ",
        nombre_fr(n_non), ")"
      ),
      paste0(
        "Débattues\n(n = ",
        nombre_fr(n_oui), ")"
      )
    )
  ) +
  scale_fill_manual(
    values = c(bleu_pale, bleu_fonce)
  ) +
  labs(
    title = "Signatures et débat parlementaire",
    subtitle = "Comparaison des distributions selon la tenue d'un débat",
    x = NULL,
    y = "Nombre de signatures (échelle logarithmique)",
    caption = source_graphique
  ) +
  theme_projet +
  theme(legend.position = "none")

ggsave(
  "images/graphique3_boxplot.png",
  graphique3,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Graphique 4 : seuil institutionnel

seuil <- petitions |>
  group_by(seuil_100000) |>
  summarise(
    nombre = n(),
    nombre_debats = sum(debat),
    taux = mean(debat),
    .groups = "drop"
  ) |>
  mutate(
    etiquette = paste0(
      percent(
        taux,
        accuracy = 0.001,
        decimal.mark = ",",
        suffix = " %"
      ),
      "\n",
      nombre_fr(nombre_debats),
      " / ",
      nombre_fr(nombre)
    )
  )

graphique4 <- ggplot(
  seuil,
  aes(
    x = factor(seuil_100000),
    y = taux,
    fill = factor(seuil_100000)
  )
) +
  geom_col(width = 0.55) +
  geom_text(
    aes(label = etiquette),
    vjust = -0.4,
    size = 4.5,
    fontface = "bold",
    colour = bleu_fonce
  ) +
  scale_x_discrete(
    labels = c(
      "Moins de 100 000 signatures",
      "100 000 signatures et plus"
    )
  ) +
  scale_y_continuous(
    labels = pourcentage_fr,
    breaks = seq(0, 1, 0.25),
    limits = c(0, 1.12)
  ) +
  scale_fill_manual(
    values = c(bleu_pale, bleu_fonce)
  ) +
  labs(
    title = "Le seuil institutionnel de 100 000 signatures",
    subtitle = "Une forte différence dans l'accès au débat parlementaire",
    x = NULL,
    y = "Proportion de pétitions débattues",
    caption = source_graphique
  ) +
  theme_projet +
  theme(legend.position = "none")

ggsave(
  "images/graphique4_seuil.png",
  graphique4,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Affichage des graphiques

print(graphique1)
print(graphique2)
print(graphique3)
print(graphique4)

cat("Les quatre graphiques ont été sauvegardés.\n")

# Creation de la vignette du projet

file.copy(
  "images/graphique4_seuil.png",
  "projet.png",
  overwrite = TRUE
)