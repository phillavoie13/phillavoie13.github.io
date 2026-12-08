
# Projet de session - POL-6078
# Philippe Lavoie
# Analyse statistique des petitions britanniques

library(dplyr)

# 1. Importation des donnees nettoyees

petitions <- readRDS("data/petitions_nettoyees.rds")

# 2. Statistiques descriptives

statistiques <- petitions |>
  summarise(
    nombre_petitions = n(),
    minimum = min(signatures),
    maximum = max(signatures),
    moyenne = mean(signatures),
    mediane = median(signatures),
    ecart_type = sd(signatures),
    nombre_debats = sum(debat),
    taux_debat = mean(debat) * 100
  )

print(statistiques, width = Inf)

# 3. Analyse comparative par categorie

resultats_categories <- petitions |>
  group_by(categorie_signatures) |>
  summarise(
    nombre_petitions = n(),
    nombre_debats = sum(debat),
    taux_debat = mean(debat) * 100,
    .groups = "drop"
  )

print(resultats_categories, width = Inf)

# 4. Comparaison selon le seuil institutionnel

resultats_seuil <- petitions |>
  group_by(seuil_100000) |>
  summarise(
    nombre_petitions = n(),
    nombre_debats = sum(debat),
    taux_debat = mean(debat) * 100,
    .groups = "drop"
  )

print(resultats_seuil, width = Inf)

# 5. Tableau de contingence

tableau <- table(
  petitions$seuil_100000,
  petitions$debat
)

print(tableau)

# 6. Test exact de Fisher

test_fisher <- fisher.test(tableau)

print(test_fisher)

# 7. Regression logistique

modele <- glm(
  debat ~ log10(signatures),
  data = petitions,
  family = binomial(link = "logit")
)

print(summary(modele))

# 8. Sauvegarde des resultats

write.csv(
  statistiques,
  "data/statistiques_descriptives.csv",
  row.names = FALSE
)

write.csv(
  resultats_categories,
  "data/resultats_categories.csv",
  row.names = FALSE
)

write.csv(
  resultats_seuil,
  "data/resultats_seuil.csv",
  row.names = FALSE
)

saveRDS(modele, "data/modele_logistique.rds")

cat("Analyse statistique terminee.\n")
