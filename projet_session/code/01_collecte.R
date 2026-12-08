
# Projet de session - POL-6078
# Philippe Lavoie
# Collecte des pétitions électroniques britanniques

# 1. Chargement des packages

library(jsonlite)
library(dplyr)

# 2. Création du dossier de sauvegarde

dir.create("data", showWarnings = FALSE)

# 3. Adresse de départ

url <- "https://petition.parliament.uk/petitions.json"

# 4. Préparation de la collecte

liste_petitions <- list()
page <- 1

# 5. Collecte automatisée

while (!is.null(url)) {

  resultat <- fromJSON(url, flatten = TRUE)

  liste_petitions[[page]] <- resultat$data

  cat("Page", page, "collectée\n")

  # Sauvegarde intermédiaire toutes les 25 pages

  if (page %% 25 == 0) {
    saveRDS(
      liste_petitions,
      "data/collecte_intermediaire.rds"
    )
  }

  url <- resultat$links[["next"]]

  page <- page + 1

  Sys.sleep(1)
}

# 6. Fusion des données

petitions_brutes <- bind_rows(liste_petitions)

# 7. Sauvegarde de la base complète

saveRDS(
  petitions_brutes,
  "data/petitions_brutes.rds"
)

# 8. Affichage des résultats

cat("Nombre de pétitions :", nrow(petitions_brutes), "\n")
cat("Nombre de variables :", ncol(petitions_brutes), "\n")


nrow(petitions_brutes)
ncol(petitions_brutes)
table(petitions_brutes$attributes.state)
file.exists("data/petitions_brutes.rds")
sum(duplicated(petitions_brutes$id))


# Importation de la base sauvegardee

petitions_brutes <- readRDS("data/petitions_brutes.rds")

# Nombre de petitions et de variables

dim(petitions_brutes)

# Repartition selon le statut

table(petitions_brutes$attributes.state)

# Nombre de doublons

sum(duplicated(petitions_brutes$id))

# Periode couverte par les donnees

range(petitions_brutes$attributes.created_at, na.rm = TRUE)

# Distribution du nombre de signatures

summary(petitions_brutes$attributes.signature_count)

# Nombre de petitions ayant fait l'objet d'un debat

sum(!is.na(petitions_brutes$attributes.debate.debated_on))


write.csv(
  petitions_brutes[, c(
    "id",
    "attributes.action",
    "attributes.state",
    "attributes.signature_count",
    "attributes.created_at",
    "attributes.opened_at",
    "attributes.closed_at",
    "attributes.closing_date",
    "attributes.government_response_at",
    "attributes.debate_threshold_reached_at",
    "attributes.debate_scheduled_on",
    "attributes.debate.debated_on"
  )],
  "data/petitions_brutes.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)