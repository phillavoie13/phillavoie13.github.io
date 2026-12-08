
# Projet de session - POL-6078
# Philippe Lavoie
# Nettoyage des donnees

# 1. Chargement du package

library(dplyr)

# 2. Importation des donnees brutes

petitions_brutes <- read.csv(
  "data/petitions_brutes.csv",
  fileEncoding = "UTF-8",
  na.strings = c("", "NA")
)

# 3. Selection et transformation des variables

petitions <- petitions_brutes |>
  filter(attributes.state == "closed") |>
  distinct(id, .keep_all = TRUE) |>
  transmute(
    id = id,
    titre = attributes.action,
    signatures = attributes.signature_count,
    statut = attributes.state,
    date_creation = as.Date(attributes.created_at),
    date_ouverture = as.Date(attributes.opened_at),
    date_fermeture = as.Date(attributes.closed_at),
    date_debat = as.Date(attributes.debate.debated_on),
    debat = if_else(is.na(date_debat), 0L, 1L),
    reponse_gouvernementale = if_else(
      is.na(attributes.government_response_at),
      0L, 1L
    ),
    seuil_100000 = if_else(
      signatures >= 100000, 1L, 0L
    ),
    categorie_signatures = cut(
      signatures,
      breaks = c(-Inf, 999, 9999, 99999, Inf),
      labels = c(
        "Moins de 1 000",
        "1 000 a 9 999",
        "10 000 a 99 999",
        "100 000 et plus"
      )
    )
  )

# 4. Verification des donnees

dim(petitions)

summary(petitions$signatures)

table(petitions$debat)

table(petitions$categorie_signatures, petitions$debat)

# 5. Sauvegarde de la base nettoyee

saveRDS(
  petitions,
  "data/petitions_nettoyees.rds"
)

write.csv(
  petitions,
  "data/petitions_nettoyees.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("Nettoyage termine.\n")
cat("Nombre de petitions :", nrow(petitions), "\n")



