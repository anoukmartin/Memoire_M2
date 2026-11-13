
###############################################################################
# ARRANGEMENTS AVEC LE LOGEMENT
# Statut d'occupation et répartition de la titularité au sein des couples
###############################################################################


# =============================================================================
# 1. CHARGEMENT DES DONNÉES
# =============================================================================

indiv <- readRDS("Data_output/data_recode/indiv_in_menagesAge.Rds")
menages <- readRDS("Data_output/data_recode/menages_ageminmax.Rds")
conso <- readRDS("Data_output/conso.Rds")


# =============================================================================
# 2. ANALYSE DE LA TITULARITÉ DU LOGEMENT À L'ÉCHELLE INDIVIDUELLE
# =============================================================================

# 2.1. Rattachement du statut d'occupation du ménage aux individus

indiv <- indiv |>
  left_join(
    menages |> select(IDENT_MEN, STALOG),
    by = "IDENT_MEN"
  )


# 2.2. Description croisée du statut d'occupation et de la titularité

# Effectifs bruts
table(indiv$STALOG, indiv$IPROPLOC)

# Répartition pondérée selon la composition du ménage
indiv |>
  as_survey_design(weights = PONDIND, ids = PONDMEN) |>
  tbl_svysummary(
    include = c(STALOG, IPROPLOC),
    by = MOCO_DET_ADU_SEXE
  )


# 2.3. Construction d'une variable combinant statut d'occupation
#      et position individuelle dans la titularité

indiv <- indiv |>
  mutate(
    ARRANGEMENT_LOGEMENT = case_when(
      
      # Accession à la propriété
      STALOG == "Accédant à la propriété" & IPROPLOC == 1 ~
        "Accédant titulaire",
      STALOG == "Accédant à la propriété" & IPROPLOC == 2 ~
        "Accédant non titulaire",
      
      # Propriété
      STALOG == "Propriétaire ou copropriétaire" & IPROPLOC == 1 ~
        "Propriétaire titulaire",
      STALOG == "Propriétaire ou copropriétaire" & IPROPLOC == 2 ~
        "Propriétaire non titulaire",
      
      # Location
      STALOG == "Locataire" & IPROPLOC == 1 ~
        "Locataire titulaire",
      STALOG == "Locataire" & IPROPLOC == 2 ~
        "Locataire non titulaire",
      
      # Autres situations
      STALOG == "Autre" ~ "Autre situation",
      
      TRUE ~ NA_character_
    )
  )


# 2.4. Description de la variable individuelle

indiv |>
  as_survey_design(weights = PONDIND, ids = PONDMEN) |>
  tbl_svysummary(
    include = c(STALOG, IPROPLOC, ARRANGEMENT_LOGEMENT),
    by = MOCO_DET_ADU_SEXE
  )



# =============================================================================
# 3. IDENTIFICATION DES TITULAIRES AU SEIN DES COUPLES
# =============================================================================

# 3.1. Repérage des titulaires masculins et féminins dans chaque ménage
#
# Restriction aux individus adultes appartenant à un couple de sexes
# différents. IPROPLOC == 1 indique que l'individu est titulaire
# du bail ou du titre de propriété.

titularite_logement <- indiv |>
  filter(ENFANT == "2") |>
  filter(COUPLE_SEXE == "Couple de sexes différents") |>
  group_by(IDENT_MEN) |>
  summarise(
    TITULAIRE_H = any(SEXE == 1 & IPROPLOC == 1, na.rm = TRUE),
    TITULAIRE_F = any(SEXE == 2 & IPROPLOC == 1, na.rm = TRUE),
    .groups = "drop"
  )


# =============================================================================
# 4. CONSTRUCTION DES VARIABLES D'ARRANGEMENT AU NIVEAU MÉNAGE
# =============================================================================

# 4.1. Première variable : répartition de la titularité entre les partenaires
#
# Cette variable distingue les situations selon que le titre de propriété
# ou le bail est détenu par l'homme, la femme, les deux ou aucun des deux.

menages <- menages |>
  left_join(titularite_logement, by = "IDENT_MEN") |>
  mutate(
    ARRANGEMENT_LOGEMENT = case_when(
      
      STALOG == "Autre" ~ "Autre situation",
      
      TITULAIRE_H & TITULAIRE_F ~ "Co-titulaires",
      
      TITULAIRE_H & !TITULAIRE_F ~ "Homme seul titulaire",
      
      !TITULAIRE_H & TITULAIRE_F ~ "Femme seule titulaire",
      
      !TITULAIRE_H & !TITULAIRE_F ~ "Aucun titulaire",
      
      TRUE ~ NA_character_
    )
  )


# Distribution de la variable
freq(menages$ARRANGEMENT_LOGEMENT)


# 4.2. Deuxième variable : croisement du statut d'occupation
#      et de la répartition de la titularité
#
# Cette variable permet de distinguer les arrangements selon le type
# de logement occupé : accession, propriété ou location.

menages <- menages |>
  mutate(
    ARRANGEMENT_LOGEMENT2 = case_when(
      
      # Accession à la propriété
      STALOG == "Accédant à la propriété" &
        TITULAIRE_H & TITULAIRE_F ~ "Co-accédants",
      
      STALOG == "Accédant à la propriété" &
        TITULAIRE_H & !TITULAIRE_F ~ "Homme seul accédant",
      
      STALOG == "Accédant à la propriété" &
        !TITULAIRE_H & TITULAIRE_F ~ "Femme seule accédante",
      
      
      # Propriété
      STALOG == "Propriétaire ou copropriétaire" &
        TITULAIRE_H & TITULAIRE_F ~ "Co-propriétaires",
      
      STALOG == "Propriétaire ou copropriétaire" &
        TITULAIRE_H & !TITULAIRE_F ~ "Homme seul propriétaire",
      
      STALOG == "Propriétaire ou copropriétaire" &
        !TITULAIRE_H & TITULAIRE_F ~ "Femme seule propriétaire",
      
      
      # Location
      STALOG == "Locataire" &
        TITULAIRE_H & TITULAIRE_F ~ "Co-titulaires du bail locatif",
      
      STALOG == "Locataire" &
        TITULAIRE_H & !TITULAIRE_F ~
        "Homme seul titulaire du bail locatif",
      
      STALOG == "Locataire" &
        !TITULAIRE_H & TITULAIRE_F ~
        "Femme seule titulaire du bail locatif",
      
      
      # Autres situations et cas non classés
      TRUE ~ "Autres situations"
    )
  )


# Distribution de la variable
freq(menages$ARRANGEMENT_LOGEMENT2)



# =============================================================================
# 5. INTÉGRATION DES DÉPENSES DE LOGEMENT
# =============================================================================

# 5.1. Agrégation des postes de dépenses C04 à l'échelle du ménage
#
# Les postes C04 sont additionnés pour construire une dépense totale
# de logement hors remboursement de crédit, selon le périmètre retenu
# dans la nomenclature de l'enquête.

depenses_logements <- conso |>
  select(IDENT_MEN, starts_with("C04")) |>
  mutate(
    DEPENSES_LOGEMENT = rowSums(
      select(., starts_with("C04")),
      na.rm = TRUE
    )
  ) |>
  select(IDENT_MEN, DEPENSES_LOGEMENT)


# 5.2. Vérification de la distribution des dépenses

summary(depenses_logements$DEPENSES_LOGEMENT)


# 5.3. Rattachement des dépenses aux ménages

menages <- menages |>
  left_join(depenses_logements, by = "IDENT_MEN")



# =============================================================================
# 6. ANALYSES DESCRIPTIVES DES ARRANGEMENTS DE LOGEMENT
# =============================================================================

# 6.1. Description des arrangements et des dépenses selon la composition
#      familiale des couples de sexes différents
#
# Exclusion des ménages complexes et des catégories "chacun..."
# pour se concentrer sur les configurations familiales retenues.

menages |>
  filter(COUPLE_SEXE == "Couple de sexes différents") |>
  filter(TDM8_SEXE != "Autre ménage (complexe)") |>
  filter(!str_detect(TDM8_SEXE, "chacun")) |>
  mutate(
    TDM8_SEXE = droplevels(TDM8_SEXE)
  ) |>
  as_survey_design(weights = PONDMEN) |>
  tbl_svysummary(
    include = c(ARRANGEMENT_LOGEMENT2, DEPENSES_LOGEMENT),
    by = TDM8_SEXE
  ) |>
  add_overall(last = TRUE)

menages$ARRANGEMENT_LOGEMENT <- menages$ARRANGEMENT_LOGEMENT |>
  fct_relevel(
    "Femme seule titulaire", "Co-titulaires", "Homme seul titulaire",
    "Aucun titulaire", "Autre situation"
  )

# =============================================================================
# 7. VISUALISATION DE LA RÉPARTITION DE LA TITULARITÉ
# =============================================================================

# 7.1. Préparation des données graphiques
#
# Restriction aux couples de sexes différents.
# Exclusion des ménages complexes, des situations "chacun..." et
# des ménages relevant d'un autre statut d'occupation.

data_graph <- menages |>
  filter(COUPLE_SEXE == "Couple de sexes différents") |>
  filter(TDM8_SEXE != "Autre ménage (complexe)") |>
  filter(STALOG != "Autre") |>
  filter(!str_detect(TDM8_SEXE, "chacun")) |>
  mutate(
    TDM8_SEXE = droplevels(TDM8_SEXE),
    STALOG = str_glue("Ménage {str_to_lower(STALOG)}")
  )


# 7.2. Graphique : répartition des arrangements de titularité
#      selon la composition familiale et le statut d'occupation
#
# Les barres représentent des proportions pondérées à 100 %.
# La pondération utilisée est celle du ménage (PONDMEN).
# 7.1. Préparation des données graphiques

data_graph <- menages |>
  filter(COUPLE_SEXE == "Couple de sexes différents") |>
  filter(TDM8_SEXE != "Autre ménage (complexe)") |>
  filter(STALOG != "Autre") |>
  filter(!str_detect(TDM8_SEXE, "chacun")) |>
  filter(!is.na(ARRANGEMENT_LOGEMENT)) |>
  mutate(
    TDM8_SEXE = droplevels(TDM8_SEXE),
    STALOG = str_glue("Ménage {str_to_lower(STALOG)}")
  )


# 7.2. Calcul des proportions pondérées

data_graph_prop <- data_graph |>
  group_by(STALOG, TDM8_SEXE, ARRANGEMENT_LOGEMENT) |>
  summarise(
    POIDS = sum(PONDMEN, na.rm = TRUE),
    .groups = "drop"
  ) |>
  group_by(STALOG, TDM8_SEXE) |>
  mutate(
    PROP = POIDS / sum(POIDS)
  ) |>
  ungroup()


# 7.3. Graphique

ggplot(
  data_graph_prop,
  aes(
    x = TDM8_SEXE,
    y = POIDS,
    fill = ARRANGEMENT_LOGEMENT
  )
) +
  geom_col(
    position = "fill",
    color = "grey20"
  ) +
  geom_text(
    aes(
      y = PROP,
      label = scales::percent(PROP, accuracy = 1)
    ),
    position = position_stack(vjust = 0.5),
    size = 3
  ) +
  coord_flip() +
  facet_wrap(~STALOG) +
  scale_fill_grey() +
  scale_x_discrete(
    labels = \(x) stringr::str_wrap(x, width = 25)
  ) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    x = NULL,
    y = "Part des ménages",
    fill = "Titulaire(s) du bail\nou titre de propriété"
  ) +
  theme_tufte() +
  theme(
    legend.position = "bottom"
  )



#### statut d'occuaptaion 

ggplot(
  data_graph,
  aes(
    x = TDM8_SEXE,
    fill = STALOG,
    weight = PONDMEN
  )
) +
  geom_bar(
    position = "fill",
    color = "grey20"
  ) +
  coord_flip() +
  scale_fill_grey() +
  scale_x_discrete(
    labels = \(x) stringr::str_wrap(x, width = 25)
  ) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    x = NULL,
    y = "Part des ménages",
    fill = "Statut d'occupation"
  ) +
  theme_tufte() +
  theme(
    legend.position = "bottom"
  )

#### ARRANGEMENTS
menages$ETAT
ggplot(
  data_graph,
  aes(
    x = TDM8_SEXE,
    fill = ARRANGEMENT_LOGEMENT2,
    weight = PONDMEN
  )
) +
  geom_bar(
    position = "fill",
    color = "grey20"
  ) +
  coord_flip() +
  #scale_fill_grey() +
  scale_x_discrete(
    labels = \(x) stringr::str_wrap(x, width = 25)
  ) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    x = NULL,
    y = "Part des ménages",
    fill = "Statut d'occupation"
  ) +
  theme_tufte() +
  theme(
    legend.position = "bottom"
  )

