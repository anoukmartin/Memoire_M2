
###############################################################################
# ARRANGEMENTS LÉGAUX
# État matrimonial des conjoints et configurations matrimoniales des couples
###############################################################################


# =============================================================================
# 1. CHARGEMENT DES DONNÉES
# =============================================================================

menages <- readRDS("Data_output/data_recode/menages_ageminmax.Rds")


# =============================================================================
# 2. DESCRIPTION DE L'ÉTAT MATRIMONIAL DES CONJOINTS
# =============================================================================

# 2.1. Distribution des états matrimoniaux des femmes et des hommes

freq(menages$ETAMATRI_F)
freq(menages$ETAMATRI_H)
freq(menages$PACS_F)
freq(menages$PACS_H)

menages <- menages |>
  mutate(
    STATUT_MATRI_F = case_when(
      ETAMATRI_F == "Marié-e" ~ "Marié-e",
      PACS_F == "1" ~ "Pacsé-e",
      TRUE ~ as.character(ETAMATRI_F)
    ),
    STATUT_MATRI_H = case_when(
      ETAMATRI_H == "Marié-e" ~ "Marié-e",
      PACS_H == "1" ~ "Pacsé-e",
      TRUE ~ as.character(ETAMATRI_H)
    )
  )

menages <- menages |>
  mutate(
    across(
      c(ETAMATRI_F, ETAMATRI_H, PACS_H, PACS_F, TDM8_SEXE),
      \(x) enc2utf8(as.character(x))
    )
  )

# 2.2. Description croisée selon la composition familiale

menages |>
  filter(COUPLE_SEXE == "Couple de sexes différents") |>
  filter(TDM8_SEXE != "Autre ménage (complexe)") |>
  filter(!str_detect(TDM8_SEXE, "chacun")) |>
  as_survey_design(weights = PONDMEN) |>
  tbl_svysummary(
    include = c(STATUT_MATRI_F, STATUT_MATRI_H, ETAMATRI_F, ETAMATRI_H, PACS_F, PACS_H),
    by = TDM8_SEXE
  ) |>
  add_overall(last = TRUE)


# =============================================================================
# 3. CONSTRUCTION DES ARRANGEMENTS MATRIMONIAUX
# =============================================================================

# 3.1. Croisement de l'état matrimonial des deux conjoints
#
# Chaque arrangement correspond à une combinaison de l'état matrimonial
# de la femme et de celui de l'homme.

menages <- menages |>
  mutate(
    ARRANGEMENT_MATRIMONIAL = case_when(
      !is.na(STATUT_MATRI_F) & !is.na(STATUT_MATRI_H) ~
        str_c("F-", STATUT_MATRI_F, " / H-", STATUT_MATRI_H),
      TRUE ~ NA_character_
    )
  )

# menages <- menages |>
#   #filter(COUPLE_SEXE == "Couple de sexes différents") |>
#   mutate(
#     ARRANGEMENT_MATRIMONIAL2 = case_when(
#       
#       STATUT_MATRI_F == "Célibataire" &
#         STATUT_MATRI_H == "Célibataire" ~
#         "Deux célibataires",
#       
#       ETAMATRI_F == "Marié-e" &
#         ETAMATRI_H == "Marié-e" ~
#         "Deux conjoints mariés",
#       
#       ETAMATRI_F %in% c("Divorcé-e", "Veuf-ve") &
#         ETAMATRI_H %in% c("Divorcé-e", "Veuf-ve") ~
#         "Deux conjoints précédemment mariés",
#       
#       (ETAMATRI_F == "Célibataire" &
#          ETAMATRI_H %in% c("Divorcé-e", "Veuf-ve")) |
#         (ETAMATRI_H == "Célibataire" &
#            ETAMATRI_F %in% c("Divorcé-e", "Veuf-ve")) ~
#         "Célibataire et conjoint précédemment marié",
#       
#       !is.na(ETAMATRI_F) & !is.na(ETAMATRI_H) ~
#         "Autres configurations matrimoniales",
#       
#       TRUE ~ NA_character_
#     )
#   )
# 
# 
# menages <- menages |>
#   mutate(
#     ARRANGEMENT_MATRIMONIAL2 = case_when(
#       
#       ETAMATRI_F == "Célibataire" &
#         ETAMATRI_H == "Célibataire" ~
#         "Deux célibataires",
#       
#       ETAMATRI_F == "Marié-e" &
#         ETAMATRI_H == "Marié-e" ~
#         "Deux conjoints mariés",
#       
#       ETAMATRI_F %in% c("Divorcé-e", "Veuf-ve") &
#         ETAMATRI_H %in% c("Divorcé-e", "Veuf-ve") ~
#         "Deux conjoints précédemment mariés",
#       
#       (ETAMATRI_F == "Célibataire" &
#          ETAMATRI_H %in% c("Divorcé-e", "Veuf-ve")) |
#         (ETAMATRI_H == "Célibataire" &
#            ETAMATRI_F %in% c("Divorcé-e", "Veuf-ve")) ~
#         "Célibataire et conjoint précédemment marié",
#       
#       !is.na(ETAMATRI_F) & !is.na(ETAMATRI_H) ~
#         "Autres configurations matrimoniales",
#       
#       TRUE ~ NA_character_
#     )
#   )


menages <- menages |>
  mutate(
    ARRANGEMENT_MATRIMONIAL3 = case_when(
      STATUT_MATRI_F == "Marié-e" &
        STATUT_MATRI_H == "Marié-e" ~
        "Marié-e-s",
      STATUT_MATRI_F == "Pacsé-e" &
        STATUT_MATRI_H == "Pacsé-e" ~
        "Pacsé-e-s",
      !is.na(STATUT_MATRI_F) & !is.na(STATUT_MATRI_H) ~
        "Sans union légale") %>%
      fct_relevel("Sans union légale", "Pacsé-e-s", "Marié-e-s"))
      
      

# 3.2. Distribution des arrangements matrimoniaux

freq(menages$ARRANGEMENT_MATRIMONIAL)
freq(menages$ARRANGEMENT_MATRIMONIAL2)
freq(menages$ARRANGEMENT_MATRIMONIAL3)

# =============================================================================
# 4. ANALYSES DESCRIPTIVES DES ARRANGEMENTS MATRIMONIAUX
# =============================================================================

# 4.1. Distribution des arrangements selon la composition familiale

menages |>
  #filter(COUPLE_SEXE == "Couple de sexes différents") |>
  filter(TDM8_SEXE != "Autre ménage (complexe)") |>
  #filter(!str_detect(TDM8_SEXE, "chacun")) |>
  filter(!is.na(ARRANGEMENT_MATRIMONIAL)) |>
  as_survey_design(weights = PONDMEN) |>
  tbl_svysummary(
    include = c(ARRANGEMENT_MATRIMONIAL, ARRANGEMENT_MATRIMONIAL2, ARRANGEMENT_MATRIMONIAL3),
    by = TDM8_SEXE
  ) |>
  add_overall(last = TRUE)



# =============================================================================
# 5. VISUALISATION DES ARRANGEMENTS MATRIMONIAUX
# =============================================================================

# 5.1. Préparation des données graphiques

data_graph_matri <- menages |>
  #filter(COUPLE_SEXE == "Couple de sexes différents") |>
  filter(TDM8_SEXE != "Autre ménage (complexe)") |>
  filter(!str_detect(TDM8_SEXE, "chacun")) |>
  filter(!is.na(ARRANGEMENT_MATRIMONIAL3)) 
nrow(data_graph_matri)
# 5.2. Calcul des proportions pondérées

data_graph_matri_prop <- data_graph_matri |>
  group_by(TDM8_SEXE, ARRANGEMENT_MATRIMONIAL3) |>
  summarise(
    POIDS = sum(PONDMEN, na.rm = TRUE),
    .groups = "drop"
  ) |>
  group_by(TDM8_SEXE) |>
  mutate(
    PROP = POIDS / sum(POIDS)
  ) |>
  ungroup()


# 5.3. Graphique : répartition des arrangements matrimoniaux
#      selon la composition familiale

ggplot(
  data_graph_matri,
  aes(
    x = TDM8,
    fill = ARRANGEMENT_MATRIMONIAL3,
    by = TDM8,
    weight = PONDMEN
  )
) +
  geom_bar(
    position = "fill",
    color = "grey20"
  ) +
  geom_text(
    stat = "prop", 
    position = position_fill(.5),
    aes(label = after_stat(scales::percent(prop, accuracy = 1))),
    size = 2.5) +
  
  coord_flip() +
  scale_x_discrete(
    labels = \(x) stringr::str_wrap(x, width = 25)
  ) +
  scale_fill_grey(
    start = 0.4,
    labels = \(x) stringr::str_wrap(x, width = 20)
  ) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    x = NULL,
    y = "Part des ménages",
    fill = "Statut matrimonial"
  ) +
  theme_tufte() +
  theme(
    legend.position = "bottom"
  )
