################################################################################.
# PART DES DÉPENSES INDIVIDUELLES DE VÊTEMENTS DES ENFANTS
# DANS LES DÉPENSES DE VÊTEMENTS DU MÉNAGE
################################################################################.

# Objectif :
# Étudier les variations de la part des dépenses de vêtements attribuable à
# chaque enfant dans les dépenses totales de vêtements de son ménage.
#
# PART_VETEMENTS = dépenses individuelles de vêtements / dépenses de vêtements
#                  de l'ensemble du ménage * 100
#
# L'unité d'observation des régressions est l'enfant. Les erreurs-types des
# modèles sans effets fixes sont clusterisées au niveau du ménage (IDENT_MEN).
#
# Attention : le dénominateur est calculé à partir des dépenses renseignées
# pour l'ensemble des individus du ménage, et pas seulement pour les enfants.


# Packages utilisés dans le script
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)
library(ggplot2)
library(srvyr)
library(fixest)
library(gtsummary)
library(flextable)
library(officer)
library(labelled)
library(glue)

# Les fonctions pad_2digits(), freq(), freq.na() et rec_TYPOLOG()
# sont supposées être définies/chargées dans l'environnement de travail.


################################################################################.
# 1. Chargement et préparation des données de dépenses ----
################################################################################.

# Données individuelles
indiv <- readRDS("Data_output/data_recode/indiv_in_menagesAge.Rds")

# Dépenses individuelles
dep_ind <- readRDS("Data_output/DepIndiv.Rds") |>
  pad_2digits("NOI")

# Vérification de la couverture des individus dans le fichier de dépenses
freq(dep_ind$NOI)

# Rattachement des dépenses de vêtements aux individus
indiv <- indiv |>
  left_join(
    dep_ind |>
      select(IDENT_MEN, NOI, VAG, MVETEMENTS_D),
    by = c("IDENT_MEN", "NOI")
  )

# Distribution et valeurs manquantes des dépenses individuelles
summary(indiv$MVETEMENTS_D)
freq.na(indiv$MVETEMENTS_D)

# Valeur extrême repérée dans l'exploration initiale.
# À conserver uniquement si son caractère aberrant a bien été vérifié.

# indiv <- indiv |>
#   mutate(
#     MVETEMENTS_D = na_if(MVETEMENTS_D, 17520)
#   )

# Dépenses totales de vêtements du ménage.
# Si toutes les dépenses individuelles sont manquantes, le total reste NA :
# on évite ainsi de traiter un ménage sans information comme un ménage
# n'ayant aucune dépense de vêtements.

depenses_vetements_menages <- indiv |>
  group_by(IDENT_MEN) |>
  summarise(
    MVETEMENTS_D_MENAGE = if (sum(!is.na(MVETEMENTS_D)) >= n() / 2) {
      sum(MVETEMENTS_D, na.rm = TRUE)
    } else {
      NA_real_
    },
    NPERS_2 = n(), 
    .groups = "drop"
  )


# Calcul de la part individuelle dans les dépenses de vêtements du ménage.
# La part est non définie si le total du ménage est nul ou manquant.
indiv <- indiv |>
  left_join(depenses_vetements_menages, by = "IDENT_MEN") |>
  mutate(
    PART_VETEMENTS = if_else(
      !is.na(MVETEMENTS_D) &
        !is.na(MVETEMENTS_D_MENAGE) &
        MVETEMENTS_D_MENAGE > 0,
      100 * (MVETEMENTS_D/MVETEMENTS_D_MENAGE),
      NA_real_
    )
  )

summary(indiv$MVETEMENTS_D_MENAGE)
summary(indiv$PART_VETEMENTS)
freq.na(indiv$PART_VETEMENTS)
freq(indiv$NPERS_2)

# Vérification : pour les ménages dont les parts sont calculables,
# la somme des parts individuelles doit être égale à 100 %.
verification_parts <- indiv |>
  group_by(IDENT_MEN) |>
  summarise(
    somme_parts = sum(PART_VETEMENTS),
    n_parts = sum(!is.na(PART_VETEMENTS)),
    NPERS_2 = n(),
    .groups = "drop"
  )

summary(verification_parts$somme_parts)
freq(verification_parts$somme_parts)
freq(verification_parts$NPERS_2)

################################################################################.
# 2. Constitution de la population étudiée ----
################################################################################.

# Informations sur les ménages : revenus et composition
menages <- readRDS("Data_output/data_recode/menages_ageminmax.Rds")

indiv <- indiv |>
  left_join(
    menages |>
      select(
        IDENT_MEN,
        REVTOT,
        REVDISP,
        COEFFUC,
        #NPERS,
        NENFANTS_MENAGE = NENFANTS,
        NENFANTS_OLP_MENAGE = NENFANTS_OLP,
        NENFANTS_OLI_MENAGE = NENFANTS_OLI
      ),
    by = "IDENT_MEN"
  )

################################################################################..
######################   I. ENFANTS  ###########################################
################################################################################..

# Restriction aux enfants
enfants <- indiv |>
  filter(ENFANT == "1")

# Exploration de la population et de la variable dépendante
summary(enfants$AGE)
summary(enfants$PART_VETEMENTS)
boxplot(enfants$PART_VETEMENTS)

freq.na(enfants$PART_VETEMENTS)
freq(enfants$PART_VETEMENTS == 0)
freq(enfants$PART_VETEMENTS == 100)

# La part est comprise entre 0 et 100.
# Une part nulle correspond à un enfant sans dépense de vêtements déclarée,
# dans un ménage où des dépenses de vêtements ont été enregistrées.
ggplot(enfants, aes(x = PART_VETEMENTS)) +
  geom_histogram(binwidth = 1, boundary = 0, color = "grey30", fill = "grey") +
  labs(
    x = "Part des dépenses de vêtements de l'enfant dans celles du ménage (%)",
    y = "Nombre d'enfants"
  ) +
  theme_tufte()



################################################################################.
# 3. Préparation des variables explicatives ----
################################################################################.

# Restriction aux ménages relevant du champ de l'analyse et aux observations
# pour lesquelles la part individuelle peut être calculée.
data <- enfants |>
  filter(
    TAF != "Autre ménage (complexe)"
    #!is.na(PART_VETEMENTS)
  ) |>
  rec_TYPOLOG() |>
  mutate(
    # Mise à l'échelle des variables monétaires : unité de 1 200 euros
    NIVIE = NIVIE / 1200,
    n_REVENUS_indiv_H = n_REVENUS_indiv_H / 1200,
    n_REVENUS_indiv_PERE = n_REVENUS_indiv_PERE / 1200,
    n_REVENUS_indiv_MERE = n_REVENUS_indiv_MERE / 1200,
    n_REVENUS_indiv_BEAUPARENT = n_REVENUS_indiv_BEAUPARENT / 1200,
    REVDISP = REVDISP / 1200,
    ANNEE_BDF = as.factor(ANNEE_BDF),
    
    SEXE = case_when(
      SEXE == "1" ~ "Masculin",
      SEXE == "2" ~ "Féminin",
      TRUE ~ as.character(SEXE)
    )
  ) |>
  mutate(
    # Modalités de référence
    n_FractionClasse = fct_relevel(
      n_FractionClasse,
      "Classes moyennes salariées : biactives et propriétaires (24%) [C3]"
    ),
    
    TDM8_SEXE = fct_relevel(
      TDM8_SEXE,
      "Couple avec uniquement enfant(s) du couple"
    ) |> droplevels(),
    
    TDM8 = fct_relevel(
      TDM8,
      "Couple avec uniquement enfant(s) du couple"
    ) |> droplevels(),
    
    TAF = fct_relevel(
      TAF,
      "Famille traditionnelle"
    ) |> droplevels(),
    
    # Distinguer les enfants issus d'une union antérieure selon la présence
    # ou non d'enfants communs dans la famille recomposée.
    MOCO_DET2 = case_when(
      MOCO_DET == "Enfant d’un seul des adultes de la famille recomposée" &
        TAF == "Famille recomposée (sans enfant du couple)" ~
        "Enfant d’un seul des adultes de la famille recomposée sans enfants communs",
      
      MOCO_DET == "Enfant d’un seul des adultes de la famille recomposée" &
        TAF == "Famille recomposée (avec enfant(s) du couple)" ~
        "Enfant d’un seul des adultes de la famille recomposée avec enfants communs",
      
      TRUE ~ as.character(MOCO_DET)
    ),
    
    MOCO_DET2 = fct_relevel(
      factor(MOCO_DET2),
      "Enfant d’une famille traditionnelle"
    ) |> droplevels(),
    
    MOCO_DET_SEXE2 = case_when(
      MOCO_DET_SEXE == "Enfant du père de famille recomposée" &
        TAF == "Famille recomposée (sans enfant du couple)" ~
        "Enfant du père de famille recomposée sans enfants communs",
      
      MOCO_DET_SEXE == "Enfant de la mère de famille recomposée" &
        TAF == "Famille recomposée (sans enfant du couple)" ~
        "Enfant de la mère de famille recomposée sans enfants communs",
      
      MOCO_DET_SEXE == "Enfant du père de famille recomposée" &
        TAF == "Famille recomposée (avec enfant(s) du couple)" ~
        "Enfant du père de famille recomposée avec enfants communs",
      
      MOCO_DET_SEXE == "Enfant de la mère de famille recomposée" &
        TAF == "Famille recomposée (avec enfant(s) du couple)" ~
        "Enfant de la mère de famille recomposée avec enfants communs",
      
      TRUE ~ as.character(MOCO_DET_SEXE)
    ),
    
    MOCO_DET_SEXE2 = fct_relevel(
      factor(MOCO_DET_SEXE2),
      "Enfant d’une famille traditionnelle"
    ) |> droplevels(),
    
    MOCO_DET_SEXE = fct_relevel(
      MOCO_DET_SEXE,
      "Enfant d’une famille traditionnelle"
    ) |> droplevels(),
    
    MOCO_DET = fct_relevel(
      MOCO_DET,
      "Enfant d’une famille traditionnelle"
    ) |> droplevels()
  ) |>
  mutate(
    # Classes d'âge
    AGE_categories = case_when(
      AGE < 3  ~ "Nourrisson/bambin [0;3[",
      AGE < 7  ~ "Jeune enfant [3;7[",
      AGE < 11 ~ "Enfant [7;11[",
      AGE < 15 ~ "Jeune adolescent [11;15[",
      AGE < 18 ~ "Adolescent [15;18[",
      AGE < 25 ~ "Jeune adulte [18;25[",
      TRUE     ~ "Adulte [+25]"
    ),
    
    AGE_categories = factor(
      AGE_categories,
      levels = c(
        "Nourrisson/bambin [0;3[",
        "Jeune enfant [3;7[",
        "Enfant [7;11[",
        "Jeune adolescent [11;15[",
        "Adolescent [15;18[",
        "Jeune adulte [18;25[",
        "Adulte [+25]"
      )
    ) |>
      relevel(ref = "Enfant [7;11["),
    
    POSITION_FRATERIE = relevel(
      as.factor(POSITION_FRATERIE),
      ref = "Aîné-e"
    ),
    
    TYPOLOG = relevel(
      as.factor(TYPOLOG),
      ref = "Toute l'année ou presque"
    ), 
    DOLOG = case_when(
      DOLOG == 100 ~ "Plein temps", 
      DOLOG == 50 ~ "Mi-temps",
      !is.na(DOLOG) ~ "Majorité du temps"
    ) %>%
      fct_relevel("Plein temps", "Majorité du temps", "Mi-temps")
  )

# Vérifications de l'échantillon d'analyse
nrow(data)
summary(data$PART_VETEMENTS)
summary(data$NIVIE)
freq(data$TAF)
freq(data$MOCO_DET)
freq(data$VAG)
freq(data$DOLOG)

################################################################################.
# 4. Description de la part des dépenses selon les caractéristiques de l'enfant et du ménage ----
################################################################################.

# Libellés des variables
var_label(data$PART_VETEMENTS) <- "Part des dépenses de vêtements de l'enfant dans celles du ménage (%)"
var_label(data$NIVIE) <- "Niveau de vie mensuel (en centaine d'euros)"
var_label(data$REVDISP) <- "Revenu disponible mensuel (en centaine d'euros)"
var_label(data$n_FractionClasse) <- "Position sociale du ménage"
var_label(data$MOCO_DET) <- "Position de l'enfant dans la configuration familiale"
var_label(data$MOCO_DET2) <- "Position de l'enfant dans la configuration familiale"
var_label(data$ANNEE_BDF) <- "Année d'enquête"
var_label(data$POSITION_FRATERIE) <- "Place dans l'adelphie (au sein du logement)"
var_label(data$SEXE) <- "Sexe"
var_label(data$RANG_ENFANT_SEXE) <- "Rang dans l'adelphie de même sexe (au sein du logement)"
var_label(data$AGE_categories) <- "Âge"
var_label(data$TYPOLOG) <- "Temporalité de présence"
var_label(data$NENFANTS_OLP_MENAGE) <- "Nombre d'enfant vivant principalement dans le logement"
var_label(data$DOLOG) <- "Présence dans le logement"
var_label(data$NPERS_2) <- "Nombre d'individus dans le logement"

data <- data |>
  mutate(
    NENFANTS_OLI_MENAGE = factor(
      NENFANTS_OLI_MENAGE.x > 0,
      levels = c(FALSE, TRUE),
      labels = c("Non", "Oui")
    ),
    NENFANTS_HORSDOM2 = factor(
      NENFANTS_HORSDOM > 0,
      levels = c(FALSE, TRUE),
      labels = c("Non", "Oui")
    )
  )

var_label(data$NENFANTS_OLI_MENAGE) <- 
  "Existence d'enfants vivant par intermittence dans le logement"

var_label(data$NENFANTS_HORSDOM2) <- 
  "Existence d'enfants vivant hors du logement"

# Plan de sondage pour les statistiques descriptives.
# Les ménages constituent les grappes ; PONDIND est le poids individuel.
design <- data |>
  as_survey_design(
    ids = IDENT_MEN,
    weights = PONDIND
  )

# Moyennes et intervalles de confiance par position familiale et classe sociale
tableau <- design |>
  group_by(MOCO_DET, n_FractionClasse) |>
  summarise(
    part_moyenne = survey_mean(
      PART_VETEMENTS,
      vartype = "ci",
      na.rm = TRUE
    )
  ) |>
  as_tibble()

# Marges par position familiale
marges_moco <- design |>
  group_by(MOCO_DET) |>
  summarise(
    part_moyenne = survey_mean(
      PART_VETEMENTS,
      vartype = "ci",
      na.rm = TRUE
    )
  ) |>
  mutate(n_FractionClasse = "Ensemble")

# Marges par classe sociale
marges_FracClass <- design |>
  group_by(n_FractionClasse) |>
  summarise(
    part_moyenne = survey_mean(
      PART_VETEMENTS,
      vartype = "ci",
      na.rm = TRUE
    )
  ) |>
  mutate(MOCO_DET = "Ensemble")

# Moyenne générale
marges_tous <- design |>
  summarise(
    part_moyenne = survey_mean(
      PART_VETEMENTS,
      vartype = "ci",
      na.rm = TRUE
    )
  ) |>
  mutate(
    MOCO_DET = "Ensemble",
    n_FractionClasse = "Ensemble"
  )

tableau <- bind_rows(
  tableau,
  marges_moco,
  marges_FracClass,
  marges_tous
) |>
  mutate(
    across(
      c(part_moyenne, part_moyenne_low, part_moyenne_upp),
      ~ round(.x, 1)
    ),
    moyenne = str_glue(
      "{part_moyenne} \n[{part_moyenne_low} – {part_moyenne_upp}]"
    )
  )

# Tableau croisé : position sociale du ménage en ligne,
# position de l'enfant dans la configuration familiale en colonne.
tableau_large <- tableau |>
  pivot_wider(
    id_cols = n_FractionClasse,
    names_from = MOCO_DET,
    values_from = moyenne
  )

tab <- flextable(tableau_large) |>
  set_header_labels(
    n_FractionClasse = "Position sociale du ménage"
  ) |>
  add_header_row(
    values = c("", "Position de l'enfant dans le ménage"),
    colwidths = c(1, ncol(tableau_large) - 1)
  ) |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  align(align = "center", part = "all", j = 2:ncol(tableau_large)) |>
  autofit() |>
  width(j = 1, width = 2)

tab

# Graphique des parts moyennes et de leurs intervalles de confiance
ggplot(
  tableau |> filter(MOCO_DET != "Ensemble", n_FractionClasse != "Ensemble"),
  aes(
    x = n_FractionClasse,
    y = part_moyenne,
    fill = MOCO_DET
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7, 
  ) +
  geom_errorbar(
    aes(
      ymin = part_moyenne_low,
      ymax = part_moyenne_upp
    ),
    position = position_dodge(width = 0.8),
    width = 0.2
  ) +
  labs(
    x = "Position sociale du ménage",
    y = "Part moyenne des dépenses de vêtements de l'enfant\ndans les dépenses totales d'habillement du ménage (%)",
    fill = "Position de\nl'enfant dans le\nménage"
  ) +
  scale_x_discrete(
    labels = \(x) stringr::str_wrap(x, width = 25)
  ) +
  scale_fill_grey(
    labels = \(x) stringr::str_wrap(x, width = 25)
  ) +
  coord_flip() +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    text = element_text(family = "Garamond"), 
    legend.position = "bottom"
  )


################################################################################.
# 5. Modèle principal : part individuelle dans les dépenses du ménage ----
################################################################################.

# La variable dépendante est une part en pourcentage (bornée entre 0 et 100).
# Le modèle est une régression linéaire pondérée par PONDIND.
# Les erreurs-types sont clusterisées par ménage (IDENT_MEN).
# Aucun effet fixe de ménage n'est introduit dans ce modèle.

# Préparation de la variable de vague
data <- data |>
  mutate(VAG = str_glue("V{VAG}") |> as.character())

var_label(data$VAG) <- "Vague"

# Modèle principal
modele <- feols(
  PART_VETEMENTS ~
    REVDISP +
    n_FractionClasse +
    #NPERS_2 +
    NENFANTS_OLP_MENAGE +
    NENFANTS_OLI_MENAGE +
    NENFANTS_HORSDOM2 +
    POSITION_FRATERIE +
    SEXE +
    RANG_ENFANT_SEXE +
    AGE_categories +
    DOLOG + 
    MOCO_DET2 +
    ANNEE_BDF +
    VAG:ANNEE_BDF,
  weights = ~PONDIND,
  cluster = ~IDENT_MEN,
  data = data
)

summary(modele)

# Mise en forme du tableau de régression
reg <- tbl_regression(
  modele,
  intercept = T,
  conf.int = FALSE
) |>
  add_glance_source_note() |>
  bold_p(t = 0.05) |>
  as_flex_table() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()

reg


################################################################################.
# 6. Analyses complémentaires au sein des familles recomposées ----
################################################################################.

# Ces modèles exploitent les différences de position familiale entre enfants
# d'un même ménage. Ils conservent donc un effet fixe de ménage.
# Les erreurs-types sont également clusterisées au niveau du ménage.

# Enfants appartenant à une famille recomposée
data_recomp <- data |>
  filter(str_detect(as.character(MOCO_DET), "recomposée")) |>
  mutate(
    MOCO_DET = relevel(
      droplevels(as.factor(MOCO_DET)),
      ref = "Enfant du couple dans une famille recomposée"
    )
  )

freq(data_recomp$MOCO_DET_SEXE2)
freq(data_recomp$MOCO_DET)
freq(data_recomp$DOLOG)

# Restriction aux ménages dans lesquels coexistent au moins deux positions
# familiales distinctes parmi les enfants observés.
data_recomp2 <- data_recomp |>
  group_by(IDENT_MEN) |>
  filter(n_distinct(MOCO_DET, na.rm = TRUE) > 1) 
  # mutate(
  #   MOCO_DET_SEXE2 = as.character(MOCO_DET_SEXE2) |>
  #     str_remove_all(" de la famille recomposée") |>
  #     str_remove_all(" dans une famille recomposée") |>
  #     as.factor() |>
  #     relevel(ref = "Enfant du couple")
  # ) |>
  # ungroup()

freq(data_recomp2$MOCO_DET)
var_label(data_recomp2$MOCO_DET) <- "Position dans la famille"

summary(data_recomp2$MVETEMENTS_D)
hist(data_recomp2$MVETEMENTS_D, breaks = 100)
boxplot(data_recomp2$MVETEMENTS_D)
hist(log(data_recomp$MVETEMENTS_D+1))
boxplot(log(data_recomp$MVETEMENTS_D+1))

# Modèle à effets fixes de ménage :
# comparaison des enfants d'un même ménage selon leur position familiale.
modele_recomp <- feols(
  log(MVETEMENTS_D +1)~
    SEXE +
    AGE_categories +
    POSITION_FRATERIE +
    RANG_ENFANT_SEXE +
    DOLOG +
    MOCO_DET|
    IDENT_MEN,
  weights = ~PONDIND,
  cluster = ~IDENT_MEN,
  data = data_recomp2
)

modele_recomp <- feols(
  log(MVETEMENTS_D +1)~
    SEXE +
    AGE_categories +
    POSITION_FRATERIE +
    RANG_ENFANT_SEXE +
    DOLOG +
    MOCO_DET|
    IDENT_MEN,
  weights = ~PONDIND,
  cluster = ~IDENT_MEN,
  data = data_recomp2
)

summary(modele_recomp)

reg_recomp <- tbl_regression(
  modele_recomp,
  conf.int = FALSE
) |>
  bold_p(t = 0.10) |>
  bold_labels() |>
  add_glance_source_note() |>
  as_flex_table() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()

reg_recomp


################################################################################.
# 7. Comparaison : enfants hors familles recomposées ----
################################################################################.

# Pour comparaison, sélection des ménages comprenant plusieurs enfants
# observés, mais au sein desquels la position familiale est identique.
data_not_recomp <- data |>
  group_by(IDENT_MEN) |>
  filter(n() > 1) |>
  filter(n_distinct(MOCO_DET, na.rm = TRUE) == 1) |>
  ungroup()

freq(data_not_recomp$MOCO_DET_SEXE)

modele_not_recomp <- feols(
  log(MVETEMENTS_D+1) ~
    SEXE +
    AGE_categories +
    POSITION_FRATERIE +
    RANG_ENFANT_SEXE +
    DOLOG  + MOCO_DET |
    IDENT_MEN,
  weights = ~PONDIND,
  cluster = ~IDENT_MEN,
  data = data_not_recomp
)

summary(modele_not_recomp)

reg_not_recomp <- tbl_regression(
  modele_not_recomp,
  conf.int = FALSE
) |>
  bold_p(t = 0.10) |>
  bold_labels() |>
  add_glance_source_note() |>
  as_flex_table() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()

reg_not_recomp


################################################################################.
# 8. Export des tableaux de résultats ----
################################################################################.

doc <- read_docx()

doc <- doc |>
  body_add_par(
    "Description de la part des dépenses de vêtements des enfants",
    style = "heading 1"
  ) |>
  body_add_flextable(tab) |>
  body_add_break() |>
  body_add_par(
    "Modèle principal",
    style = "heading 1"
  ) |>
  body_add_flextable(
    reg |>
      border_remove() |>
      hline_top(border = fp_border(width = 1)) |>
      hline_bottom(border = fp_border(width = 1)) |>
      autofit()
  ) |>
  body_add_break() |>
  body_add_par(
    "Familles recomposées : comparaison intra-ménage",
    style = "heading 1"
  ) |>
  body_add_flextable(
    reg_recomp |>
      border_remove() |>
      hline_top(border = fp_border(width = 1)) |>
      hline_bottom(border = fp_border(width = 1)) |>
      autofit()
  ) |>
  body_add_break() |>
  body_add_par(
    "Ménages hors familles recomposées : comparaison intra-ménage",
    style = "heading 1"
  ) |>
  body_add_flextable(
    reg_not_recomp |>
      border_remove() |>
      hline_top(border = fp_border(width = 1)) |>
      hline_bottom(border = fp_border(width = 1)) |>
      autofit()
  )

print(
  doc,
  target = "Resultats/resultats_regression-part_depenses_vetements_enfants.docx"
)


################################################################################..
#######################        II. ADULTES      ################################
################################################################################..


# Restriction aux adultes
adultes <- indiv |>
  filter(ENFANT == "2")


# Exploration de la population et de la variable dépendante
summary(adultes$AGE)
summary(enfants$PART_VETEMENTS)
boxplot(enfants$PART_VETEMENTS)

freq.na(enfants$PART_VETEMENTS)
freq(enfants$PART_VETEMENTS == 0)
freq(enfants$PART_VETEMENTS == 100)

# La part est comprise entre 0 et 100.
# Une part nulle correspond à un adultes sans dépense de vêtements déclarée,
# dans un ménage où des dépenses de vêtements ont été enregistrées.
ggplot(enfants, aes(x = PART_VETEMENTS)) +
  geom_histogram(binwidth = 1, boundary = 0, color = "grey30", fill = "grey") +
  labs(
    x = "Part des dépenses de vêtements de l'enfant dans celles du ménage (%)",
    y = "Nombre d'enfants"
  ) +
  theme_tufte()



################################################################################.
# 9. Préparation des variables explicatives ----
################################################################################.

# Restriction aux ménages relevant du champ de l'analyse et aux observations
# pour lesquelles la part individuelle peut être calculée.
data <- adultes |>
  filter(
    TAF != "Autre ménage (complexe)",
    !is.na(PART_VETEMENTS)
  ) |>
  rec_TYPOLOG() |>
  mutate(
    # Mise à l'échelle des variables monétaires : unité de 1 200 euros
    NIVIE = NIVIE / 1200,
    n_REVENUS_indiv_H = n_REVENUS_indiv_H / 1200,
    n_REVENUS_indiv_F = n_REVENUS_indiv_F / 1200,
    n_REVENUS_indiv_PERE = n_REVENUS_indiv_PERE / 1200,
    n_REVENUS_indiv_MERE = n_REVENUS_indiv_MERE / 1200,
    n_REVENUS_indiv_BEAUPARENT = n_REVENUS_indiv_BEAUPARENT / 1200,
    REVDISP = REVDISP / 1200,
    ANNEE_BDF = as.factor(ANNEE_BDF),
    
    SEXE = case_when(
      SEXE == "1" ~ "Masculin",
      SEXE == "2" ~ "Féminin",
      TRUE ~ as.character(SEXE)
    )
  ) |>
  mutate(
    # Modalités de référence
    n_FractionClasse = fct_relevel(
      n_FractionClasse,
      "Classes moyennes salariées : biactives et propriétaires (24%) [C3]"
    ),
    
    TDM8_SEXE = fct_relevel(
      TDM8_SEXE,
      "Couple avec uniquement enfant(s) du couple"
    ) |> droplevels(),
    
    TDM8 = fct_relevel(
      TDM8,
      "Couple avec uniquement enfant(s) du couple"
    ) |> droplevels(),
    
    TAF = fct_relevel(
      TAF,
      "Famille traditionnelle"
    ) |> droplevels(),
    
    TYPOLOG = relevel(
      as.factor(TYPOLOG),
      ref = "Toute l'année ou presque"
    )
  )

# Vérifications de l'échantillon d'analyse
nrow(data)
summary(data$PART_VETEMENTS)
summary(data$NIVIE)
freq(data$TAF)
freq(data$MOCO_DET)
freq(data$VAG)



################################################################################.
# 10. Description de la part des dépenses selon les caractéristiques de l'adultes et du ménage ----
################################################################################.

# Libellés des variables
var_label(data$PART_VETEMENTS) <- "Part des dépenses de vêtements de l'adulte dans celles du ménage (%)"
var_label(data$NIVIE) <- "Niveau de vie mensuel (en unité de 100 euros)"
var_label(data$n_FractionClasse) <- "Position sociale du ménage"
var_label(data$MOCO_DET) <- "Position de l'adulte dans la configuration familiale"
var_label(data$MOCO_DET_SEXE) <- "Position de l'adulte dans la configuration familiale"
var_label(data$ANNEE_BDF) <- "Année d'enquête"
var_label(data$SEXE) <- "Sexe"
var_label(data$AGE) <- "Âge"
var_label(data$TYPOLOG) <- "Temporalité de présence"

# Plan de sondage pour les statistiques descriptives.
# Les ménages constituent les grappes ; PONDIND est le poids individuel.
design <- data |>
  as_survey_design(
    ids = IDENT_MEN,
    weights = PONDIND
  )

# Moyennes et intervalles de confiance par position familiale et classe sociale
tableau <- design |>
  group_by(MOCO_DET_SEXE, n_FractionClasse) |>
  summarise(
    part_moyenne = survey_mean(
      PART_VETEMENTS,
      vartype = "ci",
      na.rm = TRUE
    )
  ) |>
  as_tibble()

# Marges par position familiale
marges_moco <- design |>
  group_by(MOCO_DET_SEXE) |>
  summarise(
    part_moyenne = survey_mean(
      PART_VETEMENTS,
      vartype = "ci",
      na.rm = TRUE
    )
  ) |>
  mutate(n_FractionClasse = "Ensemble")

# Marges par classe sociale
marges_FracClass <- design |>
  group_by(n_FractionClasse) |>
  summarise(
    part_moyenne = survey_mean(
      PART_VETEMENTS,
      vartype = "ci",
      na.rm = TRUE
    )
  ) |>
  mutate(MOCO_DET_SEXE = "Ensemble")

# Moyenne générale
marges_tous <- design |>
  summarise(
    part_moyenne = survey_mean(
      PART_VETEMENTS,
      vartype = "ci",
      na.rm = TRUE
    )
  ) |>
  mutate(
    MOCO_DET_SEXE = "Ensemble",
    n_FractionClasse = "Ensemble"
  )

tableau <- bind_rows(
  tableau,
  marges_moco,
  marges_FracClass,
  marges_tous
) |>
  mutate(
    across(
      c(part_moyenne, part_moyenne_low, part_moyenne_upp),
      ~ round(.x, 1)
    ),
    moyenne = str_glue(
      "{part_moyenne} \n[{part_moyenne_low} – {part_moyenne_upp}]"
    )
  )

# Tableau croisé : position sociale du ménage en ligne,
# position de l'enfant dans la configuration familiale en colonne.
tableau_large <- tableau |>
  pivot_wider(
    id_cols = n_FractionClasse,
    names_from = MOCO_DET_SEXE,
    values_from = moyenne
  )

tab <- flextable(tableau_large) |>
  set_header_labels(
    n_FractionClasse = "Position sociale du ménage"
  ) |>
  add_header_row(
    values = c("", "Position de l'adulte dans le ménage"),
    colwidths = c(1, ncol(tableau_large) - 1)
  ) |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  align(align = "center", part = "all", j = 2:ncol(tableau_large)) |>
  autofit() |>
  width(j = 1, width = 2)

tab

# Graphique des parts moyennes et de leurs intervalles de confiance
ggplot(
  tableau |> filter(MOCO_DET_SEXE != "Ensemble", n_FractionClasse != "Ensemble"),
  aes(
    x = n_FractionClasse,
    y = part_moyenne,
    fill = MOCO_DET_SEXE
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = part_moyenne_low,
      ymax = part_moyenne_upp
    ),
    position = position_dodge(width = 0.8),
    width = 0.2
  ) +
  labs(
    x = "Position sociale du ménage",
    y = "Part moyenne des dépenses de vêtements de l'enfant (%)",
    fill = "Position de l'enfant dans le ménage"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    text = element_text(family = "Garamond")
  )


################################################################################.
# 11. Modèle principal : part individuelle dans les dépenses du ménage ----
################################################################################.

# La variable dépendante est une part en pourcentage (bornée entre 0 et 100).
# Le modèle est une régression linéaire pondérée par PONDIND.
# Les erreurs-types sont clusterisées par ménage (IDENT_MEN).
# Aucun effet fixe de ménage n'est introduit dans ce modèle.

# Préparation de la variable de vague
data <- data |>
  mutate(VAG = str_glue("V{VAG}") |> as.character()) %>%
  mutate(
    SEXE = SEXE %>% 
      as.factor() %>%
      relevel(ref = "Masculin"),
    MOCO_DET = MOCO_DET %>% 
           as.factor() %>%
           relevel(ref = "Adulte d’une famille traditionnelle"), 
    MOCO_DET_SEXE = MOCO_DET_SEXE %>% 
      as.factor() %>%
      relevel(ref = "Homme d’une famille traditionnelle"),
         n_REVENUS_indiv = n_REVENUS_indiv/1200)

var_label(data$VAG) <- "Vague"


# Modèle principal


modele <- feols(
  PART_VETEMENTS ~
    NIVIE +
    n_FractionClasse +
    NENFANTS_OLP_MENAGE +
    NENFANTS_OLI_MENAGE.x +
    AGE +
    DOLOG +
    SEXE*MOCO_DET + n_REVENUS_indiv +
    MOCO_DET_SEXE:n_REVENUS_indiv +
    ANNEE_BDF +
    VAG:ANNEE_BDF,
  weights = ~PONDIND,
  cluster = ~IDENT_MEN,
  data = data
)

summary(modele)

# Mise en forme du tableau de régression
reg <- tbl_regression(
  modele,
  conf.int = FALSE
) |>
  add_glance_source_note() |>
  bold_p(t = 0.10) |>
  as_flex_table() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()

reg

