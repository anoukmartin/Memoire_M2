##############################################################################
#
#  TYPOLOGIE DES MÉNAGES : ACM SPÉCIFIQUE + CAH
#  Enquête Budget de famille (BDF)
#
#  Plan du script :
#    1. Paramètres, packages et chargement des données
#    2. Préparation des données ménages (types de ménage, écart d'âge)
#    3. Exploration : types de ménage selon l'âge de la personne de référence
#    4. Sélection du champ et tableau descriptif par année d'enquête
#    5. Recodage des variables de l'analyse
#    6. Construction des jeux de données de l'ACM (actives / supplémentaires)
#    7. ACM spécifique (speMCA)
#    8. Classification ascendante hiérarchique (CAH)
#    9. Construction et nommage de la typologie
#   10. Visualisations : plan factoriel et dendrogramme
#   11. Tableaux de composition des clusters
#   12. Position des clusters sur les axes de l'ACM
#   13. Aides à l'interprétation des axes (contributions, cos2, v-tests)
#   14. Sauvegarde des résultats et nettoyage
#
##############################################################################


##############################################################################
# 1. PARAMÈTRES, PACKAGES ET CHARGEMENT DES DONNÉES ####
##############################################################################

## 1.1 Packages ----

library(GDAtools)     # ACM spécifique (speMCA, getindexcat, supvars...)
library(cluster)      # daisy() : matrice de distances
library(kableExtra)   # tableaux LaTeX
library(dplyr)
library(ggplot2)
library(RColorBrewer)
library(officer)      # export Word
library(explor)       # exploration interactive de l'ACM
library(guideR)       # graphiques d'inertie de la CAH
library(scales)
library(dendextend)   # dendrogrammes
library(ggdendro)
library(ggh4x)        # facettes avec échelles libres

# NB : les packages suivants sont utilisés plus bas (via le tidyverse ou
# gtsummary) ; ils sont chargés ici explicitement par sécurité.
library(forcats)      # fct_recode, fct_relevel, fct_na_value_to_level...
library(stringr)      # str_ends, str_replace...
library(tidyr)        # pivot_longer, separate
library(purrr)        # map
library(tibble)       # add_column, rownames_to_column
library(srvyr)        # as_survey_design
library(gtsummary)    # tbl_svysummary
library(flextable)    # as_flex_table, font, fontsize, autofit
library(ggthemes)     # theme_tufte
library(ggrepel)      # geom_text_repel

# NB : les fonctions insert_line_breaks(), rec_*() et saveTableau() proviennent
# de vos fonctions personnelles (chargées en amont du script).

## 1.2 Paramètres du champ d'étude ----

# Âges minimal et maximal retenus (au moins un des deux conjoints doit
# être dans cette tranche d'âge)
age_min <- 21
age_max <- 60

## 1.3 Chargement des données ----

# Informations sur l'enquête (nom, vague...) : variable globale (<<-)
infosBDF <<- readRDS("Data_output/infosBDF.Rds")

# Données ménages recodées
#familles <- readRDS("Data_output/data_familles_parents.Rds")
familles <- readRDS("Data_output/data_recode/menages.Rds")

# Vérification rapide des variables clés
familles$TDM8   # type de ménage en 8 modalités
familles$AGPR   # âge de la personne de référence


##############################################################################
# 2. PRÉPARATION DES DONNÉES MÉNAGES ####
##############################################################################

# Conversion en facteurs + calcul de l'écart d'âge homme - femme
familles <- familles %>%
  mutate(TDM8 = as.factor(TDM8)) %>%
  mutate(TDM8_SEXE = as.factor(TDM8_SEXE)) %>%
  mutate(MENAGE_RAPPORT_IMMIGR = as.factor(MENAGE_RAPPORT_IMMIGR)) %>%
  mutate(MENAGE_PUBLICPRIVE = as.factor(MENAGE_PUBLICPRIVE)) %>%
  mutate(n_Diffage_HF = AGE_H - AGE_F)

# # Retours à la ligne dans les libellés (pour les légendes de graphiques)
# levels(familles$TDM8) <- sapply(levels(familles$TDM8),
#                                 function(x){ insert_line_breaks(x, 30) },
#                                 USE.NAMES = F)


##############################################################################
# 3. EXPLORATION : TYPES DE MÉNAGE SELON L'ÂGE DE LA PERSONNE DE RÉFÉRENCE ####
##############################################################################

## 3.1 Effectifs bruts (non pondérés), en couleur ----

familles %>%
  filter(!is.na(AGEPR), !is.na(TDM8)) %>%
  count(AGEPR, TDM8) %>%
  group_by(AGEPR) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = AGEPR, y = n, fill = TDM8)) +
  geom_area(position = "stack") +
  #scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    x = "Âge de la personne de référence du ménage",
    y = "Répartition des types de ménage",
    fill = "Type de ménage"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  # bornes du champ retenu
  geom_vline(aes(xintercept = age_min)) +
  geom_vline(aes(xintercept = age_max))

## 3.2 Proportions pondérées, en niveaux de gris (version publication) ----

familles %>%
  filter(!is.na(AGEPR), !is.na(TDM8)) %>%
  count(AGEPR, TDM8, wt = PONDMEN) %>%
  group_by(AGEPR) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = AGEPR, y = prop, fill = TDM8)) +
  geom_area(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_grey(labels = \(x) stringr::str_wrap(x, width = 25)) +
  labs(
    x = "Âge de la personne de référence du ménage",
    y = "Répartition des types de ménage",
    fill = "Type de\nménage"
  ) +
  theme_tufte() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  ) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +
  geom_vline(aes(xintercept = age_min)) +
  geom_vline(aes(xintercept = age_max))


##############################################################################
# 4. SÉLECTION DU CHAMP ET TABLEAU DESCRIPTIF PAR ANNÉE D'ENQUÊTE ####
##############################################################################

## 4.1 Sélection du champ ----

# On garde les ménages dont la personne de référence OU le conjoint
# a entre age_min et age_max ans
familles <- familles %>%
  filter(AGEPR %in% age_min:age_max | AGECJ %in% age_min:age_max)

## 4.2 Écart d'âge au sein des couples (catégorisé) ----

summary(familles$n_Diffage_HF)

# Uniquement pour les couples de sexes différents
familles <- familles %>%
  mutate(n_Diffage_HF_cut = case_when(
    COUPLE_SEXE == "Couple de sexes différents" & n_Diffage_HF < -2 ~ "Femme plus âgée que l'homme (plus de 2 ans d'écart)",
    COUPLE_SEXE == "Couple de sexes différents" & n_Diffage_HF < 2  ~ "Conjoints du même âge (± 2 ans d'écart)",
    COUPLE_SEXE == "Couple de sexes différents" & n_Diffage_HF < 7  ~ "Homme plus âgé que la femme (de 2 à 7 ans d'écart)",
    COUPLE_SEXE == "Couple de sexes différents" & n_Diffage_HF >= 7 ~ "Homme plus âgé que la femme (plus de 7 ans d'écart)")
  ) %>%
  mutate(n_Diffage_HF_cut = as.factor(n_Diffage_HF_cut))

freq(familles$n_Diffage_HF_cut)
familles$COUPLE_SEXE

## 4.3 Tableau descriptif (type de ménage, sexe, par année d'enquête) ----

dir.create("Resultats")
doc <- read_docx()

tab <- familles %>%
  mutate(Effectifs = T) %>%
  as_survey_design(weights = PONDMEN) %>%
  tbl_svysummary(
    include = c("TDM8", "TDM8_SEXE", "ANNEE_BDF", "Effectifs"),
    statistic = list(all_categorical() ~ "{p}",
                     Effectifs ~ "{n_unweighted}"),
    by = "ANNEE_BDF",
    percent = "column") %>%
  add_overall(last = T) %>%
  as_flex_table() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()
tab

# Export Word
doc <- doc %>%
  body_add_break() |>
  body_add_flextable(
    tab |>
      border_remove() |>
      hline_top(border = fp_border(width = 1)) |>
      hline_bottom(border = fp_border(width = 1)) |>
      autofit()
  )
print(doc, target = "Resultats/resultats_menages_age.docx")


##############################################################################
# 5. RECODAGE DES VARIABLES DE L'ANALYSE ####
##############################################################################

# On garde tous les individus ; on ne sélectionne ici que les variables
# qui serviront à l'analyse.

names(familles)

## 5.1 Contrôle des variables numériques d'origine ----

summary(familles$n_REVENUS_indiv_H)
summary(familles$n_REVENUS_indiv_F)

summary(familles$n_RevenusContribF)
freq(familles$n_RevenusContribF)
summary(familles$NIVIE)

## 5.2 Recodages (fonctions rec_* personnelles) ----

# Données de dépenses des ménages (pour le statut d'occupation du logement)
dep_men <- readRDS("Data_output/DepMenages.Rds")

familles <- familles %>%
  rec_PROP("n_RevenusContribF", NewVar = "n_RevenusContribF_cut") %>%
  left_join(dep_men %>%
              select(IDENT_MEN, STALOG)) %>%
  rec_TYPMEN5() %>%
  rec_TYPMEN(Var = "TYPMEN15", "TYPMEN") %>%
  rec_REVENUS(Var = "NIVIE", NewVar = "NIVIEcut") %>%
  rec_REVENUS(Var = "REVSOC", "REVSOCcut") %>%
  rec_NENFANTS(Var = "NENFANTS") %>%
  rec_TAU() %>%
  rec_STALOG() %>%
  rec_TYPLOG() %>%
  rec_PATRIB() %>%
  rec_TYPVOIS()

## 5.3 Vérification des variables recodées ----

# Variables numériques
summary(familles$n_RevenusContribF)
summary(familles$NIVIE)
summary(familles$REVSOC)

# Variables recodées
freq(familles$TYPVOIS)
freq(familles$n_RevenusContribF_cut)
freq(familles$STALOG)
freq(familles$TYPMEN5)
freq(familles$TYPMEN)
freq(familles$NIVIEcut)
freq(familles$REVSOCcut)
freq(familles$NENFANTS)
freq(familles$TAU)
freq(familles$TYPLOG)
freq(familles$PATRIB)
freq(familles$MENAGE_RAPPORT_IMMIGR)
freq(familles$MENAGE_PUBLICPRIVE)
freq(familles$n_Diffage_HF_cut)


##############################################################################
# 6. CONSTRUCTION DES JEUX DE DONNÉES DE L'ACM ####
##############################################################################

## 6.1 Variables actives ----

d_acm <- familles %>%
  select(
    #starts_with("n_REVENUS_indiv"),
    #starts_with("n_RevenusContribF"),
    #starts_with("n_PATRIMOINEcut"),
    starts_with("CS12_"),        # catégorie socioprofessionnelle
    starts_with("DIP7_"),        # diplôme
    starts_with("TYPEMPLOI_"),   # type d'emploi
    starts_with("SITUA_"),       # situation d'activité
    MENAGE_RAPPORT_IMMIGR,
    MENAGE_PUBLICPRIVE,
    COUPLE_SEXE,
    n_Diffage_HF_cut,
    TYPVOIS,
    #starts_with("IMMIGR"),
    #NENFANTS, TYPMEN,
    NIVIEcut,
    TAU, TYPLOG, STALOG, PATRIB) %>%
  select(-ends_with("2")) %>%
  mutate_all(factor)
names(d_acm)

lapply(d_acm, freq)

## 6.2 Variables supplémentaires (illustratives) ----

d_acm_sup <- familles %>%
  select(starts_with("NAIS7_"),
         starts_with("NATIO7_"),
         starts_with("AG6_"),
         n_RevenusContribF_cut,
         NENFANTS, TYPMEN, TDM8, TDM8_SEXE, TAF) %>%
  mutate(TDM8 = as.factor(TDM8),
         TDM8_SEXE = as.factor(TDM8_SEXE))

lapply(d_acm_sup, class)

## 6.3 Pondération ----

# On met la variable de poids à l'échelle (moyenne = 1)
summary(familles$PONDMEN)
d_acm$poids <- familles$PONDMEN / mean(familles$PONDMEN)

poidsACMspe <- d_acm$poids

d_acm <- d_acm %>% select(-poids)

## 6.4 Modalités mises en supplémentaire (ACM spécifique) ----

# On remplace les NA par une modalité "NA" explicite
d_acm <- d_acm %>%
  mutate_if(is.factor,
            fct_na_value_to_level,
            level = "NA") %>%
  droplevels()

# Liste de toutes les modalités et de leur numéro d'index
liste_moda <- getindexcat(as.data.frame(d_acm))
liste_moda

# Modalités "passives" exclues de la construction des axes :
# valeurs manquantes + modalités d'inactivité (retraité-e-s, étudiant-e-s, autres inactifs)
index_modasup <- which(str_ends(liste_moda, ".NA")
                       | str_ends(liste_moda, ".Retraité-e")
                       | str_ends(liste_moda, ".Retraité-e ou retiré-e des affaires ou en préretraite")
                       | str_ends(liste_moda, ".Etudiant-e, élève, en formation ou en stage non rémunéré")
                       | str_ends(liste_moda, ".Autre inactif-ve"))

# Numéros d'index des modalités mises en supplémentaire
index_modasup
liste_moda[index_modasup]
freq(familles$SITUA_F)


##############################################################################
# 7. ACM SPÉCIFIQUE ####
##############################################################################

## 7.1 Réalisation de l'ACM ----

acm_spe <- speMCA(as.data.frame(d_acm),
                  excl = index_modasup,
                  ncp = 43,
                  row.w = poidsACMspe)

# plot.speMCA(acm_spe, type = "v", axes = c(1, 2), cex = 0.1)
# plot.speMCA(acm_spe, type = "v", axes = c(3, 4))

## 7.2 Variables supplémentaires ----

# Coordonnées des variables supplémentaires
acm_spe$supv <- speMCA_varsup(acm_spe, as.data.frame(d_acm_sup))
acm_sup <- supvars(acm_spe, d_acm_sup)

# Exploration interactive
#install.packages("explor")
#explor(acm_spe)
coord <- acm_sup$coord

## 7.3 Choix du nombre d'axes à retenir ----

# Éboulis des valeurs propres (brutes puis modifiées)
barplot(acm_spe$eig$rate[1:20])
barplot(acm_spe$eig$mrate[1:20])

# Dérivée seconde (recherche d'un "coude")
plot(acm_spe$eig$rate[1:20] %>% diff() %>% diff(), type = "b")
abline(h = 0)
acm_spe$eig$rate[1:20] %>% diff() %>% diff()

# Nombre d'axes retenus et inertie cumulée correspondante
acmstop <- 7
sum(acm_spe$eig$rate[1:acmstop])

# Graphique de l'inertie  (axes retenus en gris foncé)
p1 <- ggplot(
  data.frame(
    axe = factor(1:15),
    inertie = acm_spe$eig$rate[1:15],
    inertie_modif = acm_spe$eig$mrate[1:15],
    keep = c(rep(T, acmstop), rep(F, 15 - acmstop))
  ),
  aes(x = axe, y = inertie, fill = keep),
) +
  geom_col() +
  #geom_qq_line() +
  geom_text(
    aes(label = scales::label_number(
      decimal.mark = ",",
      accuracy = 0.1
    )(inertie)),
    vjust = -0.3
  ) +
  labs(
    x = "Dimension de l'ACM",
    y = "Inertie (en %)"
  ) +
  scale_fill_grey(start = 0.7, end = 0.2) +
  theme_tufte() +
  theme(legend.position = "no")
p1

# Graphique de l'inertie modifiée (axes retenus en gris foncé)
p2 <- ggplot(
  data.frame(
    axe = factor(1:15),
    inertie = acm_spe$eig$rate[1:15],
    inertie_modif = acm_spe$eig$mrate[1:15],
    keep = c(rep(T, acmstop), rep(F, 15 - acmstop))
  ),
  aes(x = axe, y = inertie_modif, fill = keep),
) +
  geom_col() +
  #geom_qq_line() +
  geom_text(
    aes(label = scales::label_number(
      decimal.mark = ",",
      accuracy = 0.1
    )(inertie_modif)),
    vjust = -0.3
  ) +
  labs(
    x = "Dimension de l'ACM",
    y = "Inertie modifiée (en %)"
  ) +
  scale_fill_grey(start = 0.7, end = 0.2) +
  theme_tufte() +
  theme(legend.position = "no")

p2
p1/p2

# Pour avoir les données des variables supplémentaires :
#acm_spe_varssup <- supvars(acm_spe, vars_sup)
#explor::explor(acm_spe)


##############################################################################
# 8. AIDES À L'INTERPRÉTATION DES AXES ####
##############################################################################

## 8.1 Variance expliquée par axe ----

variances <- as.data.frame(acm_spe$eig$rate[1:15]) %>%
  add_column(Axes = factor(paste("Axe", 1:15))) %>%
  rename(`% de variance` = `acm_spe$eig$rate[1:15]`) %>%
  mutate(Axes = fct_relevel(Axes, paste("Axe", 1:15)))

## 8.2 Indicateurs statistiques des modalités actives ----

### Fréquences ----
# NB : si le renommage échoue, vérifier le nom de colonne produit par unlist(map(...))
frequences <- as.data.frame(unlist(map(bind_cols(d_acm, d_acm_sup), table))) %>%
  mutate(labels_longs = rownames(.)) %>%
  rename(n = "unlist(map(bind_cols(d_acm, d_acm_sup), table))") %>%
  separate(labels_longs, c("variables", "modalites"), sep = "\\.") %>%
  group_by(variables) %>%
  mutate(pourcentage = round(100 * n / nrow(d_acm), 1)) %>%
  ungroup() %>%
  select(variables, modalites, n, pourcentage)  # variables dans un ordre plus lisible

# On enlève les lignes qui correspondent aux modalités vides
#frequences <- frequences[-index_modasup, ]

### Coordonnées ----
coordonnees <- as.data.frame(round(acm_spe$var$coord, 2)) %>%
  rename_all(tolower) %>%
  rename_all(~str_replace(., " ", "")) %>%
  rename_all(~str_c(., "coord", sep = "_")) %>%
  rownames_to_column(var = "modalites") %>%
  separate(modalites, c("variables", "modalites"), sep = "\\.")

### Contributions ----
contributions <- as.data.frame(round(acm_spe$var$contrib, 2)) %>%
  rename_all(tolower) %>%
  rename_all(~str_replace(., " ", "")) %>%
  rename_all(~str_c(., "contrib", sep = "_")) %>%   # ex. "dim1_contrib"
  rownames_to_column(var = "modalites") %>%
  separate(modalites, c("variables", "modalites"), sep = "\\.")

### Cos2 (qualité de représentation) ----
cos2 <- as.data.frame(round(acm_spe$var$cos2, 2)) %>%
  rename_all(tolower) %>%
  rename_all(~str_replace(., " ", "")) %>%
  rename_all(~str_c(., "cos2", sep = "_")) %>%
  rownames_to_column(var = "modalites") %>%
  separate(modalites, c("variables", "modalites"), sep = "\\.")

### V-tests ----
vtest <- as.data.frame(round(acm_spe$var$v.test, 2)) %>%
  rename_all(tolower) %>%
  rename_all(~str_replace(., " ", "")) %>%
  rename_all(~str_c(., "vtest", sep = "_")) %>%
  rownames_to_column(var = "modalites") %>%
  separate(modalites, c("variables", "modalites"), sep = "\\.")

### Assemblage ----
resultats_actives <- frequences %>%
  right_join(coordonnees, by = c("variables", "modalites")) %>%
  right_join(contributions, by = c("variables", "modalites")) %>%
  right_join(cos2, by = c("variables", "modalites")) %>%
  right_join(vtest, by = c("variables", "modalites")) %>%
  # colonne permettant de distinguer plus tard des variables supplémentaires
  mutate(type = "Variable active") %>%
  select(type, variables, modalites, n, pourcentage,
         contains(paste0("dim.", 1:8, "_")))

## 8.3 Tableaux des contributions (un par axe retenu) ----

sum(variances$`% de variance`[1:acmstop])
dim <- 1
tabcontrib <- lapply(1:acmstop, function(dim){
  names(resultats_actives)
  
  # Sélection des bonnes lignes et colonnes
  tab <- resultats_actives %>%
    select(c(Variable = "variables", 
             Modalité = "modalites", 
             Effectifs = "n", 
             Freq. = "pourcentage",
             Contrib. = paste0("dim.", dim, "_contrib"),
             Coord. = paste0("dim.", dim, "_coord"), 
             Cos2. = paste0("dim.", dim, "_cos2"))) %>%
    mutate(Variable = str_remove(Variable, "n_")) %>%
    mutate(Echelle = case_when(
      str_ends(Variable, "_H") ~ "Homme", 
      str_ends(Variable, "_F") ~ "Femme", 
      TRUE ~ "Ménage"
    )) %>%
    mutate(Pôle = case_when(
      Coord. > 0 ~ "Pôle positif",
      Coord. < 0 ~ "Pôle negatif"
    )) %>%
    relocate(Pôle, .before = Variable) %>%
    relocate(Echelle, .after = "Variable")
    
    
  
  # Modalités contribuant plus que la moyenne
  m <- mean(tab$Contrib.)
  tab <- tab %>%
    filter(Contrib. > m) %>%
    arrange(Pôle, desc(Contrib.))
  
  
  return(tab)
}
)


doc <- read_docx() %>%
  body_set_default_section(
    prop_section(
      page_size = page_size(orient = "landscape")))

for(k in 1:acmstop){
  doc <- doc %>%
    body_add_break() |>
    body_add(paste0("Contributions > moyenne pour axe ", k)) |>
    body_add_flextable(
      tabcontrib[[k]] %>%
        flextable() %>%
        merge_v(j = "Pôle") %>%
        flextable::rotate(j = "Pôle", rotation = "btlr" ) %>%
        valign(j = "Pôle", valign = "center") %>%
        align(j = "Pôle", align = "center") %>%
        hline(
          i = sum(tabcontrib[[k]]$Pôle == "Pôle positif"),
          border = fp_border(color = "black", width = 1),
          part = "body"
        ) %>%
        font(fontname = "Garamond", part = "all") |>
        fontsize(size = 10, part = "all") |>
        autofit() 
    )
}

print(doc, target = "Resultats/tables_contributions.docx")











##############################################################################
# 9. CLASSIFICATION ASCENDANTE HIÉRARCHIQUE (CAH) ####
##############################################################################

## 9.1 Calcul de l'arbre ----

# Coordonnées des individus sur les axes retenus
d_cah <- acm_spe$ind$coord[, 1:acmstop]

md <- daisy(d_cah, metric = "euclidean")        # matrice de distances

arbre <- hclust(md, method = "ward.D2")         # agrégation selon le critère de Ward
arbre
dend <- as.dendrogram(arbre)

plot(dend)

## 8.2 Choix du nombre de classes : inerties (graphiques de base) ----

inertie <- sort(arbre$height, decreasing = TRUE)
plot(inertie[1:20], type = "s", xlab = "Nombre de classes", ylab = "Inertie") %>%
  grid

# Dérivée seconde de l'inertie
plot(inertie[1:20] %>%
       diff() %>%
       diff(), type = "b")
abline(h = 0)
inertie[1:20] %>%
  diff() %>%
  diff()

## 8.3 Choix du nombre de classes : graphiques guideR (niveaux de gris) ----

# Nombre de classes retenues : 6 (les 6 premières barres sont foncées)
keep <- c(rep(T, 6), rep(F, 15 - 6))

p <- arbre |>
  guideR::plot_inertia_from_tree() &
  ggthemes::theme_tufte() &
  theme(panel.grid = element_line(linewidth = 0.3, colour = "grey90"))
p
class(p)
summary(p)

### Panneau 1 : inertie ----
p[[1]] <- p[[1]] +
  aes(color = c(keep[2:15], F), group = 2) +
  labs(y = "Inertie",
       x = "") +
  scale_color_grey(start = 0.8, end = 0.4) +
  theme(legend.position = "none")
p[[1]]

### Panneau 2 : perte d'inertie absolue ----
class(p[[2]])
str(p[[2]])
summary(p[[2]])
p[[2]]$layers[[1]]$aes_params$fill <- NULL
p[[2]]$layers[[1]]$mapping

p[[2]] <- p[[2]] +
  aes(fill = keep) +
  labs(y = "Perte d'inertie\nabsolue",
       x = "") +
  scale_fill_grey(start = 0.8, end = 0.4) +
  theme(legend.position = "none")
p[[2]]
summary(p[[2]])

### Panneau 3 : perte d'inertie relative ----
summary(p[[3]])
p[[3]]$layers[[1]]$aes_params$colour <- NULL
p[[3]]$layers[[2]]$aes_params$colour <- NULL
p[[3]]$layers[[1]]$mapping
p[[3]] <- p[[3]] +
  aes(color = c(keep[2:15], F), group = 1) +
  labs(y = "Perte d'inertie\nrelative",
       x = "Nombre de clusters") +
  scale_color_grey(start = 0.8, end = 0.4) +
  theme(legend.position = "none")
p[[3]]

p


##############################################################################
# 9. CONSTRUCTION ET NOMMAGE DE LA TYPOLOGIE ####
##############################################################################

## 9.1 Coupure de l'arbre en 6 classes ----

# Saut d'inertie à 6 classes
typo <- cutree(arbre, 6)

typo %>% freq

## 9.2 Nommage et ordonnancement des classes ----

typo <- typo %>%
  as_factor() %>%
  fct_recode(
    "Classes supérieures : diplômé-e-s, hauts revenus et patrimoines (13%) [C6]" = "6",
    "Classes moyennes salariées : biactives et propriétaires (24%) [C3]" = "3",
    "Classes populaires précaires et célibataires (11%) [C5]" = "5",
    "Classes populaires immigrées urbaines et mono-actives (7%) [C2]" = "2",
    "Classes moyennes urbaines : célibataires diplômé-e-s et locataires (21%) [C4]" = "4",
    "Classes populaires périurbaines et rurales : petit-e-s indépendant-e-s et salarié-e-s subalternes propriétaires (23%) [C1]" = "1"
  ) %>%
  # Ordre d'affichage : des classes populaires aux classes supérieures
  fct_relevel(
    "Classes populaires précaires et célibataires (11%) [C5]",
    "Classes populaires immigrées urbaines et mono-actives (7%) [C2]",
    "Classes populaires périurbaines et rurales : petit-e-s indépendant-e-s et salarié-e-s subalternes propriétaires (23%) [C1]",
    "Classes moyennes salariées : biactives et propriétaires (24%) [C3]",
    "Classes moyennes urbaines : célibataires diplômé-e-s et locataires (21%) [C4]",
    "Classes supérieures : diplômé-e-s, hauts revenus et patrimoines (13%) [C6]"
  )

## 9.3 Contrôle des effectifs (bruts, puis pondérés) ----

temp <- data.frame(typo, poidsACMspe)

freq(temp$typo)

# Pourcentages pondérés (à comparer avec ceux inscrits dans les libellés)
temp %>%
  group_by(typo) %>%
  summarise(
    n = sum(poidsACMspe, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pct = n / sum(n) * 100
  )

## 9.4 Ajout de la typologie comme variable supplémentaire de l'ACM ----

acm_spe$supv <- speMCA_varsup(acm_spe, as.data.frame(typo))
#explor(acm_spe)


##############################################################################
# 10. VISUALISATIONS : PLAN FACTORIEL ET DENDROGRAMME ####
##############################################################################

## 10.1 Préparation des données du plan factoriel ----

# Coordonnées des individus sur les 3 premiers axes
coord_ind <- acm_spe$ind$coord[, 1:3] %>% as.data.frame()
coord_ind$poids <- familles$PONDMEN
coord_ind$typo <- typo
levels(coord_ind$typo) <- sapply(levels(coord_ind$typo),
                                 function(x){ insert_line_breaks(x, 28) })
names(coord_ind)

# Centres de gravité (pondérés) des classes
centres <- coord_ind %>%
  filter(!is.na(typo)) %>%
  group_by(typo) %>%
  summarise(
    dim.1 = weighted.mean(dim.1, poids, na.rm = TRUE),
    dim.2 = weighted.mean(dim.2, poids, na.rm = TRUE),
    dim.3 = weighted.mean(dim.3, poids, na.rm = TRUE),
    .groups = "drop"
  )

# Décalage des étiquettes par rapport aux centres
centres <- centres %>%
  mutate(
    dim.1_nudge = case_when(
      abs(dim.1) > 1 ~ dim.1 * 1.1,
      dim.1 < 0 ~ dim.1 - 0.05,
      dim.1 > 0 ~ dim.1 + 0.05
    ),
    dim.2_nudge = case_when(
      abs(dim.2) > 1 ~ dim.2 * 1.1,
      dim.2 < 0 ~ dim.2 - 0.05,
      dim.2 > 0 ~ dim.2 + 0.05
    ),
    dim.3_nudge = case_when(
      abs(dim.3) > 1 ~ dim.3 * 1.1,
      dim.3 < 0 ~ dim.3 - 0.05,
      dim.3 > 0 ~ dim.3 + 0.05
    )
  )
centres$dim.1_nudge

## 10.2 Plan factoriel 1-2 avec ellipses de confiance par classe ----

gg_acm <- ggplot(coord_ind, aes(x = dim.1, y = dim.2)) +
  
  # Axes factoriels
  geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.3) +
  geom_vline(xintercept = 0, colour = "grey75", linewidth = 0.3) +
  
  # Nuage des individus
  geom_point(
    colour = "grey60",
    alpha = 0.20,
    size = 0.4
  ) +
  
  # Ellipses par classe
  stat_ellipse(
    aes(group = typo, linetype = typo),
    level = 0.85,
    type = "norm",
    linewidth = 0.8,
    colour = "black",
    na.rm = TRUE
  ) +
  
  # Étiquettes des classes
  geom_label(
    data = centres,
    aes(x = dim.1, y = dim.2, label = typo, nudge_x = dim.1_nudge, nudge_y = dim.2_nudge),
    inherit.aes = FALSE,
    colour = "black",
    size = 2.7,
    family = "Garamond",
    fontface = "bold"
  ) +
  
  # Six types de traits pour distinguer les classes
  scale_linetype_manual(
    values = c(
      "solid",
      "dashed",
      "dotted",
      "dotdash",
      "longdash",
      "twodash"
    )
  ) +
  
  labs(
    x = paste0("Dimension 1 - Capital économique et propriété immobilière (", round(acm_spe$eig$mrate[1], 1), " %)"),
    y = paste0("Dimension 2 - Capital culturel et scolaire et localisation résidentielle (", round(acm_spe$eig$mrate[2], 1), " %)"),
    linetype = "Classes"
  ) +
  coord_equal() +
  scale_x_continuous(limits = c(-1.6, 1.3)) +
  scale_y_continuous(limits = c(-1, 1.6)) +
  theme_tufte() +
  
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 9),
    legend.position = "no",
    legend.title = element_text(face = "bold")
  )

gg_acm

## 10.3 Dendrogramme avec le nom des clusters ----

dend

### Données nécessaires au ggplot ----
dd <- dendro_data(dend, type = "rectangle")

# Ordre des individus sur le dendrogramme
ordre <- arbre$order

# Correspondance position sur le dendrogramme -> cluster
clusters <- data.frame(
  pos = seq_along(ordre),
  cluster = typo[ordre]
)

# Position centrale de chaque cluster
positions_clusters <- clusters %>%
  group_by(cluster) %>%
  summarise(
    y = mean(pos),
    .groups = "drop"
  )

# Hauteur maximale de chaque cluster
# (extrémité supérieure de la branche correspondant au cluster)
hauteurs_clusters <- dd$segments %>%
  filter(xend != x | yend != y) %>%
  mutate(
    cluster = sapply(x, function(x) {
      # position de feuille la plus proche
      clusters$cluster[which.min(abs(clusters$pos - x))]
    })
  ) %>%
  group_by(cluster) %>%
  summarise(
    x = max(y, na.rm = TRUE),
    .groups = "drop"
  )

# Fusion des positions
labels_clusters <- left_join(
  positions_clusters,
  hauteurs_clusters,
  by = "cluster"
)

# Marge pour placer les labels légèrement à droite des branches
marge <- max(dd$segments$y, na.rm = TRUE) * 0.03

### Troncature du dendrogramme (on coupe les branches sous la hauteur 40) ----
h <- 40
datadendplot <- dd$segments %>%
  filter(y >= h) %>%
  mutate(yend = if_else(yend < h, h, yend))

xcluster <- datadendplot %>%
  filter(yend == h) %>%
  select(x)

labels_clusters <- labels_clusters %>%
  arrange(y)
labels_clusters$y2 <- xcluster$x
labels_clusters$cluster <- sapply(as.character(labels_clusters$cluster),
                                  function(x){ insert_line_breaks(x, 32) }) %>%
  as.factor()

### Tracé du dendrogramme ----
ggplot() +
  geom_segment(
    data = datadendplot,
    aes(
      x = y,
      y = x,
      xend = yend,
      yend = xend,
    ),
    linewidth = 0.5,
  ) +
  scale_x_reverse(limits = c(20, 86)) +
  geom_text(
    data = labels_clusters,
    aes(
      x = 38,
      y = y2,
      label = cluster
    ),
    hjust = 0,
    fontface = "bold",
    size = 3) +
  theme_tufte() +
  #theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.text.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none"
    #plot.margin = margin(10, 100, 10, 10)
  ) +
  labs(
    x = NULL,
    y = NULL
  )

##############################################################################
# 11. TABLEAUX DE COMPOSITION DES CLUSTERS ####
##############################################################################

## 11.1 Variables actives ----

d_acm$typo <- typo

# On remet les NA (la modalité "NA" redevient une vraie valeur manquante)
d_acm2 <- d_acm %>%
  #bind_cols(d_acm_sup) %>%
  mutate_if(is.factor,
            fct_na_level_to_value,
            extra_levels = "NA")

nrow(d_acm2)

d_acm2$PONDMEN <- poidsACMspe
tab <- d_acm2 %>%
  as_survey_design(weights = PONDMEN) %>%
  select(-PONDMEN) %>%
  tbl_svysummary(by = "typo", include = any_of(c("typo", names(d_acm2))),
                 statistic = list(all_categorical() ~ "{p}"),
                 missing = "always", 
                 missing_text = "- Manquant ou non-concerné", 
                 missing_stat = "[{p_miss}]") %>%
  add_overall(last = T) %>%
  add_p() %>%
  modify_header(all_stat_cols() ~ "**{level}**", 
                label = "**Variable active**")
tab



tab <- as_flex_table(tab)
dataset <- tab$body$dataset

lignes <- which(
  dataset$label == "- Manquant ou non-concerné" &
    c(dataset$label[-1] != dataset$label[-nrow(dataset)], TRUE)
)

tab_act <- tab %>%
  italic(
    i = ~label == "- Manquant ou non-concerné",
    j = NULL
  ) %>%
  hline(
    i = lignes,
    border = fp_border(color = "grey60", width = 0.5),
    part = "body"
  ) %>%
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()



## 11.2 Variables supplémentaires ----

d_acm3 <- d_acm_sup %>%
  mutate_if(is.factor,
            fct_na_level_to_value,
            extra_levels = "NA")
d_acm3$typo <- typo

nrow(d_acm3)

d_acm3$PONDMEN <- poidsACMspe
tab <- d_acm3 %>%
  as_survey_design(weights = PONDMEN) %>%
  select(-PONDMEN, -TDM8) %>%
  tbl_svysummary(by = "typo", include = any_of(c("typo", names(d_acm3))),
                 statistic = list(all_categorical() ~ "{p}"),
                 missing = "always", 
                 missing_text = "- Manquant ou non-concerné", 
                 missing_stat = "[{p_miss}]") %>%
  add_overall(last = T) %>%
  add_p() %>%
  modify_header(all_stat_cols() ~ "**{level}**", 
                label = "**Variable illustrative**")
tab



tab <- as_flex_table(tab)
dataset <- tab$body$dataset

lignes <- which(
  dataset$label == "- Manquant ou non-concerné" &
    c(dataset$label[-1] != dataset$label[-nrow(dataset)], TRUE)
)

tab_ill <- tab %>%
  italic(
    i = ~label == "- Manquant ou non-concerné",
    j = NULL
  ) %>%
  hline(
    i = lignes,
    border = fp_border(color = "grey60", width = 0.5),
    part = "body"
  ) %>%
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()
tab_ill



doc <- read_docx() %>%
  body_set_default_section(
    prop_section(
      page_size = page_size(orient = "landscape"))) %>%
  body_add_par("Tableau 1. Caractéristiques des ménages selon la classe", 
               style = "heading 2") %>%
  body_add_flextable(tab_act) %>%
  body_add_break() %>%
  body_add_par("Tableau 2. Caractéristiques complémentaires des ménages selon la classe",
               style = "heading 2") %>%
  body_add_flextable(tab_ill)

print(doc, target = "Resultats/composition_clusters.docx")



##############################################################################
# 12. POSITION DES CLUSTERS SUR LES AXES DE L'ACM ####
##############################################################################

## 12.1 Moyennes pondérées des coordonnées par cluster ----

d_cah <- as.data.frame(d_cah)
d_cah$typo <- typo
d_cah$pond <- poidsACMspe
summary(poidsACMspe)

design <- d_cah %>%
  as_survey_design(weights = pond)

# Moyenne et écart-type pondérés de chaque dimension, par cluster
tab <- design %>%
  group_by(typo) %>%
  summarise(
    across(
      starts_with("Dim."),
      list(
        mean = ~survey_mean(.x, na.rm = TRUE),
        sd   = ~survey_sd(.x, na.rm = TRUE)
      )
    )
  )

# Indicateur de pertinence : |moyenne| / écart-type
tab <- tab %>%
  mutate(
    across(
      ends_with("_mean"),
      ~abs(.x) / get(sub("_mean$", "_sd", cur_column())),
      .names = "{.col}_pertinence"
    )
  )

# Les p-values sont significatives
tab

## 12.2 Mise en forme longue (une ligne par cluster x dimension) ----

# Moyennes
tab2 <- tab %>%
  select("typo", ends_with("_mean"))

tab2 <- tab2 %>%
  pivot_longer(cols = starts_with("dim")) %>%
  mutate(name = str_replace(name, "dim.", "Dim ") %>% str_remove("_mean"))

tab2$typo

# Erreurs standards
tab3 <- tab %>%
  select("typo", ends_with("_mean_se"))
tab3 <- tab3 %>%
  pivot_longer(cols = starts_with("dim"),
               values_to = "se") %>%
  mutate(name = str_replace(name, "dim.", "Dim ") %>% str_remove("_mean_se"))

tab2
tab3

tab2 <- left_join(tab2, tab3)

## 12.3 Libellés des dimensions ----

tab2$dimLabel <- paste0(tab2$name,
                        c(" - Capital économique et propriété immobilière",
                          " - Capital culturel et scolaire et localisation résidentielle",
                          " - Division sexuée du travail",
                          " - Rapport à l'immigration",
                          " - Rapport à l'emploi",
                          " - Rapport au secteur public",
                          " - Genre des positions sociales"))

## 12.4 Libellés des pôles de chaque axe (extrémités négative / positive) ----

tab2_summary <- tab2 %>%
  group_by(dimLabel) %>%
  summarise(m = min(value),
            M = max(value))
tab2_summary$eig <- round(acm_spe$eig$rate[1:acmstop], 2)
# tab2_summary <- tab2_summary %>%
#   mutate(dimLabel = paste0(dimLabel, " (", eig, "%)"))
# tab2 <- left_join(tab2, tab2_summary[, c(1,5)])
tab2_summary

# Pôle positif
tab2_summary$Mlabel <- c("Patrimoine important /\npropriété du logement",
                         "Hauts diplômes\nEspaces urbains",
                         "Mono-activité\nmasculine",
                         "Ouvriers issus\nde l'immigration",
                         "Inactivité\net chômage",
                         "Secteur privé",
                         "Hommes célibataires\npauvres et jeunes")

# Pôle négatif
tab2_summary$mlabel <- c("Faibles patrimoines /\nlocation du logement",
                         "Faibles diplômes\nEspaces ruraux",
                         "Couples biactifs /\ncélibataires sans\nenfants en emploi",
                         "Autochtonie",
                         "En emploi",
                         "Secteur public",
                         "Mères célibataires\nen emploi")

## 12.5 Libellés courts des clusters ----

levels(tab2$typo) <- c(
  "Cl. pop. précaires (11%) [C5]",
  "Cl. pop. immigrées urbaines (7%) [C2]",
  "Cl. pop. périurbaines rurales (23%) [C1]",
  "Cl. moy. salariées (24%) [C3]",
  "Cl. moy. urbaines (21%) [C4]",
  "Cl. sup. (13%) [C6]"
)
levels(tab2$typo) <- sapply(levels(tab2$typo), function(x){ insert_line_breaks(x, 21) })

## 12.6 Graphique : une facette par dimension ----

# Limites symétriques autour de 0 pour chaque facette
lims <- lapply(split(tab2$value, tab2$dimLabel), function(x) {
  m <- max(abs(x), na.rm = TRUE)
  c(-m, m)
})
sapply(lims, function(x){ x[1] })
tab2_summary$m <- sapply(lims, function(x){ x[1] })
tab2_summary$M <- sapply(lims, function(x){ x[2] })

gg <- ggplot(tab2) +
  aes(x = value, y = 1) +
  # axe horizontal et origine
  geom_hline(yintercept = 1, col = "grey") +
  annotate("point", x = 0, y = 1, shape = 3, col = "grey", size = 3) +
  annotate("text", x = 0, y = 1, label = "0", vjust = 2, size = 3, col = "grey") +
  # position des clusters
  geom_point() +
  geom_text_repel(aes(label = typo),
                  size = 3,
                  direction = "x",
                  max.overlaps = Inf,
                  vjust = -3,
                  force = 5,
                  force_pull = 0.01,
                  box.padding = 0.6,
                  point.padding = 0.3,
                  max.time = 5,
                  max.iter = 100000,
                  min.segment.length = 0,
                  segment.color = "grey50"
  ) +
  # libellés des pôles (négatif à gauche, positif à droite)
  geom_label(data = tab2_summary, aes(x = m * 1.4, y = 1, label = mlabel),
             size = 3, color = "black") +
  geom_label(data = tab2_summary, aes(x = M * 1.4, y = 1, label = Mlabel),
             size = 3, color = "black") +
  facet_wrap(dimLabel ~ ., ncol = 1, scales = "free_x") +
  facetted_pos_scales(
    x = lapply(names(lims), function(nm) {
      scale_x_continuous(limits = lims[[nm]] * 1.5)
    })
  ) +
  theme_tufte() +
  theme(
    strip.text = element_text(size = 11),
    legend.position = "bottom",
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )

gg




##############################################################################
# 14. SAUVEGARDE DES RÉSULTATS ET NETTOYAGE ####
##############################################################################

## 14.1 Ajout de la typologie aux données ménages ----

familles$n_FractionClasse <- typo %>% as.factor()
freq(familles$n_FractionClasse)

## 14.2 Sauvegardes ----

# Ménages du champ, avec la typologie
saveRDS(familles, "Data_output/data_recode/menages_ageminmax.Rds")

# Table de correspondance ménage -> fraction de classe
saveRDS(familles %>%
          select(IDENT_MEN, n_FractionClasse),
        "Data_output/data_recode/IDENT_MEN_FractionClasse.Rds")

# Individus appartenant aux ménages du champ, avec la typologie et le niveau de vie
indiv_in_menagesAge <- readRDS("Data_output/data_recode/indiv.Rds") %>%
  filter(IDENT_MEN %in% familles$IDENT_MEN) %>%
  left_join(familles %>%
              select(IDENT_MEN, n_FractionClasse, NIVIE))

saveRDS(indiv_in_menagesAge,
        "Data_output/data_recode/indiv_in_menagesAge.Rds")

## 14.3 Nettoyage de l'environnement ----

# (objets du ménage)
rm(acm_spe, acm_sup, arbre, contributions, coordonnees, cos2, d_acm, d_acm_sup,
   d_acm2, d_cah, dend, familles, frequences, gg, infosBDF, resultats_actives,
   tab, tab2, tab2_summary, tabcontrib, variances, vtest, index_modasup,
   inertie, liste_moda, md, poidsACMspe, seuil, typo)
