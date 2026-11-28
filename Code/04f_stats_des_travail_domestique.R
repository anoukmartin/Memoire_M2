
# AIDEENFANT L'individu a aidé les enfants dans leurs devoirs pendant la semaine précédant l'entretien 
# BRICOLAGE L'individu a fait du bricolage pendant la semaine précédant l'entretien 
#CHANGEENFANT L'individu a changé les enfants, les a habillés ou leur a donné à manger pendant la semaine précédant l'entretien 
# COURSES L'individu a fait des courses pendant la semaine précédant l'entretien 
# CUISINEA L'individu a fait de la cuisine de tous les jours pendant la semaine précédant l'entretien 
# CUISINEB L'individu a fait de la cuisine de réception pendant la semaine précédant l'entretien 
# MENAGE L'individu a fait le ménage pendant la semaine précédant l'entretien 
# REPASSAGE L'individu a fait du repassage pendant la semaine précédant l'entretien 
# VAISSELLE L'individu a fait la vaisselle pendant la semaine précédant l'entretien \
# 


# Données travail domestiqye 
# Données ur le travail domestique
travail_domestique <- c("COURSES", "REPASSAGE", "VAISSELLE", "MENAGE",
                        "CUISINEA", "CUISINEB", 
                        "BRICOLAGE", "JARDINAGE", 
                        "AIDEENFANT", "CHANGEENFANT")

dep_ind <- readRDS("Data_output/DepIndiv.Rds") %>%
  select(IDENT_MEN, NOI, all_of(travail_domestique)) %>%
  mutate(
    across(
      .cols = all_of(travail_domestique),
      ~ case_when(
        .x == 1 ~ TRUE,
        .x == 2 ~ FALSE,
        TRUE ~ NA
      )
    )
  )

dep_ind <- pad_2digits(dep_ind, "NOI")

travail_domestique <- str_to_sentence(travail_domestique)
travail_domestique[c(9,10, 5,6)] <- c("Aide scolaire aux enfants",
                                     "Soin/aide corporelle aux enfants", 
                                     "Cuisine du quotidien", 
                                     "Cuisine de récéption")
travail_menager <- travail_domestique[-c(9, 10)]
travail_parental <- travail_domestique[c(9, 10)]
names(dep_ind)[-c(1, 2)] <- travail_domestique
names(dep_ind)
 
# Données individuelles
indiv <- readRDS(file = "Data_output/data_recode/indiv_in_menagesAge.Rds") %>%
  left_join(dep_ind, by = c("IDENT_MEN", "NOI")) %>%
  filter(TAF != "Autre ménage (complexe)")


# Tous les adultes 
adultes <- indiv %>%
  filter(ENFANT == "2") %>%
  filter(if_any(all_of(travail_parental), ~ !is.na(.)))

adultes$`Cuisine de récéption`
freq(adultes$TAF)
data_long <- adultes %>%
  filter(!str_detect(TAF, " sans enfant"))%>%
  rec_SEXE() %>%
  pivot_longer(
    cols = travail_parental,
    names_to = "variable",
    values_to = "reponse"
  ) %>%
  count(SEXE, MOCO_DET, variable, reponse, wt = PONDIND) %>%
  group_by(SEXE, MOCO_DET, variable) %>%
  mutate(
    N = sum(n),
    pourcentage = n / N * 100
  ) %>%
  ungroup() %>%
  filter(reponse == TRUE)

data_long$MOCO_DET <- as.factor(data_long$MOCO_DET)
levels(data_long$MOCO_DET) <- sapply(levels(data_long$MOCO_DET), 
                                      function(x) {insert_line_breaks(x, 30)})

ggplot(data_long, aes(x = variable, y = pourcentage, fill = MOCO_DET 
                      )) +
  geom_col(position = "dodge", color = "black") +
  geom_text(aes(label = round(pourcentage, 0)), position = position_dodge(width = 0.9)) +
  labs(
    x = NULL,
    y = "Pourcentage ayant effectué l'activité\nla semaine qui précède l'enquête",
    fill = "Position dans le ménage"
  ) +
  theme_minimal() + 
  facet_wrap(facets = ~ SEXE, nrow = 2) + 
  scale_fill_brewer(palette = "Paired") +
  theme_tufte() + 
  theme(legend.position = "bottom", legend.box = "horizontal", legend.title = element_blank())






# Femmes 
femmes <- adultes %>%
  filter(SEXE == "2") %>%
  mutate(MOCO_DET = MOCO_DET %>%
           str_replace("Adulte ", "Femme.../...") %>%
           str_replace("\\(", "/") %>%
           str_remove("\\)")) %>%
  mutate(MOCO_DET = MOCO_DET %>% as.factor()) %>%
  mutate(TDM8_SEXE = TDM8_SEXE %>%
           str_replace("\\, ", ".../..."))|>
  mutate(TDM8_SEXE = TDM8_SEXE %>% as.factor()) %>%
  mutate(Effectifs = T) %>%
  mutate(TAF2 = if_else(
    str_detect(TAF, "recomposée"), 
    "Famille recomposée", 
    TAF
  ))

library(survey)
summary(femmes$PONDIND)
femmes$PONDIND <- femmes$PONDIND/mean(femmes$PONDIND)
femmes_svy <- svydesign(
  data = femmes, 
  ids = ~IDENT_MEN, 
  weights = ~PONDIND
  
)
tbl_svysummary(
  femmes_svy, 
  include = c(TAF2, all_of(travail_menager), Effectifs), 
  by = TAF2, 
  missing = "no",
  statistic = list(all_of(travail_menager) ~ "{p}%", 
                   Effectifs ~ "{n_unweighted}")) %>%
  add_overall(last = T) %>%
  add_p() %>%
  bold_p(t = 0.1)

tab <- tbl_svysummary(
  data = femmes_svy, 
  include = c(TDM8_SEXE, all_of(travail_menager), Effectifs),
  by = TDM8_SEXE, 
  missing = "no",
  statistic = list(all_of(travail_menager) ~ "{p}%", 
                   Effectifs ~ "{n_unweighted}")) %>%
  add_overall(last = T) %>%
  add_p() %>%
  bold_p(t = 0.1)

tab
tab$table_styling$spanning_header
tab$table_styling$spanning_header
tab$table_body$p.value
tabprint <- tab$table_body %>%
  mutate(p.value = if_else(p.value < 0.001, 
                           "< 0,001", 
                           round(p.value, 3) %>%
                             as.character() %>%
                             str_replace("\\.", ","))
  ) |>
  select(label, starts_with("stat_"), `p.value`)

names(tabprint) <- c("Tâche", levels(femmes$TDM8_SEXE), "Ensemble", "p.value")

tabprint |>
  flextable() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit() |>
  separate_header(split = "/") |>
  bold(part = "header") |>
  bold(j = c(1, 9)) |> 
  hline(part = "header") |> 
  vline(j = c(1, 12, 13)) |>
  hline(i = 8)

tabprint


# Hommes
hommes <- adultes %>%
  filter(SEXE == "1") %>%
  mutate(MOCO_DET = MOCO_DET %>%
           str_replace("Adulte ", "Homme.../...") %>%
           str_replace("\\(", "/") %>%
           str_remove("\\)")) %>%
  mutate(MOCO_DET = MOCO_DET %>% as.factor()) %>%
  mutate(TDM8_SEXE = TDM8_SEXE %>%
           str_replace("\\, ", ".../..."))|>
  mutate(TDM8_SEXE = TDM8_SEXE %>% as.factor()) %>%
  mutate(Effectifs = T) %>%
  mutate(TAF2 = if_else(
    str_detect(TAF, "recomposée"), 
    "Famille recomposée", 
    TAF
  ))

library(survey)
summary(hommes$PONDIND)
hommes$PONDIND <- hommes$PONDIND/mean(hommes$PONDIND)
hommes_svy <- svydesign(
  data = hommes, 
  ids = ~IDENT_MEN, 
  weights = ~PONDIND
  
)
tbl_svysummary(
  hommes_svy, 
  include = c(TAF2, all_of(travail_menager), Effectifs), 
  by = TAF2, 
  missing = "no",
  statistic = list(all_of(travail_menager) ~ "{p}%", 
                   Effectifs ~ "{n_unweighted}")) %>%
  add_overall(last = T) %>%
  add_p() %>%
  bold_p(t = 0.1)

tabm <- hommes %>%
  as_survey_design(ids = IDENT_MEN, 
                   weights = PONDIND) %>%
  tbl_svysummary(
  include = c(MOCO_DET, all_of(travail_menager), Effectifs),
  by = MOCO_DET, 
  missing = "no",
  statistic = list(all_of(travail_menager) ~ "{p}%", 
                   Effectifs ~ "{n_unweighted}")) %>%
  add_overall(last = T) %>%
  add_p() %>%
  bold_p(t = 0.1)

tabm

tabp <- hommes %>%
  filter(!str_detect(MOCO_DET, "sans enfant")) %>%
  mutate(MOCO_DET = MOCO_DET %>% droplevels()) %>%
  as_survey_design(ids = IDENT_MEN, 
                   weights = PONDIND) %>%
  tbl_svysummary(
    include = c(MOCO_DET, all_of(travail_parental), Effectifs),
    by = MOCO_DET, 
    missing = "no",
    statistic = list(all_of(travail_parental) ~ "{p}%", 
                     Effectifs ~ "{n_unweighted}")) %>%
  add_overall(last = T) %>%
  add_p() %>%
  bold_p(t = 0.1)

tabp



tab$table_styling$spanning_header
tab$table_styling$spanning_header
tab$table_body$p.value
tabprint <- tab$table_body %>%
  mutate(p.value = if_else(p.value < 0.001, 
                           "< 0,001", 
                           round(p.value, 3) %>%
                             as.character() %>%
                             str_replace("\\.", ","))
  ) |>
  select(label, starts_with("stat_"), `p.value`)

names(tabprint) <- c("Tâche", levels(hommes$MOCO_DET), "Ensemble", "p.value")
tabprint
tabprint[c(9:10), c(2,3)] <- "/"

tabprint |>
  flextable() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit() |>
  separate_header(split = "/") |>
  bold(part = "header") |>
  bold(j = c(1, 9)) |> 
  hline(part = "header") |> 
  vline(j = c(1, 8,9)) |>
  hline(i = c(8, 10)) 

tabprint

###############################################################################.
# ANALYSE NIVEAU MENAGE ####
###############################################################################.

travail_domestique <- c("COURSES", "REPASSAGE", "VAISSELLE", "MENAGE",
                        "CUISINEA", "CUISINEB", 
                        "BRICOLAGE", "JARDINAGE", 
                        "AIDEENFANT", "CHANGEENFANT") 



dep_ind <- readRDS("Data_output/DepIndiv.Rds") %>%
  select(IDENT_MEN, NOI, all_of(travail_domestique), all_of(paste0("NB", travail_domestique)))
dep_ind[dep_ind == ""] <- NA
dep_ind <- dep_ind %>%
  filter(if_any(all_of(travail_domestique), ~ !is.na(.)))
probs <- freq(dep_ind$NBCOURSES)


for (var in travail_domestique) {
  nb_var <- paste0("NB", var)
  
  dep_ind <- dep_ind %>%
    mutate(
      !!nb_var := case_when(
        .data[[nb_var]] %in% c("8", "9") ~ NA,
        TRUE ~ .data[[nb_var]]))
 
  probs <- freq(dep_ind[[nb_var]])
  probs <- c(probs$val/100)[1:7]
  
  dep_ind <- dep_ind %>%
    mutate(
      !!nb_var := case_when(
        is.na(.data[[nb_var]]) & .data[[var]] == "2" ~ 0,
        is.na(.data[[nb_var]]) & .data[[var]] %in% c("1", "8", "9") ~ NA,
        # ~ sample(
        #     1:7,
        #     size = 1,
        #     prob = probs
          #),
        TRUE ~ .data[[nb_var]]
      )
    )
}

names(dep_ind)
freq(dep_ind$NBCUISINEA)
freq(dep_ind$AIDEENFANT)
freq(dep_ind$NBAIDEENFANT)
freq(dep_ind$NBCHANGEENFANT)

dep_ind <- dep_ind |>
  mutate(
    NBAIDEENFANT_TOUT = if_else(
      is.na(NBAIDEENFANT) & is.na(NBCHANGEENFANT),
      NA_real_,
      rowSums(
        pick(NBAIDEENFANT, NBCHANGEENFANT),
        na.rm = TRUE
      )
    )
  ) %>%
  mutate(
    AIDEENFANT_TOUT = case_when(
      is.na(NBAIDEENFANT_TOUT) ~ NA,
      NBAIDEENFANT_TOUT > 0 ~ "1", 
      NBAIDEENFANT_TOUT == 0 ~ "2"))

freq(dep_ind$AIDEENFANT_TOUT)
freq(dep_ind$NBAIDEENFANT_TOUT)  
travail_domestique <- c(travail_domestique, "AIDEENFANT_TOUT")

# # Préparer le tableau mixte
# dep_famd <- dep_ind |>
#   mutate(
#     across(all_of(travail_domestique), as.factor),
#     across(
#       all_of(vars_nb),
#       ~ as.numeric(as.character(.x))
#     )
#   )
# 
# # Imputation
# res_famd <- imputeFAMD(
#   dep_famd |>
#     select(all_of(travail_domestique), all_of(vars_nb)),
#   ncp = 2,
#   method = "Regularized"
# )
# 
# dep_famd_imputed <- res_famd$completeObs






summary(dep_ind$NBCOURSES)
summary(dep_ind$NBCHANGEENFANT)

names(dep_ind)
dep_ind <- pad_2digits(dep_ind, "NOI")

dep_ind <- dep_ind %>%
  select(-all_of(travail_domestique))

travail_domestique <- travail_domestique %>%
  str_to_sentence()

travail_domestique[c(9,10, 11, 5,6)] <- c("Aide scolaire aux enfants",
                                      "Soins corporels aux enfants", 
                                      "Aide et soins aux enfants",
                                      "Cuisine du quotidien", 
                                      "Cuisine de récéption") 
travail_domestique

travail_menager <- travail_domestique[-c(9, 10, 11)]
travail_parental <- travail_domestique[c(9, 10, 11)]
names(dep_ind)[-c(1, 2)] <- travail_domestique
names(dep_ind)
dep_ind

familles <- readRDS("Data_output/data_recode/menages_ageminmax.Rds") 
familles <-  familles %>%
  filter(IDENT_MEN %in% dep_ind$IDENT_MEN) %>%
  filter(COUPLE_SEXE == "Couple de sexes différents") %>%
  left_join(dep_ind %>%
              rename_with(~ paste0(.x, "_F"), -c(IDENT_MEN)),
            by = join_by(IDENT_MEN, NOI_F)) %>%
  left_join(dep_ind %>%
              rename_with(~ paste0(.x, "_H"), -c(IDENT_MEN)),
            by = join_by(IDENT_MEN, NOI_H)) 


freq(familles$`Cuisine du quotidien_H`)
freq(familles$`Cuisine du quotidien_F`)

for (var in travail_domestique) {
  
  var_F <- paste0(var, "_F")
  var_H <- paste0(var, "_H")
  var_couple <- paste0(var, "_couple_n")
  var_couple2 <- paste0(var, "_couple")
  
  familles <- familles %>%
    mutate(
      !!var_couple := case_when(
        is.na(.data[[var_F]]) & is.na(.data[[var_H]]) ~ NA_real_,
        is.na(.data[[var_H]]) ~ .data[[var_F]],
        is.na(.data[[var_F]]) ~ -.data[[var_H]],
        TRUE ~ .data[[var_F]] - .data[[var_H]]
      )
    )
  familles <- familles %>%
    mutate(
      !!var_couple2 := case_when(
        .data[[var_F]] == 0 & .data[[var_H]] == 0 ~ "non-réalisée",
        .data[[var_F]] > 0 & .data[[var_H]] == 0 ~ "exclusivement féminine",
        .data[[var_H]] > 0 & .data[[var_F]] == 0 ~ "exclusivement masculine",
        .data[[var_couple]] == 0 ~ "identique",
        .data[[var_couple]] > 0 ~ "dominante féminine",
        .data[[var_couple]] < 0 ~ "dominante masculine") %>%
        fct_relevel("exclusivement féminine", "dominante féminine", "identique", "dominante masculine", "exclusivement masculine",  "non-réalisée")
      ) 
    
}

freq(familles$`Cuisine du quotidien_couple_n`)
freq(familles$`Cuisine du quotidien_couple`)

freq(familles$`Aide et soins aux enfants_couple_n`)
freq(familles$`Aide et soins aux enfants_couple`)

familles <- familles %>%
  filter(str_detect(TDM8_SEXE, "Couple")) %>%
  #group_by(TAF) %>%
  mutate(TDM8_SEXE = TDM8_SEXE %>% 
           droplevels() %>%
           fct_relevel(
             "Couple sans enfant", "Couple avec uniquement enfant(s) du couple",
             "Couple sans enfant du couple, et avec au moins un enfant de la mère",
             "Couple sans enfant du couple, et avec au moins un enfant du père",
             "Couple sans enfant du couple, et avec au moins un enfant de chacun des membres du couple",
             "Couple avec enfant(s) du couple, et avec au moins un enfant de la mère",
             "Couple avec enfant(s) du couple, et avec au moins un enfant du père",
             "Couple avec enfant(s) du couple, et avec au moins un enfant de chacun des membres du couple"
           )) 

familles$SEXEREP
tab <- familles %>%
  rec_SEXE(Var = "SEXEREP",  NewVar = "Réalisation des dépenses courantes") %>%
  mutate(Effectifs = T) %>%
  as_survey_design(weights = PONDMEN) %>%
  tbl_svysummary(
    include = c("TDM8_SEXE", "Réalisation des dépenses courantes", paste0(travail_domestique, "_couple"), Effectifs), 
    by = TDM8_SEXE, 
    missing = "no",
    statistic = list(paste0(travail_domestique, "_couple") ~ "{p}%", 
                     Effectifs ~ "{n_unweighted}")) %>%
  add_overall(last = T) %>%
  add_p()
tab

tabprint <- tab$table_body %>%
  mutate(p.value = if_else(p.value < 0.001, 
                           "< 0,001", 
                           round(p.value, 3) %>%
                             as.character() %>%
                             str_replace("\\.", ","))
  ) |>
  select(label, starts_with("stat_"), `p.value`) %>%
  mutate(label = str_remove(label, "_couple"))

names(tabprint)

names(tabprint) <- c("Tâche (répartition homme-femme)", 
                     levels(familles$TDM8_SEXE) %>%
                       str_replace(",", "/"),
                       "Ensemble", "p.value")
tabprint
#tabprint[c(9:10), c(2,3)] <- "/"


nrow(tabprint)
nmod <- 
ft <- tabprint |>
  flextable() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit() |>
  separate_header(split = "/") |>
  bold(part = "header") |>
  align((1:(nrow(tabprint)-1))[-c(1, seq(4, nrow(tabprint)-2, 7))], 
        j = 1, align = "right") |>
  hline(part = "header") |>
  vline(j = c(1, 9, 10)) |>
  hline(i = c(1, seq(4, nrow(tabprint)-2, 7), nrow(tabprint)-1)) |>
  bold(i = c(1, seq(4, nrow(tabprint)-2, 7), nrow(tabprint)))
ft

doc <- read_docx() |>
  body_add_flextable(ft)

print(doc, target = "Resultats/tableau_repartitions_taches.docx")


## Plot ####
plot_data <- familles %>%
  pivot_longer(
    cols = paste0(travail_domestique, "_couple"),
    names_to = "tache",
    values_to = "repartition"
  ) %>%
  as_survey_design(weights = PONDMEN) %>%
  filter(!is.na(repartition) & repartition != "non-réalisée") %>%
  group_by(tache, TDM8_SEXE, repartition) %>%
  summarise(p = survey_mean(vartype = NULL)) %>%
  ungroup() %>%
  mutate(
    tache = stringr::str_remove(tache, "_couple")
  ) %>%
  # mutate(repartition = as.factor(repartition) %>%
  #          fct_relevel("féminine", "identique", "masculine")) %>%
  mutate(TDM8_enfantcouple = case_when(
    str_detect(TDM8_SEXE, "Couple sans enfant") ~ "Couple sans enfant commun", 
    TRUE ~ "Couple avec enfant(s) commun(s)"
  ), 
  TDM8_enfantpropre = case_when(
    str_detect(TDM8_SEXE, "chacun des membres du couple") ~ "enfant(s) des deux membres du couple", 
    str_detect(TDM8_SEXE, "mère") ~ "un ou des enfant(s) de la mère",
    str_detect(TDM8_SEXE, "père") ~ "un ou des enfant(s) du père",
    TRUE ~ "sans enfant d'autre union"))

freq(dataplot$TDM8_enfantcouple)
freq(dataplot$TDM8_enfantpropre)
freq(plot_data$tache)


levels(plot_data$TDM8_SEXE) <- sapply(
  levels(plot_data$TDM8_SEXE), 
  function(x) {insert_line_breaks(x, 25)}
)

freq(data_plot$TDM8_SEXE)

familles %>%
  filter(!str_detect(TDM8_SEXE, "chacun")) %>%
  filter(TDM8_SEXE != "Couple sans enfant") %>%
  filter(!is.na(`Aide et soins aux enfants_couple`) & 
           `Aide et soins aux enfants_couple` != "non-réalisée") %>%
  nrow()

familles %>%
  filter(!str_detect(TDM8_SEXE, "chacun")) %>%
  filter(TDM8_SEXE != "Couple sans enfant") %>%
  filter(!is.na(`Aide et soins aux enfants_couple`)) %>% 
  as_survey_design(weights = PONDMEN) %>%
  tbl_svysummary(include = c("Aide et soins aux enfants_couple"), 
                 by = TDM8_SEXE)

# Aide et soins aux enfants (scol et soin)
ggplot(plot_data %>%
         filter(!str_detect(TDM8_SEXE, "chacun")) %>%
         filter(tache == "Aide et soins aux enfants") %>%
         filter(TDM8_SEXE != "Couple sans enfant"),
       aes(TDM8_enfantpropre, p, fill = repartition)) +
  geom_col(color = "grey20") +
  geom_text(aes(label = paste0(round(p*100, 0), "%")), 
            position = position_fill(.5), 
            size = 3) +
  scale_y_reverse(labels = scales::percent) +
  coord_flip() +
  labs(x = "Présence d'enfants d'unions anterieures", y = "Pourcentage", fill = "Répartition\ndans le couple") + 
  scale_fill_grey(start = 0.3, end = 0.9, 
                  labels = \(x) stringr::str_wrap(x, width = 15)) +
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, width = 15))+
  facet_wrap(facets = ~TDM8_enfantcouple, ncol = 1, drop = T) +
  theme_tufte() + 
  theme(legend.position = "bottom")


ggplot(plot_data %>%
         filter(!str_detect(TDM8_SEXE, "chacun")) %>%
         filter(tache == "Menage"), 
       aes(TDM8_enfantpropre, p, fill = repartition)) +
  geom_col(color = "grey20") +
  geom_text(aes(label = paste0(round(p*100, 0), "%")), 
            position = position_fill(.5), 
            size = 3) +
  scale_y_reverse(labels = scales::percent) +
  coord_flip() +
  labs(x = "Présence d'enfants d'unions anterieures", y = "Pourcentage", fill = "Répartition\ndans le couple") + 
  scale_fill_grey(start = 0.3, end = 0.9, 
                  labels = \(x) stringr::str_wrap(x, width = 15)) +
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, width = 15))+
  facet_wrap(facets = ~TDM8_enfantcouple, ncol = 1, drop = T) +
  theme_tufte() + 
  theme(legend.position = "bottom")

ggplot(plot_data %>%
         filter(!str_detect(TDM8_SEXE, "chacun")) %>%
         filter(tache == "Courses"), 
       aes(TDM8_enfantpropre, p, fill = repartition)) +
  geom_col(color = "grey20") +
  geom_text(aes(label = paste0(round(p*100, 0), "%")), 
            position = position_fill(.5), 
            size = 3) +
  scale_y_reverse(labels = scales::percent) +
  coord_flip() +
  labs(x = "Présence d'enfants d'unions anterieures", y = "Pourcentage", fill = "Répartition\ndans le couple") + 
  scale_fill_grey(start = 0.3, end = 0.9, 
                  labels = \(x) stringr::str_wrap(x, width = 15)) +
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, width = 15))+
  facet_wrap(facets = ~TDM8_enfantcouple, ncol = 1, drop = T) +
  theme_tufte() + 
  theme(legend.position = "bottom")

  

ggplot(plot_data %>%
         filter(!str_detect(TDM8_SEXE, "chacun")) %>%
         filter(tache == "Aide scolaire aux enfants") %>%
         filter(TDM8_SEXE != "Couple sans enfant"),
       aes(TDM8_SEXE, p, fill = repartition)) +
  geom_col(color = "grey20") +
  geom_text(aes(label = paste0(round(p*100, 0), "%")), 
            position = position_fill(.5), 
            size = 3)+
  #facet_wrap(~tache) +
  scale_y_reverse(labels = scales::percent) +
  coord_flip() +
  labs(x = NULL, y = "Pourcentage", fill = "Répartition dans\nle couple") + 
  scale_fill_grey(start = 0.5, end = 1) +
  theme_tufte() + 
  theme(legend.position = "bottom")


ggplot(plot_data %>%
         filter(!str_detect(TDM8_SEXE, "chacun")) %>%
         filter(tache %in% travail_menager)) +
       aes(TDM8_SEXE, p, fill = repartition) +
  geom_col(color = "grey20") +
  geom_text(aes(label = paste0(round(p*100, 0), "%")), 
            position = position_fill(.5), 
            size = 3)+
  facet_wrap(~tache, ncol = 2) +
  scale_y_reverse(labels = scales::percent) +
  coord_flip() +
  labs(x = NULL, y = "Pourcentage", fill = "Répartition\ndans le couple") + 
  scale_fill_grey(start = 0.5, end = 0.9, 
                  labels = \(x) stringr::str_wrap(x, width = 15)) +
  theme_tufte() + 
  theme(legend.position = "bottom")

ggplot(plot_data %>%
         filter(!str_detect(TDM8_SEXE, "chacun")) %>%
         filter(tache == "Menage")) +
  aes(TDM8_enfantpropre, p, fill = repartition) +
  geom_col(color = "grey20") +
  geom_text(aes(label = paste0(round(p*100, 0), "%")), 
            position = position_fill(.5), 
            size = 3)+
  #facet_wrap(~tache) +
  scale_y_reverse(labels = scales::percent) +
  coord_flip() +
  facet_wrap(facets = ~TDM8_enfantcouple, ncol = 1, drop = T) +
  labs(x = NULL, y = "Pourcentage", fill = "Répartition\ndans le couple") + 
  scale_fill_grey(start = 0.3, end = 0.9, 
                  labels = \(x) stringr::str_wrap(x, width = 15)) +
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, width = 15))+
  theme_tufte() + 
  theme(legend.position = "bottom")

freq(familles$TAF)

### Fémininsation dépenses et courses ####
prop(table(familles$Courses_couple_n, familles$SEXEREP))

familles <- familles |>
  mutate(
    ARRANGEMENT_COURSES_DEPENSES = case_when(
      Courses_couple == "féminine" & SEXEREP == 2 ~ "Féminisation courses et dépenses",
      Courses_couple == "féminine" & SEXEREP == 1 ~ "Courses féminines / dépenses masculines",
      Courses_couple == "masculine" & SEXEREP == 1 ~ "Masculinisation courses et dépenses",
      Courses_couple == "masculine" & SEXEREP == 2 ~ "Courses masculines / dépenses féminines",
      Courses_couple == "identique" & SEXEREP == 2 ~ "Courses partagées / dépenses féminines",
      Courses_couple == "identique" & SEXEREP == 1 ~ "Courses partagées / dépenses masculines",
      
      TRUE ~ NA_character_
    )
  )

familles |>
  as_survey_design(weights = PONDMEN) |>
  mutate(TDM8_SEXE = droplevels(TDM8_SEXE)) %>%
  tbl_svysummary(
    by = TDM8_SEXE,
    include = c(ARRANGEMENT_COURSES_DEPENSES, TDM8_SEXE),
    statistic = all_continuous2() ~ "{mean} ({sd})",
    digits = all_continuous2() ~ 1,
    missing = "no"
  ) %>%
  add_overall(last = T)





## Familles reecomp ACM travail domestique 
famillesrecomp <- familles %>%
  filter(str_detect(TAF, "Famille recomposée"))
familles$COUPL
d_acm <- familles %>% 
  #rename(DNIVIE = "DNIVIE2") %>%
  select(
    ends_with("couple_n"), 
    "SEXEREP")  %>%
  mutate(SEXEREP = case_when(
    SEXEREP == 1 ~ -3, 
    SEXEREP == 2 ~ 3
  ))


names(d_acm)


lapply(d_acm, freq)

# Vaiables supplémentaires 

d_acm_sup <- familles %>%
  select(n_RevenusContribF_cut, NIVIEcut, n_FractionClasse,
         NENFANTS, TYPMEN, TDM8, TDM8_SEXE, TAF) %>%
  mutate(TDM8 = as.factor(TDM8), 
         TDM8_SEXE = as.factor(TDM8_SEXE))

lapply(d_acm_sup, class)

# On met la variable de poids à l'echelle 
summary(familles$PONDMEN)
d_acm$poids <- familles$PONDMEN/mean(familles$PONDMEN)

poidsACMspe <- d_acm$poids

d_acm <- d_acm %>% select(-poids)



# PCA 

library(FactoMineR)
require(missMDA)

nb <- estim_ncpPCA(d_acm,ncp.min=0,ncp.max=5,method.cv="Kfold",nbsim=50)
d_acm_imputed <- imputePCA(d_acm, ncp=nb$ncp)

d_acp <- cbind(
  d_acm_imputed$completeObs,
  d_acm_sup
)

res.pca <- PCA(
  d_acp,
  scale.unit = TRUE,
  row.w = poidsACMspe,
  quali.sup = (ncol(d_acm_imputed$completeObs) + 1):ncol(d_acp),
  graph = FALSE
)
explor(res.pca)

# Inertie cumulée
eig <- res.pca$eig
cumsum(eig[, 2]) 

# Nombre d'axes à conserver
ncp <- which(cumsum(eig[, 2]) >= 80)[1]
ncp <- 5
# Coordonnées individuelles
coord <- res.pca$ind$coord[, 1:ncp]

res.cah <- HCPC(
  res.pca,
  nb.clust = -1,
  consol = TRUE,
  graph = TRUE
)

data_cah <- d_acp |>
  mutate(
    CLASSE_CAH = factor(res.cah$data.clust$clust)
  )

data_cah$poidsACMspe <- poidsACMspe
data_cah |>
  as_survey_design(weights = poidsACMspe) |>
  tbl_svysummary(
    by = CLASSE_CAH,
    statistic = all_continuous2() ~ "{mean} ({sd})",
    digits = all_continuous2() ~ 1,
    missing = "no"
  ) %>%
  add_overall(last = T)

data_cah$CLASSE_CAH_rec <- data_cah$CLASSE_CAH |>
  fct_recode(
    "Ensemble partagé" = "1",
    "Taches masculines, féminines, et partagées" = "2",
    "Travail domestique féminin, gestion de l'argent masculine" = "3",
    "Travail domestique et gestion de l'argent féminine" = "4"
  )




data_cah |>
  as_survey_design(weights = poidsACMspe) |>
  mutate(TDM8_SEXE = droplevels(TDM8_SEXE)) %>%
  tbl_svysummary(
    by = TDM8_SEXE,
    include = c(CLASSE_CAH_rec, TDM8_SEXE),
    statistic = all_continuous2() ~ "{mean} ({sd})",
    digits = all_continuous2() ~ 1,
    missing = "no"
  ) %>%
  add_overall(last = T)

acp_spe <- PCA(
  d_acm,
  scale.unit = TRUE,
  row.w = poidsACMspe,
  graph = FALSE
)



d_acm <- d_acm %>% 
  mutate_if(is.factor,
            as.numeric)


liste_moda <- getindexcat(as.data.frame(d_acm))
liste_moda

index_modasup <- which(str_ends(liste_moda, ".NA"))



# numéros d'index des modalités "vide"
index_modasup
liste_moda[index_modasup]
freq(familles$SITUA_F)

# Réalisation de l'ACM spé ----

acm_spe <- speMCA(as.data.frame(d_acm), 
                  #excl = index_modasup,
                  row.w = poidsACMspe)

acm_spe$supv <- speMCA_varsup(acm_spe, as.data.frame(d_acm_sup))

explor(acm_spe)

library(explor)
explor(acm_spe)

class(acm_spe)
class(acm_sup)

acm_sup <- speMCA_varsup(acm_spe, d_acm_sup %>%
                           as.data.frame())
explor()

library(ggplot2)

# Coordonnées des individus sur les axes 1 et 2
coord_ind <- as.data.frame(acm_spe$ind$coord)
names(coord_ind)
# Ajouter la variable illustrative
coord_ind <- cbind(coord_ind, d_acm_sup)
insert_line_breaks()
d_acm_sup$TDM8_SEXE
ggplot(coord_ind, aes(x = Dim.1, y = Dim.2, colour = TDM8_SEXE)) +
  geom_point(alpha = 0.5, size = 1.5) +
  stat_ellipse(
    aes(group = TDM8_SEXE),
    linewidth = 0.8,
    level = 0.50
  ) +
  theme_minimal() +
  labs(
    x = "Axe 1",
    y = "Axe 2",
    colour = "Sexe"
  ) +
  coord_equal()




# tbl_summary(
#   data = adultes %>%
#     filter(SEXE == "2"), 
#   include = c(MOCO_DET_SEXE, all_of(travail_domestique)),
#   by = MOCO_DET_SEXE, 
#   missing = "no"
# )
# 
# 
# tbl_summary(
#   data = adultes %>%
#     filter(SEXE == "1"), 
#   include = c(MOCO_DET_SEXE, all_of(travail_domestique)),
#   by = MOCO_DET_SEXE, 
#   missing = "no"
# )
# 
# 
# 
# 
# 
# # dONN2ES SUR LES COUPLES 
# familles <- readRDS("Data_output/data_recode/menages_ageminmax.Rds") 
#   #filter(TYPMEN5 %in% c("Couple avec au moins un enfant", "Famille monoparentale"))
# dim(familles)
# 
# 
# 
# # Données sur les individus  
# parents <- readRDS("Data_output/parents.Rds") %>%
#   filter(n_IdentIndiv %in% c(familles$n_IdentIndiv_F, familles$n_IdentIndiv_H)) %>%
#   left_join(familles %>%
#               mutate(var = case_when(
#                 n_TYPMEN_new == "Traditionnelle" ~ "Mère et père en couple traditionnel", 
#                 n_TYPMEN_new == "Recomposée" & n_TYPMEN_sexe == "Mère et père en couple" ~ "Mère et père en couple recomposé", 
#                 n_TYPMEN_new == "Recomposée" & n_TYPMEN_sexe == "Mère en couple" ~ "Mère en couple recomposé", 
#                 n_TYPMEN_new == "Recomposée" & n_TYPMEN_sexe == "Père en couple" ~ "Père en couple recomposé", 
#                 n_TYPMEN_new == "Autre" ~ "Autre",
#                 TRUE ~ n_TYPMEN_sexe),) %>%
#               select(IDENT_MEN, n_TYPMEN_new, var), 
#             by = "IDENT_MEN") %>%
#   left_join(dep_ind, by = "n_IdentIndiv") 
# # Modules sur le W domestique qui n'est posé qu'à la moitiée de l'échantillon de ménage, (FA de numéro pairs, mais on a pas cet identifiant, donc on )
# freq(parents$n_TYPMEN_new)
# freq(parents$var)
# parents <- parents %>%
#   filter(eval(parse(text = paste0("`", 
#                                   travail_domestique, 
#                                   "` != ''", 
#                                   collapse = " | ")))) %>%
#   mutate_at(.vars = vars(all_of(travail_domestique)), 
#             .funs = function(x){
#               x %>%
#                 fct_recode(
#                   NULL = "", 
#                   "Oui" = "1", 
#                   "Non" = "2", 
#                   NULL = "8", 
#                   NULL = "9") %>%
#                 as.character()
#             })
# 
# summary(parents$PONDIND)
# parents$PONDIND <- parents$PONDIND/mean(parents$PONDIND)
# freq(parents$n_BeauxEnfantsHD)
# freq(parents$`Aide scolaire aux enfants`)
# 
# 
# 
# #levels(tab$n_BeauxEnfantsMen) <- c("Parent fam rec", "Beau-Parent", "Parent fam trad")
# data <- parents %>%
#   filter(n_TYPMEN_new %in% c("Monoparentale", "Traditionnelle", "Recomposée")) %>%
#   mutate(n_BeauxEnfantsMen = case_when(
#     is.na(n_BeauxEnfantsHD) ~ "Parent fam trad", 
#     n_BeauxEnfantsMen ~ "Beau parent", 
#     TRUE ~ "Parent fam rec"
#   )) %>%
#   rec_SEXE() %>%
#   mutate(n_TYPMEN_new = n_TYPMEN_new %>% 
#            droplevels()) %>%
#   as_survey_design(weights = PONDIND)
# 
# parents$PONDIND <- parents$PONDIND/mean(parents$PONDIND)
# 
# tab <- tbl_strata(
#   data = data, 
#   strata = SEXE, 
#   .tbl_fun =
#     ~ .x %>%
#     mutate(Effectifs = "1") %>%
#     tbl_svysummary(by = n_TYPMEN_new, 
#                    include = c(travail_domestique, "Effectifs"),
#                    missing = "no", 
#                    type = list(c(travail_domestique, "Effectifs") ~ "dichotomous"), 
#                    statistic = list(all_dichotomous() ~ "{p}", 
#                                     Effectifs ~ "{N_unweighted}"),
#                    value = list(travail_domestique ~ "Oui", 
#                                 Effectifs ~ "1")
#                    ) %>%
#     add_p()%>%
#     #add_difference() %>%
#     #add_overall(last = T) %>%
#     add_stat_label(label = list(all_dichotomous() ~ "", 
#                                 Effectifs ~ "(non-pondérés)")) %>%
#     modify_header(all_stat_cols() ~ "**{level}**\n({style_percent(p)}%)", 
#                   label ~ ""),
#   .header = "**{strata}**\n({style_percent(p)}%)") 
# 
# tab
# 
# margev <- data %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(include = c(travail_domestique, "Effectifs"),
#                  missing = "no",  
#                  type = list(c(travail_domestique, Effectifs) ~ "dichotomous"), 
#                  statistic = list(all_dichotomous() ~ "{p}", 
#                                   Effectifs ~ "{n_unweighted}"),
#                  value = list(travail_domestique ~ "Oui", 
#                               Effectifs ~ "1")
#     ) %>%
#   
#   add_stat_label(label = list(all_dichotomous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**Ensemble**", 
#                 label = "")
#   
# margev
# 
# 
# tab <- tbl_merge(list(tab, margev), 
#           tab_spanner = FALSE)
# tab          
# 
# saveTableau(tab, 
#             type = "tab", 
#             label = "Wdom_typefam_sexe", 
#             description = "Travail domestique réalisé en fonction du type de famille et du sexe de l'individu",
#             n = margev$N, 
#             champ = "Individus adultes agés de 25 à 65 ans ou en couple avec un adulte agé de 25 à 65 ans, formant des ménages ordinaires avec au moins un enfant.", 
#             ponderation = T)
# 
# 
# 
# 
# # Tableaux parents dans différentes familles 
# freq(data$variables$n_EnfantsMen)
# table(data$variables$n_EnfantsMen, data$variables$n_TYPMEN_new, useNA = "ifany")
# 
# data2 <- parents %>%
#   mutate(n_ParentTypFam = case_when(
#     n_TYPMEN_new == "Traditionnelle" ~ "Parent en famille traditionnelle", 
#     n_TYPMEN_new == "Monoparentale" ~ "Parent en famille monoparentale",
#     n_TYPMEN_new == "Recomposée" & n_EnfantsMen ~ "Parent en famille recomposée", 
#     n_TYPMEN_new == "Recomposée" & !n_EnfantsMen ~ "Beau-parent sans enfants en famille recomposée")) %>%
#   mutate(n_EnfantsMen = case_when(
#     n_EnfantsMen ~ "Parent", 
#     !n_EnfantsMen | is.na(n_EnfantsMen) ~ "Adulte sans enfants"
#   )) %>%
#   filter(n_EnfantsMen == "Parent") %>%
#   mutate(n_TYPMEN_new  = n_TYPMEN_new %>% as.factor() %>%droplevels())
# 
# data2$PONDIND <- data2$PONDIND/mean(data2$PONDIND)
# 
# tab <- data2 %>%
#   as_survey_design(weights = PONDIND) %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(by = n_TYPMEN_new, 
#                   include = c(travail_domestique, "Effectifs"),
#                   missing = "no", 
#                   type = list(everything() ~ "dichotomous"), 
#                   statistic= list(travail_domestique ~ "{p}", 
#                                   Effectifs ~ "{N_unweighted}"),
#                    value = list(everything() ~ "Oui", 
#                                 Effectifs ~ "1")) %>%
#   modify_header(all_stat_cols() ~ "**{level}**\n({style_percent(p)}%)", 
#                 label ~ "") %>%
#   add_overall(last = T, col_label = "**Ensemble**") %>%
#   add_p() %>%
#   add_stat_label(label = list(all_dichotomous() ~ " %", 
#                               Effectifs ~ "(non-pondérés)")) 
# 
# 
# tab
# 
# list.files("Resultats")
# saveTableau(tableau = tab,
#             type = "tab", 
#             label = "Wdom_parents", 
#             description = "Travail domestique des parent en fonction de la configuration familiale du ménage", 
#             champ = "Parents agés de 25 à 65 ans ou en couple avec un adulte agé de 25 à 65 ans, formant des ménages ordinaires et vivant avec au moins un de leurs enfants", 
#             ponderation = T,
#             n = tab$N)
# 
# ## Tableau prent dans les différentes configurations parentales 
# 
# freq(data$variables$n_EnfantsMen)
# table(data$variables$n_EnfantsMen, data$variables$n_TYPMEN_new, useNA = "ifany")
# 
# data2 <- parents %>%
#   mutate(n_ParentTypFam = case_when(
#     n_TYPMEN_new == "Traditionnelle" ~ "Parent en famille traditionnelle", 
#     n_TYPMEN_new == "Monoparentale" ~ "Parent en famille monoparentale",
#     n_TYPMEN_new == "Recomposée" & n_EnfantsMen ~ "Parent en famille recomposée", 
#     n_TYPMEN_new == "Recomposée" & !n_EnfantsMen ~ "Beau-parent sans enfants en famille recomposée")) %>%
#   mutate(n_EnfantsMen = case_when(
#     n_EnfantsMen ~ "Parent", 
#     !n_EnfantsMen | is.na(n_EnfantsMen) ~ "Adulte sans enfants"
#   )) %>%
#   filter(n_EnfantsMen == "Parent") %>%
#   #filter(n_TYPMEN_new != "Autre") %>%
#   mutate(var  = var %>% as.factor() %>%droplevels())
# 
# data2$PONDIND <- data2$PONDIND/mean(data2$PONDIND)
# 
# tab <- data2 %>%
#   filter(SEXE == "2") %>%
#   filter(str_detect(var, "mère") | str_detect(var, "Mère") ) %>%
#   mutate(var = droplevels(var)) %>%
#   as_survey_design(weights = PONDIND) %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(by = var, 
#                  include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list(everything() ~ "dichotomous"), 
#                  statistic= list(travail_domestique ~ "{p}", 
#                                  Effectifs ~ "{N_unweighted}"),
#                  value = list(everything() ~ "Oui", 
#                               Effectifs ~ "1")) %>%
#   modify_header(all_stat_cols() ~ "**{level}**\n({style_percent(p)}%)", 
#                 label ~ "") %>%
#   add_overall(last = T, col_label = "**Ensemble**") %>%
#   add_p() %>%
#   add_stat_label(label = list(all_dichotomous() ~ " %", 
#                               Effectifs ~ "(non-pondérés)")) 
# 
# 
# tab
# 
# list.files("Resultats")
# saveTableau(tableau = tab,
#             type = "tab", 
#             label = "Wdom_parentsconfig", 
#             description = "Travail domestique des parent en fonction de la configuration familiale du ménage", 
#             champ = "Parentx agés de 25 à 65 ans ou en couple avec un adulte agé de 25 à 65 ans, formant des ménages ordinaires et vivant avec au moins un de leurs enfants", 
#             ponderation = T,
#             n = tab$N)
#             
# # Tableau beaux-pères, belles-mpères, pères, mères ##############################
# freq(parents$n_EnfantsMen)
# 
# ## Données ####
# ### Données adultes recomposées ####
# data_recomp <- parents %>%
#   filter(n_TYPMEN_new == "Recomposée")
# data_recomp$PONDIND <- data_recomp$PONDIND/mean(data_recomp$PONDIND)
# 
# ### Données parents ####
# data_parents <- parents %>%
#   filter(n_TYPMEN_new == "Recomposée" & n_EnfantsMen) %>%
#   rec_SEXE() %>%
#   mutate(SEXE = SEXE %>%
#            fct_recode(
#              "Mère" = "Femme",
#              "Père" = "Homme"))
# freq(data_parents$SEXE)
# summary(data_parents$PONDMEN)
# data_parents$PONDMEN <- data_parents$PONDMEN/mean(data_parents$PONDMEN)
#   
# ### Données beaux parents ####
# data_beauxparents <- parents %>%
#   filter(n_TYPMEN_new == "Recomposée" & n_BeauxEnfantsMen) %>%
#   rec_SEXE() %>%
#   mutate(SEXE = SEXE %>%
#            fct_recode(
#              "Belle-mère" = "Femme",
#              "Beau-père" = "Homme"))
# freq(data_beauxparents$SEXE) 
# summary(data_beauxparents$PONDMEN)
# data_beauxparents$PONDMEN <- data_beauxparents$PONDMEN/mean(data_beauxparents$PONDMEN)
# 
# ## Tableaux croisés #####
# 
# tab <- data_recomp %>%
#   rec_SEXE() %>%
#   mutate(n_Enfants = case_when(
#     n_EnfantsMen & n_BeauxEnfantsMen ~ "Avec enfants et beaux-enfants",
#     n_EnfantsMen ~ "Avec enfants",
#     n_BeauxEnfantsMen ~ "Avec beaux-enfants")) %>%
#   # mutate(n_Enfants = n_Enfants %>%
#   #          )
#   as_survey_design(weights = PONDIND) %>%
#   tbl_strata(
#     strata = "SEXE",
#     .tbl_fun =
#       ~ .x %>%
#       mutate(Effectifs = "1") %>%
#       tbl_svysummary(by = n_Enfants,
#                      include = c(travail_domestique, "Effectifs"),
#                      missing = "no",
#                      type = list(c(travail_domestique, "Effectifs") ~ "dichotomous"),
#                      statistic = list(all_dichotomous() ~ "{p}",
#                                       Effectifs ~ "{N_unweighted}"),
#                      value = list(travail_domestique ~ "Oui", 
#                                   Effectifs ~ "1")
#       ) %>%
#       add_p()%>%
#       #add_difference() %>%
#       #add_overall(last = T) %>%
#       add_stat_label(label = list(all_dichotomous() ~ "",
#                                   Effectifs ~ "(non-pondérés)")) %>%
#       modify_header(all_stat_cols() ~ "**{level}**\n({style_percent(p)}%)",
#                     label ~ ""),
#     .header = "**{strata}**\n({style_percent(p)}%)")
# tab
# 
# ### tableau parents #####
# tab1 <- data_parents %>%
#   as_survey_design(weights = PONDMEN) %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(by = SEXE, 
#                  include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list(everything() ~ "dichotomous"), 
#                  statistic= list(travail_domestique ~ "{p}", 
#                                  Effectifs ~ "{N_unweighted}"),
#                  value = list(everything() ~ "Oui", 
#                               Effectifs = "1")) %>%
#   #add_overall(last = T) %>%
#   add_p() %>%
#   add_stat_label(label = list(all_dichotomous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**{level}** ({style_percent(p)}%)") 
# tab1
# 
# ### tableau beaux parents ####
# 
# tab2 <- data_beauxparents %>%
#   as_survey_design(weights = PONDMEN) %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(by = SEXE, 
#                  include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list(everything() ~ "dichotomous"), 
#                  statistic= list(travail_domestique ~ "{p}", 
#                                  Effectifs ~ "{N_unweighted}"),
#                  value = list(everything() ~ "Oui", 
#                               Effectifs = "1")) %>%
#   #add_overall(last = T) %>%
#   add_p() %>%
#   add_stat_label(label = list(all_dichotomous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**{level}** ({style_percent(p)}%)") 
# tab2
# 
# ### Marge verticale ####
# 
# margev <- data_recomp %>%
#   as_survey_design(weights = PONDMEN) %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list(everything() ~ "dichotomous"), 
#                  statistic= list(travail_domestique ~ "{p}", 
#                                  Effectifs ~ "{N_unweighted}"),
#                  value = list(everything() ~ "Oui", 
#                               Effectifs ~ "1")) %>%
#   add_stat_label(label = list(all_dichotomous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**{level}** ({style_percent(p)}%)") 
# margev
# 
# # calcul % des parents et beaux parents 
# #P
# f_parents <- wtd.table(data_recomp$n_EnfantsMen, 
#                        weights = data_recomp$PONDMEN) %>%
#   as.data.frame() 
# f_parents <- f_parents %>%
#   mutate(Prop = round((Freq/sum(f_parents$Freq))*100, 0))
# f_parents
# 
# # BP
# f_bp <- wtd.table(data_recomp$n_BeauxEnfantsMen, 
#                        weights = data_recomp$PONDMEN) %>%
#   as.data.frame() 
# f_bp <- f_bp %>%
#   mutate(Prop = round((Freq/sum(f_parents$Freq))*100, 0))
# f_bp
# 
# tab3 <- tbl_merge(list(tab1, tab2, margev), 
#           tab_spanner = c(paste0("**Parents** (", f_parents$Prop[2], "%)"), 
#                           paste0("**Beaux-parents** (", f_bp$Prop[2], "%)"), 
#                           NA))
# tab3
# ### Enregistrement ####
# list.files("Resultats")
# saveTableau(tableau = tab3, 
#             type = "tab", 
#             label = "Wdom_PBP_sexe", 
#             description = "Travail domestique réalisé en fonction du statut parental et du sexe", 
#             ponderation = T, 
#             champ = "Individus adultes agés de 25 à 65 ans ou en couple avec un adulte agé de 25 à 65 ans, formant des ménages ordinaires recomposés", 
#             n = nrow(data_recomp))
# 
# 
# 
# 
# 
# ## Regression avec effet fixe du ménage ########################################
# 
# ### Données finales sur lesquelles on fait les regressions######################
# 
# data0 <- parents 
# freq(data0$n_TYPMEN_new)
# data0 <- data0 %>%
#   rec_SEXE() %>%
#   filter(n_TYPMEN_new %in% c("Traditionnelle", "Recomposée")) %>%
#   mutate(n_TYPMEN_new = n_TYPMEN_new %>% droplevels()) %>%
#   mutate_at(.vars = travail_domestique, 
#             .funs = function(x){
#               if_else(x == "Oui", 1, 0)
#             }) %>%
#   mutate_at(.vars = c("n_EnfantsMen", "n_BeauxEnfantsMen"), 
#             .funs = function(x){
#               if_else(x, "Oui", "Non") %>%
#                 as_factor() %>%
#                 fct_relevel("Oui")
#             })
#             
# 
# data0$n_BeauxEnfantsMen
# data0$SEXE
# ### regression #################################################################
# 
# ## Régressions revenus HF sur tous les postes budgétaires #######################
# row.names(freq(data0$Vaisselle))
# names(data0)
# lapply(travail_domestique, function(x){
#   barplot(freq(data0[[x]])$n,
#           names.arg=row.names(freq(data0[[x]])),
#   main = x)
#   })
# 
# # Installer et charger le package fixest si nécessaire
# #install.packages("fixest")
# #library(fixest)
# # 
# # # Modèle avec fixest
# # model <- glm(Menage ~ n_EnfantsMen:SEXE + n_BeauxEnfantsMen:SEXE,
# #                data=data0,
# #                weights = data0$PONDIND, 
# #                family = "quasibinomial")
# # 
# # # Résumé du modèle
# # summary(model)
# 
# 
# ### Regression simple sans interactions ####
# # create regression function
# # fitreg <- function(x){ 
# #   feglm.fit(get(x) ~ n_EnfantsMen*SEXE + n_BeauxEnfantsMen*SEXE | IDENT_MEN,
# #           data=data0,
# #           weights = data0$PONDIND, 
# #           family = "quasibinomial")}
# # 
# # 
# # # on applique 
# # results <- lapply(travail_domestique, fitreg)
# # names(results) <- travail_domestique
# # 
# # ggcoef_compare(results)
# 
# 
# # On regarder les résidus 
# lapply(varlist, function(x) {
#   plot(density(residuals(results[[x]])), 
#        main = x)})
# Sys.sleep((1/60)*2)
# 
# 
# 
# 
# 
# # MEME CHOSE VERSION NOMBRE DE JOURS ###########################################
# 
# 
# 
# # Données ur le travail domestique
# travail_domestique <- c("AIDEENFANT", "BRICOLAGE", "CHANGEENFANT", 
#                         "COURSES", "CUISINEA", "CUISINEB", "MENAGE", 
#                         "JARDINAGE", "REPASSAGE", "VAISSELLE")
# travail_domestique <- paste0("NB", travail_domestique)
# 
# dep_ind <- readRDS("Data_output/DepIndiv.Rds") %>%
#   var_IDENTIFIANT(IdentIndiv = "NOI", IdentMenage = "IDENT_MEN", 
#                   NewVarName = "n_IdentIndiv") %>%
#   select(n_IdentIndiv, all_of(travail_domestique))
# 
# travail_domestique <- travail_domestique %>%
#   str_remove("NB") %>%
#   str_to_sentence()
# travail_domestique
# travail_domestique[c(1,3, 5,6)] <- c("Aide scolaire aux enfants",
#                                      "Habillage des enfants", 
#                                      "Cuisine du quotidien", 
#                                      "Cuisine de récéption")
# 
# names(dep_ind)[-1] <- travail_domestique
# 
# 
# 
# # Données sur les individus  
# parents <- parents  %>%
#   rename_at(.vars = vars(travail_domestique), 
#             .funs = function(x){paste0("I_", x)
#             })
# names(parents)
# freq(parents$I_Menage)
# parents <- parents %>%
#   left_join(dep_ind, by = "n_IdentIndiv") 
# freq(parents$Menage)
# for(k in travail_domestique){
#   parents[, k][
#     (parents[[paste0("I_", k)]] == "Non" 
#       & !is.na(parents[[paste0("I_", k)]]) 
#       & (parents[[k]] == 9 | is.na(parents[[k]]))), 
#     ] <- 0
# }
# 
# freq(parents$`Habillage des enfants`)
# parents <- parents %>%
#   mutate_at(.vars = vars(travail_domestique), 
#             .funs = function(x){
#               case_when(x == 9  ~ NA, 
#                         TRUE ~ x)})
# 
# summary(parents$PONDIND)
# parents$PONDIND <- parents$PONDIND/mean(parents$PONDIND)
# freq(parents$n_BeauxEnfantsHD)
# freq(parents$`Aide scolaire aux enfants`)
# freq(parents$Menage)
# summary(parents$Menage)
# 
# #levels(tab$n_BeauxEnfantsMen) <- c("Parent fam rec", "Beau-Parent", "Parent fam trad")
# data <- parents %>%
#   mutate(n_BeauxEnfantsMen = case_when(
#     is.na(n_BeauxEnfantsHD) ~ "Parent fam trad", 
#     n_BeauxEnfantsMen ~ "Beau parent", 
#     TRUE ~ "Parent fam rec"
#   )) %>%
#   rec_SEXE() %>%
#   mutate(n_TYPMEN_new = n_TYPMEN_new %>% 
#            droplevels()) %>%
#   as_survey_design(weights = PONDIND)
# 
# tab <- tbl_strata(
#   data = data, 
#   strata = SEXE, 
#   .tbl_fun =
#     ~ .x %>%
#     mutate(Effectifs = "1") %>%
#     tbl_svysummary(by = n_TYPMEN_new, 
#                    include = c(travail_domestique, "Effectifs"),
#                    missing = "no", 
#                    value = list(Effectifs ~ "1"), 
#                    type = list("Effectifs" ~ "dichotomous", 
#                                travail_domestique ~ "continuous"), 
#                    statistic = list(all_continuous() ~ "{mean}", 
#                                     Effectifs ~ "{N_unweighted}")
#     ) %>%
#     add_p()%>%
#     #add_difference() %>%
#     #add_overall(last = T) %>%
#     add_stat_label(label = list(all_continuous() ~ "", 
#                                 Effectifs ~ "(non-pondérés)")) %>%
#     modify_header(all_stat_cols() ~ "**{level}**\n({style_percent(p)}%)", 
#                   label ~ ""),
#   .header = "**{strata}**\n({style_percent(p)}%)") 
# 
# tab
# margev <- data %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list("Effectifs" ~ "dichotomous", 
#                              travail_domestique ~ "continuous"), 
#                  value = list(Effectifs ~ "1"), 
#                  statistic = list(all_continuous() ~ "{mean}", 
#                                   Effectifs ~ "{N_unweighted}")
#   ) %>%
#   #add_difference() %>%
#   #add_overall(last = T) %>%
#   add_stat_label(label = list(all_continuous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**{level}**\n({style_percent(p)}%)", 
#                 label ~ "")
# margev
# margev$table_body$label <- c(travail_domestique, "Effectifs")
# 
# 
# tab <- tbl_merge(list(tab, margev), 
#                  tab_spanner = FALSE)
# tab          
# 
# saveTableau(tab, 
#             type = "tab", 
#             label = "Wdom_typefam_sexe_nbjours", 
#             description = "Travail domestique réalisé en fonction du type de famille et du sexe de l'individu",
#             n = margev$N, 
#             champ = "Individus adultes agés de 25 à 65 ans ou en couple avec un adulte agé de 25 à 65 ans, formant des ménages ordinaires avec au moins un enfant.", 
#             ponderation = T)
# 
# 
# 
# 
# # Tableaux beaux-parents vs parents 
# freq(data$variables$n_EnfantsMen)
# table(data$variables$n_EnfantsMen, data$variables$n_TYPMEN_new, useNA = "ifany")
# 
# data2 <- parents %>%
#   mutate(n_ParentTypFam = case_when(
#     n_TYPMEN_new == "Traditionnelle" ~ "Parent en famille traditionnelle", 
#     n_TYPMEN_new == "Monoparentale" ~ "Parent en famille monoparentale",
#     n_TYPMEN_new == "Recomposée" & n_EnfantsMen ~ "Parent en famille recomposée", 
#     n_TYPMEN_new == "Recomposée" & !n_EnfantsMen ~ "Beau-parent sans enfants en famille recomposée")) %>%
#   as_survey_design(weights = PONDMEN)
# 
# 
# 
# tab <- data2 %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(by = n_ParentTypFam, 
#                  include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list(everything() ~ "continuous", 
#                              Effectifs ~ "dichotomous"), 
#                  statistic= list(travail_domestique ~ "{mean}", 
#                                  Effectifs ~ "{N_unweighted}"),
#                  value = list(everything() ~ "Oui", 
#                               Effectifs ~ "1")) %>%
#   add_overall(last = T) %>%
#   add_p() %>%
#   add_stat_label(label = list(all_continuous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**{level}**\n({style_percent(p)}%)", 
#                 label ~ "")
# 
# 
# tab$table_body$label <- c(travail_domestique, "Effectifs")
# tab
# list.files("Resultats")
# saveTableau(tableau = tab,
#             type = "tab", 
#             label = "Wdom_parents_beauxparents_nbjours", 
#             description = "Travail domestique en fonction du rôle familial", 
#             champ = "Individus adultes agés de 25 à 65 ans ou en couple avec un adulte agé de 25 à 65 ans, formant des ménages ordinaires avec au moins un enfant", 
#             ponderation = T,
#             n = tab$N)
# 
# # Tableau beaux-pères, belles-mpères, pères, mères ##############################
# freq(parents$n_EnfantsMen)
# 
# ## Données ####
# ### Données adultes recomposées ####
# data_recomp <- parents %>%
#   filter(n_TYPMEN_new == "Recomposée")
# data_recomp$PONDMEN <- data_recomp$PONDMEN/mean(data_recomp$PONDMEN)
# 
# ### Données parents ####
# data_parents <- parents %>%
#   filter(n_TYPMEN_new == "Recomposée" & n_EnfantsMen) %>%
#   rec_SEXE() %>%
#   mutate(SEXE = SEXE %>%
#            fct_recode(
#              "Mère" = "Femme",
#              "Père" = "Homme"))
# freq(data_parents$SEXE)
# summary(data_parents$PONDMEN)
# data_parents$PONDMEN <- data_parents$PONDMEN/mean(data_parents$PONDMEN)
# 
# ### Données beaux parents ####
# data_beauxparents <- parents %>%
#   filter(n_TYPMEN_new == "Recomposée" & n_BeauxEnfantsMen) %>%
#   rec_SEXE() %>%
#   mutate(SEXE = SEXE %>%
#            fct_recode(
#              "Belle-mère" = "Femme",
#              "Beau-père" = "Homme"))
# freq(data_beauxparents$SEXE) 
# summary(data_beauxparents$PONDMEN)
# data_beauxparents$PONDMEN <- data_beauxparents$PONDMEN/mean(data_beauxparents$PONDMEN)
# 
# ## Tableaux croisés #####
# 
# ### tableau parents #####
# tab1 <- data_parents %>%
#   as_survey_design(weights = PONDMEN) %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(by = SEXE, 
#                  include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list(everything() ~ "continuous", 
#                              Effectifs ~ "dichotomous"), 
#                  value = list(Effectifs ~ "1"), 
#                  statistic= list(travail_domestique ~ "{mean}", 
#                                  Effectifs ~ "{N_unweighted}")) %>%
#   #add_overall(last = T) %>%
#   add_p() %>%
#   add_stat_label(label = list(all_continuous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**{level}** ({style_percent(p)}%)", 
#                 label ~ "") 
# tab1
# 
# ### tableau beaux parents ####
# 
# tab2 <- data_beauxparents %>%
#   as_survey_design(weights = PONDMEN) %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(by = SEXE, 
#                  include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list(everything() ~ "continuous", 
#                              Effectifs ~ "dichotomous"), 
#                  statistic= list(travail_domestique ~ "{mean}", 
#                                  Effectifs ~ "{N_unweighted}")) %>%
#   #add_overall(last = T) %>%
#   add_p() %>%
#   add_stat_label(label = list(all_continuous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**{level}** ({style_percent(p)}%)", 
#                 label ~ "") 
# tab2
# 
# ### Marge verticale ####
# 
# margev <- data_recomp %>%
#   as_survey_design(weights = PONDMEN) %>%
#   mutate(Effectifs = "1") %>%
#   tbl_svysummary(include = c(travail_domestique, "Effectifs"),
#                  missing = "no", 
#                  type = list(everything() ~ "continuous", 
#                              Effectifs ~ "dichotomous"), 
#                  statistic= list(travail_domestique ~ "{mean}", 
#                                  Effectifs ~ "{N_unweighted}")) %>%
#   #add_overall(last = T) %>%
#   add_stat_label(label = list(all_continuous() ~ "", 
#                               Effectifs ~ "(non-pondérés)")) %>%
#   modify_header(all_stat_cols() ~ "**{level}** ({style_percent(p)}%)", 
#                 label ~ "") 
# margev
# 
# # calcul % des parents et beaux parents 
# #P
# f_parents <- wtd.table(data_recomp$n_EnfantsMen, 
#                        weights = data_recomp$PONDMEN) %>%
#   as.data.frame() 
# f_parents <- f_parents %>%
#   mutate(Prop = round((Freq/sum(f_parents$Freq))*100, 0))
# f_parents
# 
# # BP
# f_bp <- wtd.table(data_recomp$n_BeauxEnfantsMen, 
#                   weights = data_recomp$PONDMEN) %>%
#   as.data.frame() 
# f_bp <- f_bp %>%
#   mutate(Prop = round((Freq/sum(f_parents$Freq))*100, 0))
# f_bp
# 
# tab <- tbl_merge(list(tab1, tab2, margev), 
#                  tab_spanner = c(paste0("**Parents** (", f_parents$Prop[2], "%)"), 
#                                  paste0("**Beaux-parents** (", f_bp$Prop[2], "%)"), 
#                                  NA))
# tab$table_body$label <- c(travail_domestique, "Effectifs")
# tab
# ### Enregistrement ####
# list.files("Resultats")
# saveTableau(tableau = tab, 
#             type = "tab", 
#             label = "Wdom_PBP_sexe_nbjours", 
#             description = "Travail domestique réalisé en fonction du statut parental et du sexe", 
#             ponderation = T, 
#             champ = "Individus adultes agés de 25 à 65 ans ou en couple avec un adulte agé de 25 à 65 ans, formant des ménages ordinaires recomposés", 
#             n = nrow(data_recomp))
# 
# 
# # INEGALITE LW######################
# 
# familles <- readRDS("Data_output/familles_parents.Rds")
# familles$`Cuisine du quotidien_F`
# familles <- familles %>%
#   mutate(Cuisine_ineg = `Cuisine du quotidien_F` - `Cuisine du quotidien_H`, 
#          Vaisselle_ineg = `Vaisselle_F` - `Vaisselle_H`, 
#          Courses_ineg = `Courses_F` - `Courses_H`, 
#          AideEnfant_ineg = `Autre aide des enfants_F` - `Autre aide des enfants_H`)
# summary(familles$Cuisine_ineg)
# summary(familles$Courses_ineg)
# summary(familles$Vaisselle_ineg)
# summary(familles$AideEnfant_ineg)
# summary(familles$`Autre aide des enfants_F`)
# 
# 
# library(gridExtra)
# 
# data <- familles %>%
#   filter(!is.na(couple)) %>%
#   mutate(n_TYPMEN_new = droplevels(n_TYPMEN_new), 
#          n_TYPMEN_sexe= droplevels(n_TYPMEN_sexe))
# 
# # Créer les graphiques
# plot_cuisine <- ggplot(data, aes(x = n_TYPMEN_sexe, y = Cuisine_ineg, weight = PONDMEN)) +
#   geom_bar(stat = "summary") +
#   labs(title = "Cuisine", x = "Configuration familiale", y = "Inégalité") +
#   theme_memoire()
# plot_cuisine
# 
# plot_vaisselle <- ggplot(data, aes(x = n_TYPMEN_sexe, y = Vaisselle_ineg, weight = PONDMEN)) +
#   geom_bar(stat = "summary", fun = "mean", aes(fill = n_TYPMEN_sexe)) +
#   labs(title = "Vaisselle", x = "Configuration familiale", y = "Inégalité") +
#   theme_minimal()
# plot_vaisselle
# 
# plot_courses <- ggplot(data, aes(x = n_TYPMEN_sexe, y = Courses_ineg, weight = PONDMEN)) +
#   geom_bar(stat = "summary", aes(fill = n_TYPMEN_sexe)) +
#   labs(title = "Vaisselle", x = "Configuration familiale", y = "Inégalité") +
#   theme_minimal()
# plot_courses
# 
# plot_aideenfant <- ggplot(data, aes(x = n_TYPMEN_sexe, y = AideEnfant_ineg, weight = PONDMEN)) +
#   geom_bar(stat = "summary", aes(fill = n_TYPMEN_sexe)) +
#   labs(title = "Vaisselle", x = "Configuration familiale", y = "Inégalité") +
#   theme_minimal()
# plot_aideenfant
# 
# # Afficher côte à côte
# grid.arrange(plot_cuisine, plot_vaisselle, ncol = 2)
