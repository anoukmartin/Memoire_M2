
familles <- readRDS("Data_output/data_recode/menages_ageminmax.Rds")

indiv <- readRDS("Data_output/data_recode/indiv_in_menagesAge.Rds")

conso <- readRDS("Data_output/conso.Rds")


## Cohabitations des adultes
adultes <- indiv %>%
  filter(ENFANT == "2") %>%
  left_join(familles %>% select(IDENT_MEN, TYPMEN5)) %>%
  mutate(NENFANTS_PROPRES_HORSDOM = NENFANTS_HORSDOM - NENFANTS_COMMUNS_HORSDOM)  %>%
  mutate(SEXE_COUPLE = case_when(
    SEXE == "1" & COUPLE == "1" ~ "Homme en couple cohabitant", 
    SEXE == "1" & COUPLE == "2" ~ "Homme en couple non-cohabitant",
    SEXE == "1" & COUPLE == "3" ~ "Homme célibataire", 
    SEXE == "2" & COUPLE == "1" ~ "Femme en couple cohabitant", 
    SEXE == "2" & COUPLE == "2" ~ "Femme en couple non-cohabitant",
    SEXE == "2" & COUPLE == "3" ~ "Femme célibataire"
  ) %>%
    fct_relevel(
      "Femme célibataire", "Femme en couple non-cohabitant", "Femme en couple cohabitant",
      "Homme célibataire", "Homme en couple non-cohabitant", "Homme en couple cohabitant"
    ))
freq(adultes$SEXE_COUPLE)

datatab <- adultes %>%
  mutate(across(starts_with("NENFANT"), ~ .x > 0))


tab <- datatab %>%
  rec_COUPLE() %>%
  as_survey_design(weights = PONDIND) %>%
  tbl_svysummary(
    by = SEXE_COUPLE,
    include = c(NENFANTS_OLI, NENFANTS_HORSDOM, 
                NENFANTS_PROPRES_OLI, NENFANTS_COMMUNS_OLI,
                NENFANTS_PROPRES_HORSDOM,       NENFANTS_COMMUNS_HORSDOM, 
                NENFANTS_OLP),
                
    percent = "column",
    statistic = all_categorical() ~ "{n} ({p} %)",
    missing = "ifany"
  )

tab

datatab$SEXE
tab <- datatab %>%
  rec_COUPLE() %>%
  mutate(A_ENFANTS = NENFANTS_OLP | NENFANTS_OLI | NENFANTS_HORSDOM) |>
  filter(SEXE == "2") |>
  as_survey_design(weights = PONDIND) %>%
  tbl_svysummary(
    by = NENFANTS,
    include = c(SEXE_COUPLE),
    
    percent = "column",
    statistic = all_categorical() ~ "{n} ({p} %)",
    missing = "ifany"
  )

tab

library(srvyr)

library(tidyverse)
library(ggplot2)
library(scales)

vars <- c(
 # "NENFANTS_OLP",
  "NENFANTS_PROPRES", 
  #"NENFANTS_COMMUNS",
 # "NENFANTS_OLI",
  "NENFANTS_PROPRES_OLI",
  #"NENFANTS_COMMUNS_OLI",
 # "NENFANTS_HORSDOM",
  "NENFANTS_PROPRES_HORSDOM"
  #"NENFANTS_COMMUNS_HORSDOM"
  
)

data_graph <- datatab %>%
  filter(
    NENFANTS_PROPRES |
      NENFANTS_PROPRES_OLI |
      NENFANTS_PROPRES_HORSDOM
  ) %>%
  mutate(
    COUPLE = case_when(
      COUPLE == "1" ~ "En couple cohabitant",
      COUPLE == "2" ~ "En couple non-cohabitant",
      COUPLE == "3" ~ "Célibataire"
    ) %>%
      fct_relevel(
        "En couple cohabitant",
        "En couple non-cohabitant",
        "Célibataire"
      )
  ) %>%
  select(SEXE_COUPLE, COUPLE, SEXE, PONDIND, all_of(vars)) %>%
  pivot_longer(
    cols = all_of(vars),
    names_to = "VARIABLE",
    values_to = "PRESENCE"
  ) %>%
  mutate(
    LIEN = case_when(
      str_detect(VARIABLE, "PROPRES") ~ "Enfants propres",
      str_detect(VARIABLE, "COMMUNS") ~ "Enfants communs",
      TRUE ~ "Ensemble des enfants"
    ),
    RESIDENCE = case_when(
      str_detect(VARIABLE, "OLI") ~ "... principalement\nailleurs (<50%)",
      str_detect(VARIABLE, "HORSDOM") ~ "... hors domicile",
      str_detect(VARIABLE, "OLP") ~ "... principalement\nà domicile (≥50%)",
      TRUE ~ "... principalement\nà domicile (≥50%)"
    ) %>%
      fct_relevel(
        "... hors domicile", "... principalement\nailleurs (<50%)",
        "... principalement\nà domicile (≥50%)"
      )
  )

#iorder(data_graph$RESIDENCE)
data_graph$SEXE
nrow(data_graph)

data_graph2 <- bind_rows(
  data_graph %>%
    filter(!is.na(SEXE_COUPLE)) %>%
    mutate(GROUPE_SEXE = "Ensemble"),
  data_graph %>%
    filter(!is.na(SEXE_COUPLE)) %>%
    rec_SEXE() %>%
    mutate(GROUPE_SEXE = as.character(SEXE))
)
freq(data_graph2$GROUPE_SEXE)

data_prop <- data_graph2 %>%
  as_survey_design(weights = PONDIND) %>%
  group_by(GROUPE_SEXE, COUPLE, LIEN, RESIDENCE) %>%
  summarise(
    PROP = survey_mean(PRESENCE, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(PROP > 0) %>%
  mutate(
    GROUPE_SEXE = factor(
      GROUPE_SEXE,
      levels = c("Ensemble", "Femme", "Homme")
    ),
    label = paste0(round(PROP * 100, 0), "%")
  )


p <- ggplot(
  data_prop,
  aes(
    x = COUPLE %>% str_wrap(15),
    y = PROP,
    fill = RESIDENCE,
    label = label
  )
) +
  geom_col(
    position = position_dodge(width = 0.9),
    width = 0.9,
    color = "grey20",
    linewidth = 0.5
  ) +
  geom_text(
    position = position_dodge(width = 0.9),
    size = 3,
    hjust = -0.2
  ) +
  coord_flip() +
  facet_wrap(~GROUPE_SEXE, ncol = 1, strip.position = "left") +
  scale_y_continuous(labels = label_percent()) +
  scale_fill_grey(start = 0.8, end = 0.5) +
  labs(
    x = NULL,
    y = "Part des individus ayant au moins un\nenfant issu d'une autre union dont au moins\nl'un de ces enfants réside...",
    fill = NULL
  ) +
  theme_tufte() +
  theme(
    legend.position = "bottom"
  )

p


pb <- ggplot(
  data_prop %>%
    filter(GROUPE_SEXE == "Ensemble"), 
  aes(
    x = COUPLE %>% str_wrap(15),
    y = PROP,
    fill = RESIDENCE,
    label = label
  )
) +
  geom_col(
    position = position_dodge(width = 0.9),
    width = 0.9,
    color = "grey20",
    linewidth = 0.5
  ) +
  geom_text(
    position = position_dodge(width = 0.9),
    size = 2.5,
    hjust = -0.2
  ) +
  coord_flip() +
  scale_y_continuous(labels = label_percent()) +
  scale_fill_grey(start = 0.8, end = 0.5) +
  labs(
    x = NULL,
    y = "Part des individus ayant au moins un\nenfant issu d'une autre union dont au moins\nl'un de ces enfants réside...",
    fill = NULL
  ) +
  theme_tufte() +
  theme(
    legend.position = "bottom"
  )

pb





enfHD <- readRDS("~/work/Memoire_M2/Data_output/enfHD.Rds") %>%
  mutate(HODCO = HODCO %>%fct_recode(
    "Dans son propre logement" = "1",
    "En logement collectif (cité universitaire, foyer, internat,...)" = "2",
    "Chez son père ou sa mère" = "3",
    "Logé ailleurs" = "4", 
  )) 

freq(enfHD$HODCO)

enfHD <- enfHD


tab <- adultes %>%
  as_survey_design(weights = PONDIND) %>%
  tbl_svysummary(
    by = TDM8_SEXE,
    include = COUPLE,
    percent = "column",
    statistic = all_categorical() ~ "{n} ({p} %)",
    missing = "ifany"
  )

tab


tab <- adultes %>%
  as_survey_design(weights = PONDIND) %>%
  tbl_svysummary(
    by = MOCO_DET_SEXE,
    include = IDOLOG,
    percent = "column",
    statistic = all_categorical() ~ "{n_unweighted} ({p} %)",
    missing = "ifany"
  )

tab



# Enfants 
enfants <- indiv %>%
  filter(ENFANT == "1") %>%
  mutate(
    TAF = as.character(TAF)
  ) %>%
  mutate(
    TAF = as.character(TAF)
  ) %>%
  mutate(TAF2 = case_when(
    str_detect(TAF, "recomposée") ~ "Famille recomposée", 
    TRUE ~ TAF
  )) %>%
  mutate(TAF = TAF %>% fct_relevel(
    "Autre ménage (complexe)", "Famille monoparentale", "Famille recomposée (sans enfant du couple)",
    "Famille recomposée (avec enfant(s) du couple)", "Famille traditionnelle"
  ))

freq(enfants$TAF)
freq(enfants$POSITION_FRATERIE)

enfants %>%
  #filter(str_detect(TAF, "recomposée")) %>%
  filter(TAF != "Autre ménage (complexe)") %>%
  mutate(TAF = TAF %>% droplevels()) %>%
  as_survey_design(ids = IDENT_MEN, weights = PONDIND) %>%
  tbl_svysummary(include = c("TAF", "MOCO_DET", "SEXE", "AGE", "POSITION_FRATERIE", "RANG_ENFANT_SEXE"), 
                 by = MOCO_DET) %>%
  add_overall(last = T)


enfants %>%
  #filter(str_detect(TAF, "recomposée")) %>%
  filter(TAF != "Autre ménage (complexe)") %>%
  mutate(TAF = TAF %>% droplevels()) %>%
  as_survey_design(ids = IDENT_MEN, weights = PONDIND) %>%
  tbl_svysummary(include = c("TAF", "MOCO_DET", "MOCO_DET_SEXE", "SEXE", "AGE", "POSITION_FRATERIE", 
                             "RANG_ENFANT_SEXE"))%>%
  add_overall(last = T)




enfants  %>%
  as_survey_design(weights = PONDIND, 
                   ids = IDENT_MEN) %>%
  tbl_svysummary(
    include = c("SEXE_PARENT", "MOCO_DET", "MOCO_DET_SEXE", "TAF", "TAF2", "ANNEE_BDF", "TDM8_SEXE", "TDM8", "AGE"), 
    by = "TAF2", 
    percent = "column") %>%
  add_overall(last = T)



data_plot <- enfants %>%
  filter(str_detect(MOCO_DET, "recomposée")) %>%
  filter(str_detect(TAF, "recomposée")) %>%

  mutate(MOCO_DET_SEXE = MOCO_DET_SEXE %>%
           as.factor() %>% droplevels(), 
         MOCO_DET= MOCO_DET %>%
           as.factor() %>% droplevels(), 
         TDM8_SEXE = TDM8_SEXE %>% as.factor() %>%
           droplevels()) %>%
  mutate(DOLOG_rec = case_when(
    DOLOG == 50 ~ "Mi-temps",
    DOLOG == 100 ~ "Permanente",
    !is.na(DOLOG) ~ "Majorité\ndu temps"
  ) %>%
    fct_relevel("Mi-temps", "Majorité\ndu temps", "Permanente")) 
freq(round(data_plot$DOLOG, -1))
#iorder(data_plot$TDM8_SEXE)

data_plot$TDM8_SEXE <- data_plot$TDM8_SEXE |>
  fct_relevel(
    "Couple avec enfant(s) du couple, et avec au moins un enfant du père",
    "Couple sans enfant du couple, et avec au moins un enfant du père",
    "Couple avec enfant(s) du couple, et avec au moins un enfant de chacun des membres du couple",
    "Couple sans enfant du couple, et avec au moins un enfant de chacun des membres du couple",
    "Couple avec enfant(s) du couple, et avec au moins un enfant de la mère",
    "Couple sans enfant du couple, et avec au moins un enfant de la mère"
  )

data_plot$MOCO_DET <- data_plot$MOCO_DET %>%
  str_remove("dans une famille recomposée") %>%
  str_remove("de la famille recomposée") %>%
  as.factor()

data_plot$MOCO_DET_SEXE <- data_plot$MOCO_DET_SEXE %>%
  str_remove("dans une famille recomposée") %>%
  str_remove("de famille recomposée") %>%
  as.factor()




levels(data_plot$TAF) <- sapply(levels(data_plot$TAF), function(x){insert_line_breaks(x, 15)})
levels(data_plot$MOCO_DET_SEXE) <- sapply(levels(data_plot$MOCO_DET_SEXE), function(x){insert_line_breaks(x, 20)})
levels(data_plot$TDM8_SEXE) <- sapply(levels(data_plot$TDM8_SEXE), function(x){insert_line_breaks(x, 25)})
levels(data_plot$MOCO_DET) <- sapply(levels(data_plot$MOCO_DET), function(x){insert_line_breaks(x, 15)})

## Reordering data_plot$TAF

enfants$SEXE_PARENT



# Plot sur le taux d'occupation du logement des enfants 
levels(data_plot$TYPOLOG) <- str_wrap(levels(data_plot$TYPOLOG), 20)
freq(data_plot$TAF)
ggplot(data_plot %>% 
         #filter(MOCO_DET_SEXE != "Enfant du couple") %>%
         mutate(TAF = TAF %>%
                  str_remove("Famille recomposée ") %>%
                  str_remove_all("\\(") %>% 
                  str_remove_all("\\)"))) +
  aes(x = MOCO_DET_SEXE %>% str_wrap(20), 
      fill = DOLOG_rec, weight = PONDIND, 
      by = MOCO_DET_SEXE,
      label = scales::percent(after_stat(prop), accuracy = 1)) + 
  geom_bar(position = "fill", color = "grey20") +
  geom_text(
    stat = "prop", 
    position = position_fill(.5), 
    size = 3
  ) +
  # geom_text(
  #   aes(
  #     label = after_stat(
  #       scales::percent(
  #         count)
  #     )
  #   ),
  #   stat = "count",
  #   position = position_fill(vjust = 0.5),
  #   size = 2.5
  # ) +
  #facet_wrap(~TAF, ncol =1) +
  labs(x = NULL, y = "Pourcentage", fill = "Présence\nà domicile") +
  scale_fill_grey(start = 0.9, end = 0.4) +
  scale_y_continuous(labels = scales::label_percent()) +
  coord_flip() + 
  theme_tufte() +
  theme(legend.position = "bottom")

nrow(data_plot)

ggplot(
  data_plot) +
  aes(x = MOCO_DET, fill = TDM8_SEXE, by = MOCO_DET, weight = PONDIND, 
      label = scales::percent(after_stat(prop), accuracy = 1)) +
  geom_bar(position = "fill", color = "black") +
    geom_text(
      stat = "prop", 
      position = position_fill(.5)
    ) +
    scale_y_continuous(labels = scales::percent) +
  labs(
    #title = titre,
    x = NULL,
    y = "Pourcentage",
  ) +
  coord_flip() +
  scale_fill_brewer(palette = "Paired")+
  theme_tufte()+
  theme(legend.position = "bottom", legend.box = "horizontal", legend.title = element_blank())
  


library(ggpattern)
nrow(data_plot)

ggplot(data_plot) +
  aes(
    x = MOCO_DET2,
    fill = TDM8_SEXE,
    weight = PONDIND, 
    by = MOCO_DET2, 
    label = scales::percent(after_stat(prop), accuracy = 1)
  ) +
  geom_bar(position = "fill", color = "grey20")+
  geom_text(
    stat = "prop", 
    position = position_fill(.5)
  ) +
  labs(
    #title = titre,
    x = NULL,
    y = "Pourcentage",
  ) +
  scale_pattern_manual(
    values = c("none", "stripe", "none", "stripe","none", "stripe")
  ) +
  scale_fill_manual(values = c("grey30", "grey30", "grey50", "grey50", "grey70", "grey70")) +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_tufte() +
  theme(legend.position = "bottom", legend.box = "horizontal", legend.title = element_blank())





data_plot  %>%
  as_survey_design(weights = PONDIND, 
                   ids = IDENT_MEN) %>%
  tbl_svysummary(
    include = c("SEXE_PARENT", "MOCO_DET", "MOCO_DET_SEXE", "TAF", "TAF2", "ANNEE_BDF", "TDM8_SEXE", "TDM8", "AGE"), 
    by = "MOCO_DET", 
    percent = "column") %>%
  add_overall(last = T)


### Composition des ménages : 

data_plot <- familles %>%
  #filter(str_detect(MOCO_DET, "recomposée")) %>%
  filter(str_detect(TAF, "recomposée")) %>%
  mutate(TDM8_SEXE = TDM8_SEXE %>%
           as.character() %>%
           str_remove_all("Couple avec enfant\\(s\\) du couple, et ") %>%
           str_remove_all("Couple sans enfant du couple, et ") %>%
           as.factor()) 
freq(data_plot$TDM8_SEXE)
levels(data_plot$TAF) <- sapply(levels(data_plot$TAF), function(x){insert_line_breaks(x, 15)})
levels(data_plot$TDM8_SEXE) <- sapply(levels(data_plot$TDM8_SEXE), function(x){insert_line_breaks(x, 15)})

## Reordering data_plot$TAF

ggplot(
  data_plot) +
  aes(x = TAF, by = TAF, fill = TDM8_SEXE, weight = PONDMEN, 
      label = scales::percent(after_stat(prop), accuracy = 1)) +
    geom_bar(position = "fill", color = "black") +
    geom_text(
      stat = "prop", 
      position = position_fill(.5)
    ) +
    scale_y_continuous(labels = scales::percent) +
    labs(
      #title = titre,
      x = NULL,
      y = "Pourcentage",
    ) +
    coord_flip() +
    scale_fill_brewer(palette = "Set2")+
  theme_tufte() +
    theme(legend.position = "bottom", legend.box = "horizontal")
  
  
data_plot %>%
  mutate(TAF = TAF %>% droplevels())%>%
  as_survey_design(weights = PONDMEN, ids = IDENT_MEN)%>%
  tbl_svysummary(include = c("TAF", "TDM8", "TDM8_SEXE"),
                 by = "TAF") %>%
  add_overall(last = T)



## Stats des des adultes ####
indiv$NENF

adultes <- indiv %>%
  filter(ENFANT == "2") %>%
  filter(str_detect(TAF, "recomposée")) %>%
  rec_SEXE() %>%
  mutate(NENFANTS_COMMUNS_HORSDOM = case_when(
    COUPLE == "1" & is.na(NENFANTS_COMMUNS_HORSDOM) ~ 0, 
    COUPLE != "1" & is.na(NENFANTS_COMMUNS_HORSDOM) ~ NA, 
    TRUE ~ NENFANTS_COMMUNS_HORSDOM
  )) %>%
  mutate(NENFANTS_HORSDOM = case_when(
    is.na(NENFANTS_HORSDOM) ~ 0,
    TRUE ~ NENFANTS_HORSDOM
  )) %>%
  mutate(NENFANTS_PROPRES = NENFANTS - NENFANTS_COMMUNS, 
         NENFANTS_PROPRES_HORSDOM = case_when(
           is.na(NENFANTS_HORSDOM) & is.na(NENFANTS_COMMUNS_HORSDOM) ~ 0,
           !is.na(NENFANTS_HORSDOM) & is.na(NENFANTS_COMMUNS_HORSDOM) ~ NENFANTS_HORSDOM,
           is.na(NENFANTS_HORSDOM) & !is.na(NENFANTS_COMMUNS_HORSDOM) ~ NA_real_, # erreur
           TRUE ~ NENFANTS_HORSDOM - NENFANTS_COMMUNS_HORSDOM
         )) %>%
  
  mutate(NENFANTS_PROPRES = if_else(NENFANTS_PROPRES > 0, "Oui", "Non"),
         NENFANTS_COMMUNS = if_else(NENFANTS_COMMUNS > 0, "Oui", "Non"),
         NENFANTS_PROPRES_HORSDOM = if_else(NENFANTS_PROPRES_HORSDOM > 0, "Oui", "Non"),
         NENFANTS_COMMUNS_HORSDOM = if_else(NENFANTS_COMMUNS_HORSDOM > 0, "Oui", "Non"), 
        NBEAUX_ENFANTS  = if_else(NBEAUX_ENFANTS > 0, "Oui", "Non"), 
        NBEAUX_ENFANTS_HORSDOM  = case_when(
          NBEAUX_ENFANTS_HORSDOM > 0 ~"Oui", 
          TRUE ~"Non"), 
        NENFANTS_PROPRES_TOUS = case_when(
          NENFANTS_PROPRES == "Oui" | NENFANTS_PROPRES_HORSDOM == "Oui" ~ "Oui", 
          TRUE ~ "Non"
        ), 
        NENFANTS_COMMUNS_TOUS = case_when(
          NENFANTS_COMMUNS == "Oui" | NENFANTS_COMMUNS_HORSDOM == "Oui" ~ "Oui", 
          TRUE ~ "Non")) %>%
  mutate(MOCO_DET = MOCO_DET %>%
           str_remove("Adulte d’une famille recomposée") %>%
           str_remove_all("\\(|\\)") %>% str_trim() %>% str_to_sentence(), 
         
         TAF = TAF %>%
           str_remove("Famille recomposée") %>%
           str_remove_all("\\(|\\)") %>% str_trim() %>% str_to_sentence())
         

freq(adultes$MOCO_DET)
freq(adultes$NENFANTS_PROPRES)
freq(adultes$NENFANTS_HORSDOM)
freq(adultes$NENFANTS_PROPRES_HORSDOM)
freq(adultes$NENFANTS_COMMUNS_HORSDOM)

familles %>%
  mutate(TAF2 = if_else(str_detect(TAF, "recomposée"), 
                        "Famille recomposée", TAF)) %>%
  as_survey_design(weights = PONDMEN) %>%
  tbl_svysummary(include = c(TDM8_SEXE, TAF2), 
                 by = TAF2) %>%
  add_overall(last = T)


adultes %>%
  as_survey_design(weights = PONDIND, ids = IDENT_MEN) %>%
  tbl_svysummary(include = c(SEXE, NENFANTS_PROPRES, NENFANTS_COMMUNS, NENFANTS_PROPRES_HORSDOM, NENFANTS_COMMUNS_HORSDOM, NBEAUX_ENFANTS, NBEAUX_ENFANTS_HORSDOM, NENFANTS_PROPRES_TOUS, NENFANTS_COMMUNS_TOUS), by = SEXE) %>%
  add_overall(last = T)

adultes$NBEAUX_ENFANTS

adultes <- adultes %>%
  mutate(STAT_PARENTAL = case_when(
    NENFANTS_PROPRES == "Oui" & NBEAUX_ENFANTS == "Oui" ~ "Beau-parent et parent",
    NENFANTS_PROPRES == "Non" & NBEAUX_ENFANTS == "Oui" ~ "Beau-parent sans enfant(s)", 
    NENFANTS_PROPRES == "Oui" & NBEAUX_ENFANTS == "Non"  ~ "Parent sans beaux-enfants"
  ))
adultes$STAT_PARENTAL <- sapply(adultes$STAT_PARENTAL, function(x){insert_line_breaks(x, 30)})

adultes %>%
  ggplot() +
  aes(x = SEXE, fill = STAT_PARENTAL, by = SEXE, weight = PONDIND, 
      label = scales::percent(after_stat(prop), accuracy = 0.1)) +
  geom_bar(position = "stack", color = "black") +
  geom_text(
    stat = "prop", 
    position = position_stack(.5)
  ) +
  scale_y_continuous(labels = scales::percent_format(scale = 0.1)) +
  labs(
    #title = titre,
    x = NULL,
    y = "Pourcentage",
    fill = "Lien(s) avec les enfants issus d'union(s)\nprécédante(s) vivants dans le ménage"
  ) +
  coord_flip() +
  #facet_wrap(facet = ~SEXE, nrow = 2, ncol = 1) +
  scale_fill_grey(start = 0.4, end = 0.9) +
  theme_tufte()+
  theme(legend.position = "bottom", legend.box = "horizontal")




adultes %>%
  ggplot() +
  aes(x = STAT_PARENTAL, fill = NENFANTS_COMMUNS, by = STAT_PARENTAL, weight = PONDIND, 
      label = scales::percent(after_stat(prop), accuracy = 1)) +
  geom_bar(position = "fill", color = "black") +
  geom_text(
    stat = "prop", 
    position = position_fill(.5)
  ) +
 scale_y_continuous(labels = scales::percent) +
  labs(
    #title = titre,
    x = "(Beaux)-enfants issus d'unions précédantes",
    y = "Pourcentage",
    fill = "Enfant(s) issu(s) de l'union actuelle"
  ) +
  coord_flip() +
  facet_wrap(facet = ~SEXE, nrow = 2, ncol = 1) +
  scale_fill_grey(start = 0.4)  +
  theme_tufte()+
  theme(legend.position = "bottom", legend.box = "horizontal")


ggplot(adultes) +
  aes(x = MOCO_DET, fill = TAF, weight = PONDIND, 
      label = scales::percent(after_stat(prop), accuracy = 1)) +
  geom_bar(position = "stack", color = "black") +
  geom_text(
    stat = "prop", 
    position = position_stack(.5)
  ) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    #title = titre,
    x = NULL,
    y = "Pourcentage",
  ) +
  coord_flip() +
  facet_wrap(facet = ~SEXE, nrow = 2, ncol = 1) +
  scale_fill_manual(values = c("#dfc27d", "#80cdc1"))  +
  theme_tufte()+
  theme(legend.position = "bottom", legend.box = "horizontal", legend.title = element_blank())

adultes %>%
  filter(ENFANT == "2") %>%
  mutate(ENFANTS_PROPRES = NENFANTS_PROPRES > 0) %>%
  as_survey_design(weights = PONDIND) %>%
  tbl_svysummary(include = c("MOCO_DET_SEXE", "TAF", "COUPLE_SEXE", "ENFANTS_PROPRES"), 
                 by = "COUPLE_SEXE", 
                 percent = "row")

familles %>%
  as_survey_design(weights = PONDMEN) %>%
  tbl_svysummary(include = c( "TAF", "COUPLE_SEXE"), 
                 by = "COUPLE_SEXE", 
                 percent = "row")
  

adultes$NENFANTS_PROPRES_HORSDOM





enfantsp_hd <- adultes %>%
  ungroup() %>%
  mutate(
    ENFANTS_PROPRES_HORSDOM_CONJOINT = NBEAUX_ENFANTS_HORSDOM == "Oui",
    ENFANTS_PROPRES_HORSDOM = NENFANTS_PROPRES_HORSDOM == "Oui"
  ) %>%
  mutate(
    ENFANTS_PROPRES_HORSDOM_COUPLE = case_when(
      ENFANTS_PROPRES_HORSDOM & 
        ENFANTS_PROPRES_HORSDOM_CONJOINT ~ "les deux conjoints",
      ENFANTS_PROPRES_HORSDOM & SEXE == "1" ~ "seulement l'homme",
      ENFANTS_PROPRES_HORSDOM_CONJOINT & SEXE_CONJOINT == "1" ~ "seulement l'homme",
      ENFANTS_PROPRES_HORSDOM & SEXE == "2" ~ "seulement la femme",
      ENFANTS_PROPRES_HORSDOM_CONJOINT & SEXE_CONJOINT == "2" ~ "seulement la femme"
    )
  ) %>%
  group_by(IDENT_MEN) %>%
  summarise(
    ENFANTS_PROPRES_HORSDOM_COUPLE = paste0(unique(
      na.omit(ENFANTS_PROPRES_HORSDOM_COUPLE)
    ), collapse = "/")
  ) %>%
  mutate(ENFANTS_PROPRES_HORSDOM_COUPLE = if_else(
    ENFANTS_PROPRES_HORSDOM_COUPLE == "", "Aucun", ENFANTS_PROPRES_HORSDOM_COUPLE
  ))

freq(enfantsp_hd$ENFANTS_PROPRES_HORSDOM_COUPLE)  



data_plot <- familles %>%
  filter(str_detect(TAF, "recomposée")) %>%
  left_join(enfantsp_hd) %>%
  mutate(TDM8_SEXE = TDM8_SEXE %>%
           droplevels() %>%
           fct_infreq(w = PONDMEN))
levels(data_plot$TDM8_SEXE) <- sapply(levels(data_plot$TDM8_SEXE), 
                                      function(x) {insert_line_breaks(x, 20)})

                                      
ggplot(data_plot) + 
  aes(x = TDM8_SEXE, fill = ENFANTS_PROPRES_HORSDOM_COUPLE, by = TDM8_SEXE,
      weight = PONDMEN, 
      label = scales::percent(after_stat(prop), accuracy = 1)) +
  geom_bar(position = "fill", color = "black") +
  geom_text(
    stat = "prop", 
    position = position_fill(.5),
    size = 3
  ) +
  #scale_y_continuous(labels = scales::percent_format(scale = 0.1)) +
  labs(
    #title = titre,
    x = NULL,
    y = "Pourcentage",
    fill = "Enfant(s) vivant(s) hors-domicile"
  ) +
  scale_fill_brewer(palette ="Accent") +
 # coord_flip() +
  theme_tufte()+
  theme(legend.position = "bottom", legend.box = "horizontal")


