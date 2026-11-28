

infosBDF <- readRDS("Data_output/infosBDF.Rds")


familles <- readRDS("Data_output/data_recode/menages_ageminmax.Rds") %>%
  #select(IDENT_MEN, AISE, NIVIE, SEXEREP) %>%
  rec_SEXE(Var = "SEXEREP")



data <- familles %>%
  mutate(
    NIVIE = NIVIE/1200) %>%
  filter(TDM8_SEXE != "Autre ménage (complexe)")%>%
  filter(COUPLE_SEXE == "Couple de sexes différents")%>%
  mutate(TDM8 = droplevels(TDM8), 
         TDM8_SEXE = droplevels(TDM8_SEXE), 
         ANNEE_BDF = as.character(ANNEE_BDF)) %>%
  mutate(TDM8_enfantcouple = case_when(
    str_detect(TDM8_SEXE, "Couple sans enfant") ~ "Couple sans enfant commun", 
    TRUE ~ "Couple avec enfant(s) commun(s)"
  ), 
  TDM8_enfantpropre = case_when(
    str_detect(TDM8_SEXE, "chacun des membres du couple") ~ "enfant(s) des deux membres du couple", 
    str_detect(TDM8_SEXE, "mère") ~ "un ou des enfant(s) de la mère",
    str_detect(TDM8_SEXE, "père") ~ "un ou des enfant(s) du père",
    TRUE ~ "sans enfant d'autre union"))
freq(data$TDM8_enfantcouple)
freq(data$TDM8_enfantpropre)

unique(data$TDM8_SEXE)
var_label(data$NIVIE) <- "Niveau de vie mensuel (en centaine d'euros)"
var_label(data$n_FractionClasse) <- "Position sociale du ménage"
var_label(data$TDM8_SEXE) <- "Configuration parentale"
var_label(data$TDM8) <- "Configuration familiale"
var_label(data$TDM8_enfantcouple) <- "Présence d'enfant(s) issu(s) de l'union actuelle"
var_label(data$TDM8_enfantpropre) <- "Présence d'enfant(s) issu(s) d'autre(s) union(s)"
var_label(data$ANNEE_BDF) <- "Vague d'enquête"
var_label(data$n_RevenusContribF_cut) <- "Contribution des revenus féminins au revenus du ménage"
freq(data$n_RevenusContribF_cut)
#var_label(data$DNIVIE2) <- "Décile de niveau de vie



data$PONDMEN <- data$PONDMEN/mean(data$PONDMEN)
#iorder(data$TDM8_SEXE)
dataplot <- data 
levels(dataplot$TDM8_SEXE) <- sapply(levels(dataplot$TDM8_SEXE), 
                                     function(x) {insert_line_breaks(x, 35)})
dataplot$SEEXREP
ggp <- dataplot %>%   
  mutate(SEXEREP = SEXEREP %>% fct_relevel("Femme", "Homme")) %>%
  ggplot() +
  aes(x = TDM8_enfantpropre, fill = SEXEREP, by = TDM8_enfantpropre, weight = PONDMEN,
      label = scales::percent(after_stat(prop), accuracy = 1)) +
  geom_bar(position = "fill", color = "black") +
  geom_text(
    stat = "prop", 
    position = position_fill(.5), 
    size = 3
  ) +
  scale_y_reverse(labels = scales::percent) +
  labs(
    x = "Présence d'enfants d'unions anterieures",
    y = "Part des ménages",
    fill = "Catégorie de sexe de\nl'individu répondant à l'enquête"
  ) +
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, width = 15))+
  coord_flip() +
  scale_fill_grey(start = 0.4)  +
  facet_wrap(facets = ~TDM8_enfantcouple, ncol = 1) +
  theme_tufte()+
  theme(legend.position = "bottom", legend.box = "horizontal")
ggp

doc <- read_docx() %>%
  body_add_gg(ggp, width = 8, height = 3)

data$SEXEREP
tab <- data %>%
  mutate(Ensemble = T) %>%
  mutate(Effectifs = T) %>%
  # mutate(SEXEREP = case_when(
  #   SEXEREP == "0" ~ "Homme", 
  #   SEXEREP == "1" ~ "Femme"
  # )) %>%
  filter(TDM8_SEXE != "Autre ménage (complexe)")%>%
  filter(COUPLE_SEXE == "Couple de sexes différents")%>%
  as_survey_design(weights = PONDMEN) %>%
  tbl_svysummary(include = c( "NIVIE", "n_FractionClasse", "TDM8_SEXE", "ANNEE_BDF", "n_RevenusContribF_cut", "SEXEREP", "Ensemble", "Effectifs"), 
                 type = list(NIVIE = "continuous2"), 
                 statistic = list(all_categorical() ~ "{p}", 
                                  Effectifs = "{n_unweighted}"),
                 by = SEXEREP, 
                 percent = "row", 
                 missing = "no")  %>%
  add_p() |> 
  #add_overall(last = T) |>
  as_flex_table() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()
tab

ano <- data %>%
  filter(is.na(n_RevenusContribF_cut))
freq(ano$TDM8_SEXE)

doc <- doc %>%
  body_add_break() |> 
  body_add_flextable(
    tab |> 
      border_remove() |>
      hline_top(border = fp_border(width = 1)) |>
      hline_bottom(border = fp_border(width = 1)) |>
      autofit()
  )
  

            
# data <- data %>%
#   subset(!(n_TYPMEN_new %in% c("Complexe", "Monoparentale", "Personne seule")))

library(forcats)

data <- data %>%
  mutate(
    n_FractionClasse = fct_relevel(
      n_FractionClasse,
      "Classes moyennes salariées : biactives et propriétaires (24%) [C3]"
    ),
    TDM8_SEXE = fct_relevel(
      TDM8_SEXE,
      "Couple avec uniquement enfant(s) du couple"
    ),
    TDM8_enfantcouple = fct_relevel(
      TDM8_enfantcouple,
      "Couple avec enfant(s) commun(s)"
    ),
    TDM8_enfantpropre = fct_relevel(
      TDM8_enfantpropre,
      "sans enfant d'autre union"
    ),
    n_RevenusContribF_cut = fct_relevel(
      n_RevenusContribF_cut,
      "Entre 40 et 50%"
    )
  )
freq(data$n_RevenusContribF_cut)

ageenfants <- indiv %>%
  filter(ENFANT == "1") %>%
  group_by(IDENT_MEN) %>%
  summarise(AGE_ENFANTS_MENAGE_MOYEN = mean(AGE, na.rm = TRUE))

data <- left_join(data, ageenfants)
freq(data$NENFANTS)
freq(data$AGE_ENFANTS_MENAGE_MOYEN)
data <- data %>%
  mutate(ENFANTS_MENAGE = case_when(
    NENFANTS == "Aucun" ~ F, 
    TRUE ~ T
  ))
dataAGE_ENFANTS_MENAGE_MOYEN
data$TDM8_enfantpropre

reg <- glm(
  formula = SEXEREP ~  n_FractionClasse + n_RevenusContribF_cut +  
    ANNEE_BDF + TDM8_SEXE, 
  data = data,
  weights = PONDMEN,
  family = "quasibinomial"
)

data$n_RevenusContribF_cut
summary(reg)


tblreg <- tbl_regression(reg, 
                         exponentiate = T, conf.int = F,
                         label = list(n_FractionClasse ~ "Position sociale du ménage")) %>%
  bold_p(t = 0.05)%>%
  bold_labels() %>%
  add_glance_source_note() |> 
  as_flex_table() |>
  font(fontname = "Garamond", part = "all") |>
  fontsize(size = 10, part = "all") |>
  autofit()

tblreg


doc <- doc |>
  body_add_break() |> 
  body_add_flextable(
    tblreg |> 
      border_remove() |>
      hline_top(border = fp_border(width = 1)) |>
      hline_bottom(border = fp_border(width = 1)) |>
      autofit()
  )




print(doc, target = "Resultats/resultats_regression_sexe-repondant-e.docx")

data %>%
  filter(str_detect(TAF, "recomposée")) %>%
  mutate(TDM8_SEXE = fct_infreq(TDM8_SEXE, w = PONDMEN)) %>%
  ggplot() +
  geom_bar(
    aes(x = TDM8_SEXE, weight = PONDMEN, y = after_stat(count / sum(count)), 
        fill = TDM8_enfantpropre)
  ) +
  geom_text(
    aes(
      x = TDM8_SEXE,
      weight = PONDMEN,
      y = after_stat(count / sum(count)),
      label = after_stat(scales::percent(count / sum(count), accuracy = 1))
    ), size = 3,
    stat = "count",
    hjust = -0.2
  ) +
  coord_flip() +
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, width = 30)) +
  scale_y_continuous(
    labels = scales::percent,
    limits = c(0, 0.4)
  ) +
  scale_fill_grey() +
  labs(x = NULL, y = NULL) +
  theme_tufte() + 
  theme(legend.position = "bottom")

library(ggpattern)



data %>%
  filter(str_detect(TAF, "recomposée")) %>%
  mutate(TDM8_SEXE = fct_infreq(TDM8_SEXE, w = PONDMEN)) %>%
  ggplot() +
  aes(
    x = TDM8_SEXE,
    fill = TDM8_enfantpropre,
    weight = PONDMEN, 
    label = scales::percent(after_stat(count / sum(count)), accuracy = 1)
  ) +
  geom_bar_pattern(
    aes(pattern = TDM8_enfantcouple),
    #position = "fill",
    colour = "grey10",
    pattern_colour = "white",
    pattern_fill = "white", 
    pattern_density = 0.05
  ) +
  geom_text(
    size = 3,
    stat = "count",
    vjust = 0.2
  ) + 
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, width = 30)) +
  scale_fill_grey() +
  labs(x = NULL, y = NULL) +
  theme_tufte() + 
  theme(legend.position = "bottom")



data %>%
  filter(str_detect(TAF, "recomposée")) %>%
  mutate(TDM8_SEXE = fct_infreq(TDM8_SEXE, w = PONDMEN)) %>%
  mutate(TDM8_enfantcouple = TDM8_enfantcouple  %>%
           fct_recode(
    "Avec" = "Couple avec enfant(s) commun(s)", 
    "Sans" = "Couple sans enfant commun"
  )) %>%
  mutate(TDM8_enfantpropre = TDM8_enfantpropre  %>%
           fct_recode(
             "des deux membres du couple" = "enfant(s) des deux membres du couple", 
             "de l'homme" = "un ou des enfant(s) du père", 
             "de la femme" = "un ou des enfant(s) de la mère"
           )) %>%
  ggplot() +
  aes(
    x = TDM8_SEXE,
    fill = TDM8_enfantpropre,
    weight = PONDMEN
  ) +
  geom_bar_pattern(
    aes(pattern = TDM8_enfantcouple),
    #position = "fill",
    colour = "grey20",
    pattern_colour = "white",
    pattern_fill = "white",
    pattern_density = 0.05
  ) +
  geom_text(
    aes(
      label = after_stat(
        scales::percent(count / sum(count), accuracy = 1)
      )
    ),
    stat = "count",
    vjust = -0.5,
    #position = position_stack(vjust = 0.5),
    size = 3
  )+
  #coord_flip() +
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, width = 20)) +
  scale_y_continuous(
    breaks = NULL,
    labels = scales::label_number(big.mark = " ")
  )+
  scale_fill_manual(values = c("grey30", "grey50", "grey70"), 
             labels = \(x) stringr::str_wrap(x, width = 15)) +
  scale_pattern_manual(
    values = c( "stripe", "none"), 
    labels = \(x) stringr::str_wrap(x, width = 15)
  ) +
  labs(x = NULL, y = NULL, 
       fill = "Enfants\npropres", 
       pattern = "Enfants\ncommuns") +
  theme_tufte() +
  theme(
    legend.position = "bottom",
    #legend.box = "vertical", 
    #legend.justification = "left",
    legend.box.just = "left"
  )


library(ggmosaic2)
data %>%
  filter(str_detect(TAF, "recomposée")) %>%
  nrow()

freq(menages$TAF)
freq(menages$TDM8_SEXE)

data %>%
  filter(str_detect(TAF, "recomposée")) %>%
  mutate(TDM8_SEXE = fct_rev(fct_infreq(TDM8_SEXE, w = PONDMEN))) %>%
  ggplot() +
  geom_mosaic(
    aes(
      x = product(TDM8_enfantpropre, TDM8_enfantcouple),
      weight = PONDMEN,
      fill = TDM8_enfantpropre
    ),
    colour = "grey20"
  ) +
  scale_fill_grey() +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme_tufte() +
  theme(legend.position = "bottom")

  
  aes(
    x = MOCO_DET,
    fill = TDM8_SEXE,
    weight = PONDIND, 
    by = MOCO_DET, 
    label = scales::percent(after_stat(prop), accuracy = 1)
  ) +
  geom_bar_pattern(
    aes(pattern = TDM8_SEXE),
    position = "fill",
    colour = "grey10",
    pattern_colour = "white",
    pattern_fill = "white", 
    pattern_density = 0.05
  ) +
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