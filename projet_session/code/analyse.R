# =============================================================================
# Calcul ou imitation ? L'appropriation de l'IA générative par les organisations
# terroristes et les acteurs isolés (2022-2026)
# Projet de session POL-6078 — Tom Séveno — décembre 2026
#
# Script d'analyse et de visualisation. Chaque bloc « ## ---- nom » est appelé
# par projet.Rmd au moyen de knitr::read_chunk(). Le script peut aussi être
# exécuté seul depuis le dossier projet_session : Rscript code/analyse.R
# Il lit les fichiers du dossier data/ et enregistre les figures dans images/,
# numérotées comme sur la page.
# =============================================================================

## ---- paquets
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)
library(ggplot2)
library(scales)
library(plotly)
library(DT)

## ---- theme
# Palette reprise du site personnel (tomseveno.github.io), complétée de quelques
# couleurs pour que les catégories restent distinctes, y compris pour les daltoniens
encre  <- "#14203A"
rose   <- "#A8235A"
rose_c <- "#EC6E9F"
bleu   <- "#4F72B0"
gris   <- "#535D6E"
gris_c <- "#A3A9A2"
ligne  <- "#CDD2CA"
sable  <- "#D9BE82"

# Deux couleurs portent tout le propos : le rose pour le calcul et la préparation
# d'attaque, le bleu pour l'imitation et la propagande
couleurs_usage <- c("Préparer une attaque (explosifs, cible, plan)" = rose,
                    "Faire de la propagande" = bleu,
                    "Autre (recrutement, manifeste)" = gris_c)
couleurs_outil <- c("Assistant conversationnel (ChatGPT, Claude, Grok)" = rose,
                    "Générateur d'images, de voix ou de vidéos" = bleu,
                    "Autre ou non précisé (traduction, formation)" = gris_c)
couleurs_canal <- c("Connu par ses conversations avec l'IA (enquête, entreprise d'IA)" = encre,
                    "Connu par ses contenus publiés (veille de chercheurs, presse)" = sable)

theme_projet <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", colour = encre, size = rel(1.15)),
      plot.subtitle = element_text(colour = gris, margin = margin(b = 8)),
      plot.caption = element_text(colour = gris, size = rel(0.75), hjust = 0),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      axis.title = element_text(colour = gris),
      axis.text = element_text(colour = encre),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = ligne, linewidth = 0.3),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_text(colour = gris),
      strip.text = element_text(face = "bold", colour = encre),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

# Thème commun aux graphiques sans axes (carrés et papillons)
theme_epure <- function() {
  theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", colour = encre, size = rel(1.2)),
          plot.subtitle = element_text(colour = gris, margin = margin(t = 3, b = 10)),
          plot.caption = element_text(colour = gris, size = rel(0.8), hjust = 0, margin = margin(t = 12)),
          plot.title.position = "plot",
          plot.caption.position = "plot",
          legend.position = "top",
          legend.justification = "left",
          legend.text = element_text(colour = encre, size = rel(0.9)),
          legend.key.size = unit(0.95, "lines"),
          legend.margin = margin(b = 4),
          plot.margin = margin(12, 14, 10, 14),
          plot.background = element_rect(fill = "white", colour = NA))
}

# Graphique en carrés : chaque carré est un cas documenté
#   d        : une ligne par cas, avec `rangee` (facteur, de haut en bas)
#              et `categorie` (facteur, de gauche à droite)
#   couleurs : couleur de chaque catégorie
#   compte   : texte écrit au bout de chaque rangée (vecteur nommé par rangée)
carres <- function(d, couleurs, compte, titre, sous_titre, note = NULL, marge_droite = 9) {
  h <- 0.42                                   # demi-côté d'un carré
  rangees <- levels(droplevels(d$rangee))
  y_rangee <- setNames(-2.4 * (seq_along(rangees) - 1), rangees)
  pos <- d |>
    arrange(rangee, categorie) |>
    group_by(rangee) |>
    mutate(x = row_number()) |>
    ungroup() |>
    mutate(y = unname(y_rangee[as.character(rangee)]))
  rangs <- pos |>
    count(rangee) |>
    mutate(y = unname(y_rangee[as.character(rangee)]),
           texte = unname(compte[as.character(rangee)]))
  ggplot() +
    geom_tile(data = pos, aes(x = x, y = y, fill = categorie), width = 2 * h, height = 2 * h) +
    geom_text(data = rangs, aes(x = 1 - h, y = y + 0.98, label = rangee),
              hjust = 0, size = 4, colour = encre, fontface = "bold") +
    geom_text(data = rangs, aes(x = n + 0.75, y = y, label = texte),
              hjust = 0, size = 4.3, colour = encre, fontface = "bold") +
    scale_fill_manual(values = couleurs, name = NULL) +
    guides(fill = guide_legend(ncol = 1)) +
    scale_x_continuous(limits = c(1 - h - 0.2, max(rangs$n) + marge_droite), expand = c(0, 0)) +
    scale_y_continuous(limits = c(min(y_rangee) - h - 0.15, 1.55), expand = c(0, 0)) +
    coord_equal(clip = "off") +
    labs(title = titre, subtitle = sous_titre, caption = note) +
    theme_epure()
}

# Graphique « papillon » : pour chaque type d'acteur, une part vers la gauche (rose)
# et une part vers la droite (bleu), pour voir d'un coup d'œil de quel côté il penche
#   gauche, droite : conditions logiques évaluées sur chaque cas
#   cotes          : noms des deux côtés, écrits au-dessus des barres
papillon <- function(d, gauche, droite, cotes, titre, sous_titre, note = NULL) {
  parts <- d |>
    group_by(groupe3) |>
    summarise(n = n(), k_g = sum({{ gauche }}), k_d = sum({{ droite }}), .groups = "drop") |>
    mutate(y = rev(seq_along(groupe3)),        # premier groupe en haut
           nom = paste0(groupe3, " (", n, " cas)"))
  barres <- bind_rows(
    parts |> transmute(y, cote = "gauche", part = k_g / n),
    parts |> transmute(y, cote = "droite", part = k_d / n)) |>
    mutate(xmin = if_else(cote == "gauche", -part, 0),
           xmax = if_else(cote == "gauche", 0, part),
           x_texte = if_else(cote == "gauche", -part - 0.025, part + 0.025),
           ajustement = if_else(cote == "gauche", 1, 0),
           etiquette = paste0(round(100 * part), " %"))
  ggplot(barres) +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - 0.2, ymax = y + 0.2, fill = cote)) +
    geom_segment(data = parts, aes(x = 0, xend = 0, y = y - 0.3, yend = y + 0.3),
                 colour = encre, linewidth = 0.6) +
    geom_text(aes(x = x_texte, y = y, label = etiquette, hjust = ajustement),
              size = 5.4, fontface = "bold", colour = encre) +
    geom_text(data = parts, aes(x = 0, y = y + 0.42, label = nom),
              size = 4.1, colour = encre) +
    annotate("text", x = -0.04, y = max(parts$y) + 0.95, label = paste("←", cotes[1]),
             hjust = 1, size = 4.8, fontface = "bold", colour = encre) +
    annotate("text", x = 0.04, y = max(parts$y) + 0.95, label = paste(cotes[2], "→"),
             hjust = 0, size = 4.8, fontface = "bold", colour = encre) +
    scale_fill_manual(values = c(gauche = rose, droite = bleu), guide = "none") +
    scale_x_continuous(limits = c(-1.15, 1.15), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0.6, max(parts$y) + 1.2), expand = c(0, 0)) +
    labs(title = titre, subtitle = sous_titre, caption = note) +
    theme_epure()
}

# Ajoute l'effectif au nom de chaque rangée, par exemple « Organisations (10 cas) »
avec_effectif <- function(f) {
  n <- table(f)
  fct_relabel(f, function(x) paste0(x, " (", as.vector(n[x]), " cas)"))
}
# Texte « k sur n » au bout de chaque rangée
compter <- function(d, condition) {
  r <- d |> group_by(rangee) |> summarise(k = sum({{ condition }}), n = n(), .groups = "drop")
  setNames(paste0(r$k, " sur ", r$n), as.character(r$rangee))
}

dir.create("images", showWarnings = FALSE)
enregistrer <- function(graphique, fichier, largeur = 9, hauteur = 5.2) {
  ggsave(file.path("images", fichier), graphique, width = largeur, height = hauteur,
         dpi = 200, bg = "white")
}

## ---- donnees
cas <- read_csv("data/cas_ia_violence_politique.csv", show_col_types = FALSE) |>
  mutate(
    annee = as.integer(str_sub(date, 1, 4)),
    date_jour = as.Date(paste0(date, "-15")),
    periode = case_when(annee <= 2023 ~ "2022-2023",
                        annee == 2024 ~ "2024",
                        TRUE ~ "2025-2026") |>
      factor(levels = c("2022-2023", "2024", "2025-2026")),
    periode_num = as.integer(periode),
    type_acteur = factor(encastrement, levels = 1:4,
                         labels = c("Acteur isolé", "Cellule autonome",
                                    "Réseau de partisans", "Organisation")),
    groupe = if_else(encastrement <= 2, "Isolés et cellules", "Réseaux et organisations") |>
      factor(levels = c("Isolés et cellules", "Réseaux et organisations")),
    mecanisme = factor(mecanisme, levels = c("calcul", "mixte", "imitation", "indetermine"),
                       labels = c("Calcul", "Mixte", "Imitation", "Indéterminé")),
    indice_imitation = mecanisme %in% c("Imitation", "Mixte"),
    indice_calcul = mecanisme %in% c("Calcul", "Mixte"),
    revelation = factor(revelation,
                        levels = c("enquete", "signalement", "rapport_entreprise", "veille", "presse"),
                        labels = c("Enquête policière ou judiciaire",
                                   "Signalement d'une entreprise d'IA",
                                   "Rapport d'une entreprise d'IA",
                                   "Veille de chercheurs ou d'organismes",
                                   "Presse seule ou allégation")),
    operationnel = u_operationnel == 1,
    # Versions simplifiées pour les graphiques
    groupe3 = case_when(encastrement <= 2 ~ "Acteurs isolés et petites cellules",
                        encastrement == 3 ~ "Réseaux de partisans en ligne",
                        TRUE ~ "Organisations armées") |>
      factor(levels = c("Acteurs isolés et petites cellules", "Réseaux de partisans en ligne",
                        "Organisations armées")),
    # un seul usage par cas : la préparation d'attaque d'abord, puis la propagande
    usage_principal = case_when(operationnel ~ names(couleurs_usage)[1],
                                u_propagande == 1 ~ names(couleurs_usage)[2],
                                TRUE ~ names(couleurs_usage)[3]) |>
      factor(levels = names(couleurs_usage)),
    canal = if_else(as.integer(revelation) <= 3, names(couleurs_canal)[1], names(couleurs_canal)[2]) |>
      factor(levels = names(couleurs_canal)),
    # type d'outil : les assistants répondent à des questions, les générateurs fabriquent des contenus
    type_outil = case_when(
      outil_ia %in% c("ChatGPT", "Claude", "Grok", "ChatGPT, Gemini, Grok", "Qwen débridé",
                      "Agent conversationnel non précisé", "Robot conversationnel non précisé",
                      "Application d'IA conversationnelle") ~ names(couleurs_outil)[1],
      outil_ia %in% c("Générateur d'images", "Générateurs d'images", "Clonage vocal",
                      "Avatars et voix de synthèse", "Voix de synthèse et traduction",
                      "Avatar généré par IA", "Vidéo générée par IA",
                      "Vidéos et images générées par IA") ~ names(couleurs_outil)[2],
      TRUE ~ names(couleurs_outil)[3]) |>
      factor(levels = names(couleurs_outil))
  )

# Résumé utilisé dans le texte
n_cas <- nrow(cas)
n_pays <- n_distinct(cas$pays[!str_detect(cas$pays, "en ligne")])

## ---- outils-litterature
outils <- read_csv("data/comparaison_outils.csv", show_col_types = FALSE)
openalex <- read_csv("data/openalex_publications_par_annee.csv", show_col_types = FALSE)

fig_openalex <- ggplot(openalex, aes(x = factor(annee), y = publications)) +
  geom_col(fill = encre, width = 0.62) +
  geom_text(aes(label = publications), vjust = -0.4, colour = encre, fontface = "bold") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Une littérature scientifique qui double chaque année",
       subtitle = "Publications indexées dans OpenAlex qui associent IA générative et terrorisme ou extrémisme",
       x = NULL, y = "Publications",
       caption = "Source : API OpenAlex, recherche dans le titre et le résumé, interrogée le 4 décembre 2026. 2026 : jusqu'au 30 novembre.") +
  theme_projet()
enregistrer(fig_openalex, "fig1_openalex.png", hauteur = 4.4)

## ---- factiva
factiva <- read_csv("data/factiva_articles_par_annee.csv", show_col_types = FALSE) |>
  mutate(requete = factor(requete, levels = c("IA générative + terrorisme ou extrémisme",
                                              "IA générative + organisations terroristes",
                                              "IA générative + acteurs isolés et tueries")))

fig_factiva <- ggplot(factiva, aes(x = annee, y = articles, colour = requete, linewidth = requete)) +
  geom_line() +
  geom_point(size = 2.6) +
  geom_text(data = filter(factiva, annee == 2026),
            aes(label = articles), hjust = -0.35, colour = encre, fontface = "bold", size = 4) +
  annotate("text", x = 2025.55, y = 600, label = "De 18 à 585 articles\nen un an",
           hjust = 1, vjust = 1, colour = encre, size = 4.2, fontface = "bold", lineheight = 0.95) +
  scale_colour_manual(values = c(gris, gris_c, rose), name = NULL) +
  scale_linewidth_manual(values = c(0.9, 0.9, 1.8), guide = "none") +
  scale_x_continuous(breaks = 2023:2026, expand = expansion(add = c(0.15, 0.4))) +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  guides(colour = guide_legend(ncol = 1, override.aes = list(linewidth = c(0.9, 0.9, 1.8)))) +
  labs(title = "En 2026, la presse bascule vers les acteurs isolés",
       subtitle = "Articles de presse par année et par requête (titre et premier paragraphe, anglais et français)",
       x = NULL, y = "Articles",
       caption = "Source : Factiva, via la Bibliothèque de l'Université Laval. Requêtes exactes dans le texte ; doublons inclus ; 2026 : jusqu'au 30 novembre.") +
  theme_projet()
enregistrer(fig_factiva, "fig2_factiva.png", hauteur = 4.8)

## ---- tableau-cas
lien <- function(u, texte) if_else(!is.na(u) & str_detect(u, "^http"),
                                   paste0('<a href="', u, '" target="_blank" rel="noopener">', texte, '</a>'),
                                   if_else(is.na(u), "", u))
tableau <- cas |>
  arrange(date) |>
  mutate(Cas = paste0("<b>", id, "</b><br>", date),
         Acteur = paste0(acteur, '<br><span class="indices">', pays, "</span>"),
         Sources = str_c(lien(source_1, "source 1"),
                         if_else(is.na(source_2), "", paste0("<br>", lien(source_2, "source 2")))),
         Usages = str_c(if_else(u_propagande == 1, "propagande ", ""),
                        if_else(u_recrutement == 1, "recrutement ", ""),
                        if_else(u_operationnel == 1, "opérationnel ", ""),
                        if_else(u_ideologique == 1, "idéologique ", "")) |> str_trim(),
         Details = paste0(description, '<br><span class="indices"><b>Indices :</b> ', indices, "</span>"),
         revelation_courte = recode(as.character(revelation),
                                    "Enquête policière ou judiciaire" = "Enquête",
                                    "Signalement d'une entreprise d'IA" = "Signalement IA",
                                    "Rapport d'une entreprise d'IA" = "Rapport IA",
                                    "Veille de chercheurs ou d'organismes" = "Veille",
                                    "Presse seule ou allégation" = "Presse"),
         across(c(type_acteur, mecanisme), as.character)) |>
  select(Cas, Acteur, Type = type_acteur, Usages, `Mécanisme` = mecanisme,
         `Révélation` = revelation_courte, `Description et indices` = Details, Liens = Sources)

tableau_dt <- datatable(
  tableau, escape = FALSE, rownames = FALSE, filter = "top", class = "compact hover",
  width = "100%",
  options = list(pageLength = 10, autoWidth = FALSE, dom = "ftip",
                 language = list(search = "Rechercher :", lengthMenu = "Afficher _MENU_ cas",
                                 info = "Cas _START_ à _END_ sur _TOTAL_", infoEmpty = "Aucun cas",
                                 infoFiltered = "(filtrés parmi _MAX_)", zeroRecords = "Aucun cas ne correspond",
                                 paginate = list(first = "Premier", last = "Dernier",
                                                 `next` = "Suivant", previous = "Précédent")),
                 columnDefs = list(list(width = "7%", targets = 0),
                                   list(width = "15%", targets = 1),
                                   list(width = "10%", targets = 2),
                                   list(width = "12%", targets = c(3, 4)),
                                   list(width = "9%", targets = 5),
                                   list(width = "28%", targets = 6),
                                   list(width = "7%", targets = 7)))
)

## ---- frise
# Légende courte pour la frise interactive (les libellés longs se chevauchent sous le graphique)
# (espaces insécables en fin de libellé pour aérer la légende horizontale)
noms_courts <- paste0(c("Préparer une attaque", "Faire de la propagande", "Autre"), "\u00a0\u00a0\u00a0")
cas_frise <- cas |>
  mutate(usage_court = factor(noms_courts[as.integer(usage_principal)], levels = noms_courts),
         info = paste0("<b>", acteur, "</b> (", pays, ", ", date, ")<br>",
                       str_wrap(description, 60) |> str_replace_all("\n", "<br>"),
                       "<br><i>Mécanisme : ", mecanisme, "</i>"))

fig_frise <- ggplot(cas_frise, aes(x = date_jour, y = fct_rev(groupe3), text = info)) +
  geom_vline(xintercept = as.Date(c("2024-01-01", "2025-01-01")), colour = ligne) +
  geom_point(aes(colour = usage_court, shape = usage_court), size = 3.4, alpha = 0.9, stroke = 1,
             position = position_jitter(height = 0.18, width = 0, seed = 2026)) +
  scale_colour_manual(values = setNames(unname(couleurs_usage), noms_courts), name = NULL) +
  scale_shape_manual(values = setNames(c(16, 17, 15), noms_courts), name = NULL) +
  scale_x_date(breaks = seq(as.Date("2023-07-01"), as.Date("2026-07-01"), by = "6 months"),
               date_labels = "%m/%Y", limits = as.Date(c("2023-06-01", "2026-12-31"))) +
  labs(title = "Quarante-neuf usages documentés de l'IA générative, de 2023 à 2026",
       subtitle = "Chaque point est un cas ; survolez-le pour lire la description",
       x = NULL, y = NULL) +
  theme_projet()
enregistrer(fig_frise + labs(subtitle = "Chaque point est un cas, placé selon la date de l'usage documenté"),
            "fig3_frise.png", hauteur = 4.6)

frise_interactive <- ggplotly(fig_frise + labs(title = NULL, subtitle = NULL), tooltip = "text") |>
  layout(margin = list(t = 10, l = 10, r = 10, b = 10),
         legend = list(orientation = "h", x = 0, y = -0.12, title = list(text = ""), font = list(size = 11)),
         hoverlabel = list(bgcolor = "white", font = list(size = 12)),
         font = list(family = "Source Serif 4, Georgia, serif")) |>
  config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d")) |>
  plotly_build()
# Le polyfill « typedarray » ne sert qu'aux très vieux navigateurs et produit une erreur dans les récents
frise_interactive$dependencies <- Filter(function(d) d$name != "typedarray", frise_interactive$dependencies)

## ---- h1
# Test de H1 : usage opérationnel selon le groupe (isolés et cellules contre réseaux et organisations)
tab_h1 <- table(cas$groupe, cas$operationnel)
test_h1 <- fisher.test(tab_h1)
# Tendance selon les quatre niveaux d'encastrement (Cochran-Armitage)
par_niveau <- cas |> group_by(type_acteur) |>
  summarise(k = sum(operationnel), n = n(), .groups = "drop")
tendance_h1 <- prop.trend.test(par_niveau$k, par_niveau$n, score = 1:4)

# Figure 3 : papillon des usages (préparer une attaque à gauche, propagande à droite)
fig_usages <- papillon(
  cas, operationnel, u_propagande == 1, c("Préparer une attaque", "Faire de la propagande"),
  titre = "Les isolés préparent des attaques, les réseaux font de la propagande",
  sous_titre = "Part des cas où l'IA sert à préparer une attaque ou à faire de la propagande",
  note = paste("Réseaux de partisans : sympathisants qui diffusent des contenus en ligne sans recevoir d'ordres.",
               "Organisations armées : le groupe lui-même ou une cellule qu'il dirige. Un cas peut avoir les deux usages.",
               sep = "\n"))
enregistrer(fig_usages, "fig4_usages.png", hauteur = 4.3)

## ---- h2
# Test de H2 : présence d'un signe d'imitation, réseaux de partisans contre isolés et cellules
cas_h2 <- cas |> filter(encastrement != 4) |>
  mutate(reseau = encastrement == 3)
tab_h2 <- table(cas_h2$reseau, cas_h2$indice_imitation)
test_h2 <- fisher.test(tab_h2)
part_imitation <- cas |> group_by(type_acteur) |>
  summarise(k = sum(indice_imitation), n = n(), .groups = "drop")

# Figure 4 : papillon des mécanismes (calcul à gauche, imitation à droite)
fig_mecanismes <- papillon(
  cas, indice_calcul, indice_imitation, c("Calcul", "Imitation"),
  titre = "Les isolés calculent, les réseaux imitent",
  sous_titre = "Part des cas qui montrent des signes de calcul ou d'imitation",
  note = paste("Calcul : l'IA comme outil, pour obtenir ce qui manque (savoir-faire, cible, moment, efficacité).",
               "Imitation : l'IA parce que d'autres s'en servent (format repris, guide partagé, modèle cité). Un cas peut montrer les deux.",
               sep = "\n"))
enregistrer(fig_mecanismes, "fig5_calcul_imitation.png", hauteur = 4.3)

## ---- h3
par_periode <- cas |> group_by(periode) |>
  summarise(k = sum(operationnel), n = n(), .groups = "drop") |>
  mutate(part = k / n)
tendance_h3 <- prop.trend.test(par_periode$k, par_periode$n, score = 1:3)

# La hausse se retrouve-t-elle parmi les seuls réseaux et organisations ?
par_periode_groupe <- cas |> group_by(groupe, periode) |>
  summarise(k = sum(operationnel), n = n(), .groups = "drop") |>
  mutate(part = k / n)
org_seul <- filter(par_periode_groupe, groupe == "Réseaux et organisations")
tendance_h3_org <- prop.trend.test(org_seul$k, org_seul$n, score = 1:3)

modele_h3 <- glm(operationnel ~ periode_num + groupe, data = cas, family = binomial)
rc_periode <- exp(coef(modele_h3)["periode_num"])
p_periode <- summary(modele_h3)$coefficients["periode_num", "Pr(>|z|)"]

# Figure 5 : un carré par cas, rangé selon la période
d_periodes <- cas |> mutate(rangee = avec_effectif(periode), categorie = usage_principal)
fig_periodes <- carres(
  d_periodes, couleurs_usage, compter(d_periodes, operationnel),
  titre = "Avec le temps, l'IA sert de plus en plus à préparer des attaques",
  sous_titre = "Chaque carré est un cas, daté selon l'usage de l'IA. Le chiffre au bout de la rangée compte les carrés roses.",
  note = "La période 2025-2026 s'arrête au 30 novembre 2026.")
enregistrer(fig_periodes, "fig6_periodes.png", hauteur = 3.45)

## ---- outils-ia
# Prolongement exploratoire (non prévu par le protocole) : quel type d'outil d'IA ?
outil_periode <- cas |> group_by(periode) |>
  summarise(k = sum(as.integer(type_outil) == 1), n = n(), .groups = "drop")
tendance_outil <- prop.trend.test(outil_periode$k, outil_periode$n, score = 1:3)
# La hausse se retrouve-t-elle parmi les seuls réseaux et organisations ?
outil_periode_org <- cas |> filter(encastrement >= 3) |> group_by(periode) |>
  summarise(k = sum(as.integer(type_outil) == 1), n = n(), .groups = "drop")
tendance_outil_org <- prop.trend.test(outil_periode_org$k, outil_periode_org$n, score = 1:3)
# L'outil va-t-il de pair avec l'usage ? Assistants contre générateurs
deux_outils <- cas |> filter(as.integer(type_outil) <= 2) |> droplevels()
tab_outil <- table(deux_outils$type_outil, deux_outils$operationnel)
test_outil <- fisher.test(tab_outil)

# Figure 6 : part des assistants et des générateurs, période par période
outil_part <- cas |>
  count(periode, type_outil, .drop = FALSE) |>
  group_by(periode) |>
  mutate(total = sum(n), part = n / total) |>
  ungroup() |>
  filter(as.integer(type_outil) <= 2) |>
  group_by(periode) |>
  mutate(dessus = part == max(part)) |>      # l'étiquette du point le plus haut va au-dessus
  ungroup() |>
  mutate(periode_nom = factor(paste0(periode, "\n(", total, " cas)"),
                              levels = unique(paste0(periode, "\n(", total, " cas)"))))
noms_outils <- c("Assistants conversationnels\n(ChatGPT, Claude, Grok)", "Générateurs d'images,\nde voix ou de vidéos")
fig_outils <- ggplot(outil_part, aes(x = periode_nom, y = part, colour = type_outil, group = type_outil)) +
  geom_line(linewidth = 1.6) +
  geom_point(aes(fill = type_outil), shape = 21, size = 4.5, colour = "white", stroke = 1.4) +
  geom_text(data = filter(outil_part, dessus), aes(label = paste0(round(100 * part), "\u00a0%")),
            nudge_y = 0.075, colour = encre, fontface = "bold", size = 4.4) +
  geom_text(data = filter(outil_part, !dessus), aes(label = paste0(round(100 * part), "\u00a0%")),
            nudge_y = -0.075, colour = encre, fontface = "bold", size = 4.4) +
  geom_text(data = filter(outil_part, periode == "2025-2026"),
            aes(label = noms_outils[as.integer(type_outil)]),
            nudge_x = 0.13, hjust = 0, colour = encre, size = 3.9, lineheight = 0.95) +
  scale_colour_manual(values = unname(couleurs_outil[1:2]), guide = "none") +
  scale_fill_manual(values = unname(couleurs_outil[1:2]), guide = "none") +
  scale_x_discrete(expand = expansion(add = c(0.35, 1.25))) +
  scale_y_continuous(labels = percent, limits = c(-0.12, 0.85), breaks = seq(0, 0.75, 0.25)) +
  labs(title = "Les assistants conversationnels remplacent les générateurs d'images",
       subtitle = "Part des cas selon l'outil d'IA utilisé (les autres cas passent par la traduction, une formation ou un outil non précisé)",
       x = NULL, y = NULL,
       caption = "Analyse exploratoire, non prévue par le protocole.") +
  theme_projet() +
  theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = rel(1)))
enregistrer(fig_outils, "fig7_outils.png", hauteur = 4.6)

## ---- revelation
# Canal qui a rendu l'usage public, selon le type d'acteur (utilisé dans la discussion des limites)
tab_canal_type <- table(cas$type_acteur, cas$revelation)

## ---- execution-seule
if (!interactive() && sys.nframe() == 0) {
  cat("Cas :", n_cas, "\n")
  print(tab_h1); print(test_h1)
  print(par_niveau); print(tendance_h1)
  print(tab_h2); print(test_h2); print(part_imitation)
  print(par_periode); print(tendance_h3)
  print(par_periode_groupe); print(tendance_h3_org)
  print(summary(modele_h3)$coefficients)
  print(outil_periode); print(tendance_outil); print(tendance_outil_org)
  print(tab_outil); print(test_outil)
  print(table(cas$groupe3, cas$canal))
  print(tab_canal_type)
}
