# Projet de session POL-6078 : Calcul ou imitation ?
# L'appropriation de l'IA générative par les organisations terroristes
# et les acteurs isolés (2022-2026)
#
# Ce script fait toute l'analyse : il lit les données, crée les variables, fait les
# tableaux croisés et les tests, puis prépare les figures et les chiffres cités dans le texte.
# Les pages projet.Rmd (français) et projet_en.Rmd (anglais) le lancent avec source().
# Pour le lancer seul : ouvrir le dossier projet_session dans Positron,
# puis exécuter le script ligne par ligne.

library(readr)     # lire les fichiers CSV
library(dplyr)     # préparer les données
library(tidyr)     # pivot_longer(), pour les figures à deux séries
library(stringr)   # couper le texte qui s'affiche au survol de la frise
library(ggplot2)   # figures
library(plotly)    # frise interactive de la figure 2
library(DT)        # tableau interactif de l'annexe A

# Langue des figures et des tableaux : le français, sauf si la page anglaise a choisi l'anglais
if (!exists("langue")) langue <- "fr"
# tr() renvoie le texte français ou le texte anglais, selon la langue de la page
tr <- function(fr, en) if (langue == "fr") fr else en

# Même thème pour toutes les figures, avec le fond couleur papier de la page
theme_set(theme_minimal(base_size = 13) +
            theme(legend.position = "top",
                  plot.title = element_text(face = "bold"),   # titre en gras
                  plot.title.position = "plot",               # titre aligné sur le bord gauche
                  plot.background = element_rect(fill = "#fbfaf6", colour = NA),
                  panel.background = element_rect(fill = "#fbfaf6", colour = NA)))

# Les figures sont aussi enregistrées en PNG dans le dossier images
dir.create("images", showWarnings = FALSE)


# 1. Données ---------------------------------------------------------------

cas <- read_csv("data/cas_ia_violence_politique.csv", show_col_types = FALSE)
n_cas <- nrow(cas)

# Nombre de pays, sans les cas en ligne (« Royaume-Uni / Somalie » compte pour deux pays)
pays <- cas$pays[cas$pays != "International (en ligne)"]
n_pays <- length(unique(unlist(strsplit(pays, " / "))))

# Noms des groupes d'acteurs et des usages, dans l'ordre des figures
noms_groupes <- tr(c("Isolés et petites cellules", "Communautés en ligne",
                     "Organisations armées"),
                   c("Lone actors and small cells", "Online communities",
                     "Armed organizations"))
noms_usages <- tr(c("Préparer une attaque", "Faire de la propagande", "Autre"),
                  c("Preparing an attack", "Producing propaganda", "Other"))

# Nouvelles variables, créées à partir des colonnes codées
cas <- cas |>
  mutate(
    # Période (la date est écrite « année-mois », par exemple 2025-01)
    annee = as.numeric(substr(date, 1, 4)),
    periode = case_when(annee <= 2023 ~ "2022-2023",
                        annee == 2024 ~ "2024",
                        annee >= 2025 ~ "2025-2026"),
    # Type d'acteur : encastrement va de 1 (acteur isolé) à 4 (organisation armée)
    isole = encastrement <= 2,   # acteur isolé ou petite cellule
    groupe = case_when(encastrement <= 2 ~ noms_groupes[1],
                       encastrement == 3 ~ noms_groupes[2],
                       encastrement == 4 ~ noms_groupes[3]),
    groupe = factor(groupe, levels = noms_groupes),   # sinon, ordre alphabétique
    # Usages (colonnes codées 0 ou 1)
    attaque = u_operationnel == 1,
    propagande = u_propagande == 1,
    # Un seul usage par cas, pour la couleur des points de la figure 2
    usage = case_when(attaque ~ noms_usages[1],
                      propagande ~ noms_usages[2],
                      TRUE ~ noms_usages[3]),
    usage = factor(usage, levels = noms_usages),
    # Mécanisme : un cas « mixte » montre des signes de calcul et des signes d'imitation
    calcul = mecanisme %in% c("calcul", "mixte"),
    imitation = mecanisme %in% c("imitation", "mixte"),
    # L'usage est-il connu par les conversations de l'acteur avec l'IA ?
    conversations = revelation %in% c("enquete", "signalement", "rapport_entreprise")
  )

# Page anglaise : l'acteur, le pays, la description et les indices
# viennent du fichier de traduction
if (langue == "en") {
  traduction <- read_csv("data/cas_traduction_en.csv", show_col_types = FALSE)
  cas <- cas |>
    select(-acteur, -pays, -description, -indices) |>
    left_join(traduction, by = "id")
}

# Comptages notés pendant la recherche (tableaux 1 et 2, figure 1)
outils <- read_csv("data/comparaison_outils.csv", show_col_types = FALSE)
openalex <- read_csv("data/openalex_publications_par_annee.csv", show_col_types = FALSE)
factiva <- read_csv("data/factiva_articles_par_annee.csv", show_col_types = FALSE)
articles_an <- read_csv("data/articles_par_annee.csv", show_col_types = FALSE)


# 2. Tableau des cas (annexe A) ---------------------------------------------

tableau <- cas |>
  arrange(date) |>
  mutate(
    type = case_when(encastrement == 1 ~ tr("Acteur isolé", "Lone actor"),
                     encastrement == 2 ~ tr("Cellule autonome", "Autonomous cell"),
                     encastrement == 3 ~ tr("Communauté en ligne", "Online community"),
                     encastrement == 4 ~ tr("Organisation armée", "Armed organization")),
    mecanisme = case_when(mecanisme == "calcul" ~ tr("Calcul", "Calculation"),
                          mecanisme == "imitation" ~ "Imitation",
                          mecanisme == "mixte" ~ tr("Mixte", "Mixed"),
                          mecanisme == "indetermine" ~ tr("Indéterminé", "Undetermined")),
    # lien cliquable vers la première source quand c'est une adresse web (nouvel onglet)
    source = ifelse(startsWith(source_1, "http"),
                    paste0('<a href="', source_1, '" target="_blank">',
                           tr("ouvrir la source", "open the source"), "</a>"),
                    source_1)
  ) |>
  # le pays reste dans le fichier CSV, pour que le tableau tienne dans la page
  select(id, date, acteur, type, mecanisme, description, indices, source)

colonnes <- tr(c("Cas", "Date", "Acteur", "Type", "Mécanisme", "Description", "Indices",
                 "Source"),
               c("Case", "Date", "Actor", "Type", "Mechanism", "Description", "Clues",
                 "Source"))

# Textes du tableau en français (en anglais, DT les affiche déjà)
textes_fr <- list(search = "Rechercher :", lengthMenu = "Afficher _MENU_ cas",
                  info = "Cas _START_ à _END_ sur _TOTAL_", infoFiltered = "(sur _MAX_)",
                  zeroRecords = "Aucun cas",
                  paginate = list(previous = "Précédent", `next` = "Suivant"))

tableau_dt <- datatable(tableau, colnames = colonnes, rownames = FALSE,
                        filter = "top",   # un filtre au-dessus de chaque colonne
                        escape = FALSE,   # pour que les liens vers les sources fonctionnent
                        options = list(pageLength = 10, language = tr(textes_fr, list())))


# 3. Articles de presse (figure 1) et frise interactive (figure 2) ------------

# Figure 1 : articles trouvés chaque année dans Factiva et dans Eureka, avec une requête
# qui réunit les thèmes des requêtes Q1 à Q3 (journaux, magazines et fils de presse).
# Les deux bases sont regroupées dans une seule barre par année : Factiva en bas, Eureka au-dessus.
articles_fig <- articles_an |>
  mutate(outil = factor(outil, levels = c("Factiva", "Eureka")),
         annee = ifelse(annee == 2026, tr("2026\n(jusqu'au 30 nov.)", "2026\n(to Nov. 30)"),
                        as.character(annee)))

# Une ligne par année, avec le nombre d'articles de chaque base,
# pour placer les nombres sur la figure
etiquettes <- articles_fig |>
  pivot_wider(names_from = outil, values_from = articles)

fig_articles <- ggplot(articles_fig, aes(x = annee, y = articles, fill = outil)) +
  geom_col(position = position_stack(reverse = TRUE), width = 0.6) +   # Factiva en bas
  # Factiva : le nombre en blanc, dans sa partie de la barre
  geom_text(data = etiquettes, aes(x = annee, y = Factiva / 2, label = Factiva),
            inherit.aes = FALSE, colour = "white") +
  # Eureka : sa partie est trop mince pour y écrire, donc le nombre va à droite de la barre
  geom_text(data = etiquettes, aes(x = annee, y = Factiva + Eureka / 2, label = Eureka),
            inherit.aes = FALSE, hjust = 0, nudge_x = 0.33) +
  scale_fill_manual(values = c("grey30", "grey65")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +   # de la place pour les nombres
  labs(title = tr("Articles de presse sur l'IA générative et la violence politique, par année",
                  "Press articles on generative AI and political violence, by year"),
       x = NULL, y = tr("Nombre d'articles", "Number of articles"), fill = NULL)

# Figure 2 : frise interactive des cas
# Ce qui s'affiche au survol d'un point : l'acteur, le pays, la date, la description du cas,
# puis une invitation à cliquer, en gras et en bleu pour qu'on la remarque.
# Le clic ouvre la première source du cas ; deux cas n'ont qu'un article Factiva
# (sans adresse web publique) : le clic mène alors à l'annexe A.
cas <- cas |>
  mutate(lien = ifelse(startsWith(source_1, "http"), source_1, "#annexe-a"),
         clic = ifelse(startsWith(lien, "http"),
                       tr("Cliquez sur le point pour ouvrir la source",
                          "Click the dot to open the source"),
                       tr("Source sans lien public : cliquez pour voir l'annexe A",
                          "Source without a public link: click to see appendix A")),
         texte = paste0("<b>", acteur, "</b> (", pays, ", ", date, ")<br>",
                        str_replace_all(str_wrap(description, 60), "\n", "<br>"),
                        "<br><br><span style='color:#1f5fa8'><b>→ ", clic, "</b></span>"))

# Chaque cas est un point, placé au milieu de son mois. Les points d'un même mois
# sont un peu décalés au hasard (geom_jitter) ; set.seed() fixe ce hasard
# pour que la figure soit toujours la même.
set.seed(2026)
fig_frise <- ggplot(cas, aes(x = as.Date(paste0(date, "-15")), y = groupe, colour = usage,
                             text = texte, customdata = lien)) +
  geom_jitter(width = 0, height = 0.15, size = 3) +
  scale_colour_manual(values = c("firebrick", "steelblue", "grey60")) +
  labs(title = tr(paste("Les", n_cas,
                        "cas de la base, selon le type d'acteur et l'usage de l'IA"),
                  paste("The", n_cas, "cases in the database, by actor type and use of AI")),
       x = NULL, y = NULL, colour = NULL)

# Version interactive pour la page : le texte s'affiche au survol, et un clic ouvre le lien
frise_interactive <- ggplotly(fig_frise, tooltip = "text") |>
  layout(title = list(y = 0.97),                       # titre tout en haut
         legend = list(orientation = "h", y = 1.08),   # légende sous le titre
         margin = list(t = 90),                        # place pour le titre et la légende
         dragmode = FALSE,                             # pas de zoom quand on clique
         hoverlabel = list(align = "left", bgcolor = "white",   # bulle blanche, plus lisible
                           font = list(size = 13, color = "#22252d"))) |>
  config(displayModeBar = FALSE)                       # sans la barre d'outils de plotly
frise_interactive <- htmlwidgets::onRender(frise_interactive, "
  function(el) {
    // un clic sur un point ouvre la source du cas
    el.on('plotly_click', function(d) {
      var lien = d.points[0].customdata;
      window.open(lien, lien.startsWith('http') ? '_blank' : '_self');
    });
  }")
# plotly ajoute un vieux fichier (« typedarray ») qui affiche une erreur dans les navigateurs
# récents ; la frise fonctionne sans lui, donc je le retire de la liste des fichiers de la figure
frise_interactive$dependencies <- Filter(function(d) d$name != "typedarray",
                                         frise_interactive$dependencies)


# 4. Hypothèses (figures 3 à 5) --------------------------------------------

# H1 : les isolés et les petites cellules préparent-ils plus souvent une attaque
# que les autres acteurs ?
tab_h1 <- table(cas$isole, cas$attaque)   # lignes : isolé ou non ; colonnes : attaque ou non
test_h1 <- fisher.test(tab_h1)            # test exact de Fisher

# Figure 3 : part des cas de préparation d'attaque et de propagande, par groupe
# (la moyenne d'une variable vraie ou fausse donne la part des cas où elle est vraie)
usages <- cas |>
  group_by(groupe) |>
  summarise(attaque = round(100 * mean(attaque)),
            propagande = round(100 * mean(propagande))) |>
  pivot_longer(c(attaque, propagande), names_to = "usage", values_to = "pourcentage")

fig_usages <- ggplot(usages, aes(x = groupe, y = pourcentage, fill = usage)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = paste0(pourcentage, tr(" %", "%"))),
            position = position_dodge(width = 0.9), vjust = -0.5) +
  scale_fill_manual(values = c("firebrick", "steelblue"), labels = noms_usages[1:2]) +
  ylim(0, 100) +
  labs(title = tr("Usages de l'IA selon le type d'acteur", "Uses of AI by actor type"),
       x = NULL, y = tr("Part des cas (%)", "Share of cases (%)"), fill = NULL)

# H2 : les communautés en ligne montrent-elles plus de signes d'imitation
# que les isolés et les petites cellules ? (le test laisse de côté les organisations)
sans_org <- filter(cas, encastrement != 4)
tab_h2 <- table(sans_org$encastrement == 3, sans_org$imitation)
test_h2 <- fisher.test(tab_h2)

# Figure 4 : répartition des cas de chaque groupe selon le mécanisme
# Chaque cas compte une seule fois (les cas « mixtes » ont leur propre couleur),
# donc chaque barre fait 100 %. Les chiffres dans les barres sont des nombres de cas.
noms_mecanismes <- tr(c("Calcul seul", "Les deux (mixte)", "Imitation seule", "Aucun signe"),
                      c("Calculation only", "Both (mixed)", "Imitation only", "No sign"))
mecanismes <- cas |>
  count(groupe, mecanisme) |>                 # nombre de cas par groupe et par mécanisme
  group_by(groupe) |>
  mutate(part = 100 * n / sum(n)) |>          # part du groupe, sans arrondi : la barre fait 100 %
  ungroup() |>
  mutate(mecanisme = factor(mecanisme,        # ordre des couleurs, du bas vers le haut
                            levels = c("calcul", "mixte", "imitation", "indetermine"),
                            labels = noms_mecanismes))
totaux <- count(cas, groupe)                  # nombre de cas par groupe, écrit sous les barres

fig_mecanismes <- ggplot(mecanismes, aes(x = groupe, y = part, fill = mecanisme)) +
  geom_col(position = position_stack(reverse = TRUE), width = 0.6) +
  geom_text(aes(label = n), position = position_stack(vjust = 0.5, reverse = TRUE),
            colour = "white") +
  scale_fill_manual(values = c("firebrick", "orchid4", "steelblue", "grey45")) +
  scale_x_discrete(labels = paste0(totaux$groupe, "\n(", totaux$n, tr(" cas)", " cases)"))) +
  labs(title = tr("Signes de calcul et d'imitation selon le type d'acteur",
                  "Signs of calculation and imitation by actor type"),
       subtitle = tr("Chaque barre représente 100 % des cas du groupe ; les chiffres donnent le nombre de cas",
                     "Each bar is 100% of the group's cases; the numbers give the number of cases"),
       x = NULL, y = tr("Part des cas (%)", "Share of cases (%)"), fill = NULL)

# H3 : la part des cas de préparation d'attaque augmente-t-elle avec le temps ?
par_periode <- cas |>
  group_by(periode) |>
  summarise(k = sum(attaque), n = n()) |>
  mutate(pourcentage = round(100 * k / n))

# Test : avant 2025 contre 2025-2026
tab_h3 <- table(cas$annee >= 2025, cas$attaque)
test_h3 <- fisher.test(tab_h3)

# Figure 5 : part des cas de préparation d'attaque, période par période
fig_periodes <- ggplot(par_periode, aes(x = periode, y = pourcentage)) +
  geom_col(fill = "firebrick", width = 0.6) +
  geom_text(aes(label = paste0(pourcentage, tr(" % (", "% ("), k,
                               tr(" cas sur ", " of "), n, ")")),
            vjust = -0.5) +
  ylim(0, 100) +
  labs(title = tr("Part des cas de préparation d'attaque, par période",
                  "Share of attack-preparation cases, by period"),
       x = NULL, y = tr("Part des cas (%)", "Share of cases (%)"))

# Les cinq figures en PNG, dans le dossier images (un fichier par langue)
ggsave(paste0("images/figure1_articles_", langue, ".png"), fig_articles, width = 9, height = 4.5)
ggsave(paste0("images/figure2_frise_", langue, ".png"), fig_frise, width = 9, height = 4.5)
ggsave(paste0("images/figure3_usages_", langue, ".png"), fig_usages, width = 9, height = 4.5)
ggsave(paste0("images/figure4_mecanismes_", langue, ".png"), fig_mecanismes,
       width = 9, height = 4.5)
ggsave(paste0("images/figure5_periodes_", langue, ".png"), fig_periodes, width = 9, height = 4.5)


# 5. Chiffres cités dans le texte ------------------------------------------
# Les pages les affichent avec du code R placé dans le texte :
# aucun chiffre tiré des données n'est tapé à la main.

# Pourcentage arrondi : pc(17, 21) donne « 81 % » (avec une espace insécable en français)
pc <- function(k, n) paste0(round(100 * k / n), tr(" %", "%"))

# Valeur p arrondie à trois décimales (avec une virgule en français)
fmt_p <- function(p) {
  if (p < 0.001) return(tr("*p* < 0,001", "*p* < 0.001"))
  paste0("*p* = ", formatC(p, format = "f", digits = 3, decimal.mark = tr(",", ".")))
}

# Date du premier et du dernier cas, en toutes lettres
mois <- tr(c("janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août",
             "septembre", "octobre", "novembre", "décembre"), month.name)
en_lettres <- function(d) paste(mois[as.numeric(substr(d, 6, 7))], substr(d, 1, 4))
premier <- en_lettres(min(cas$date))
dernier <- en_lettres(max(cas$date))

# Recherche : publications dans OpenAlex en 2023 et en 2026, articles par requête dans Factiva
# et rapport entre Factiva et Eureka (tableau 2)
pub_2023 <- openalex$publications[openalex$annee == 2023]
pub_2026 <- openalex$publications[openalex$annee == 2026]
articles_q <- factiva |> group_by(requete) |> summarise(articles = sum(articles))
# nombre de fois où Factiva trouve plus d'articles qu'Eureka (tableau 2)
ratio_factiva <- round(outils$resultats[outils$outil == "Factiva (Dow Jones)"] /
                         outils$resultats[outils$outil == "Eureka (Cision)"])

# Nombre de cas par type d'acteur : 1 isolés, 2 cellules, 3 communautés, 4 organisations
eff <- table(cas$encastrement)

# Hypothèses : nombres de cas par groupe
k_iso <- sum(cas$attaque[cas$isole]);               n_iso <- sum(cas$isole)
k_autres <- sum(cas$attaque[!cas$isole]);           n_autres <- sum(!cas$isole)
n_com <- sum(cas$encastrement == 3)
k_org <- sum(cas$attaque[cas$encastrement == 4]);   n_org <- sum(cas$encastrement == 4)
im_iso <- sum(cas$imitation[cas$isole])
im_com <- sum(cas$imitation[cas$encastrement == 3])

# Limites : comment les cas sont devenus publics
iso_conv <- sum(cas$conversations[cas$isole])               # isolés : par leurs conversations
com_pub <- sum(!cas$conversations[cas$encastrement == 3])   # communautés : autrement
conv_periode <- cas |> group_by(periode) |> summarise(k = sum(conversations), n = n())


# 6. Résumé dans la console (quand on lance le script seul) ----------------

print(tab_h1); print(test_h1$p.value)
print(tab_h2); print(test_h2$p.value)
print(tab_h3); print(test_h3$p.value)
