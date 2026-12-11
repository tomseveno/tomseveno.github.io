# Site personnel de Tom Séveno

Site web personnel hébergé avec GitHub Pages : <https://tomseveno.github.io>

Je l'ai réalisé dans le cadre du cours POL-6078 Outils numériques en sciences sociales (Université Laval, automne 2026).

## Organisation du dépôt

- `index.html` : la page du site (structure, styles et scripts)
- `images/` : ma photo et les logos de GitHub et LinkedIn
- `capsule/` : l'aperçu de ma capsule d'analyse critique sur l'outil Perma.cc (la vidéo est sur YouTube)
- `cv/` : mon CV en LaTeX (`cv.tex`), sa version PDF (`cv.pdf`) et son aperçu (`cv.png`)
- `projet_session/` : mon projet de session, « Calcul ou imitation ? L'appropriation de l'intelligence artificielle générative par les organisations terroristes et les acteurs isolés (2022-2026) », en R Markdown

## Le projet de session

Le projet est publié en français (`projet.html`) et en anglais (`projet_en.html`). Le dossier `projet_session/` contient :

- `projet.Rmd` et `projet_en.Rmd` : le texte du projet, en français et en anglais, avec le code qui produit les résultats
- `code/analyse.R` : le code R de l'analyse (préparation des données, tests et figures), lancé par les deux fichiers R Markdown
- `data/` : la base de cas et sa traduction anglaise, les nombres d'articles et de publications par année (Factiva et OpenAlex), la comparaison des outils et les requêtes Factiva
- `images/` : les figures, en français et en anglais
- `style/` : la mise en page de la page du projet et ses outils de lecture (sommaire, aperçu des références)
- `references.bib` : la bibliographie au format BibTeX
- `projet.png` : l'aperçu affiché dans la section « Mes projets » du site

Pour refaire les deux pages à partir du code, il suffit de lancer dans R, à la racine du dépôt :

```r
rmarkdown::render("projet_session/projet.Rmd")
rmarkdown::render("projet_session/projet_en.Rmd")
```

## Licence

Le dépôt est parti du gabarit fourni dans le cours. Sa licence se trouve dans `LICENSE.txt`.
