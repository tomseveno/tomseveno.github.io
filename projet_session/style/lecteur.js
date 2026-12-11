/* Projet de session POL-6078 : outils pour le lecteur.
   Le même fichier sert à la page française et à la page anglaise :
   la langue est celle de la balise <html lang="...">. */
$(window).on('load', function () {
  var EN = /^en/i.test(document.documentElement.lang || '');
  var t = function (fr, en) { return EN ? en : fr; };
  var racine = document.documentElement;
  var memoire = function (cle, valeur) {
    try { if (valeur === undefined) return localStorage.getItem(cle); localStorage.setItem(cle, valeur); } catch (e) { return null; }
  };

  // Boutons d'affichage du code
  var libelle = function (id, ouvert) {
    $('button[data-target="#' + id + '"] span').text(ouvert ? t('Masquer le code', 'Hide code') : t('Afficher le code', 'Show code'));
  };
  $('div.r-code-collapse').each(function () {
    libelle(this.id, $('button[data-target="#' + this.id + '"]').attr('aria-expanded') === 'true');
  });
  $('div.r-code-collapse')
    .on('show.bs.collapse', function () { libelle(this.id, true); })
    .on('hide.bs.collapse', function () { libelle(this.id, false); });
  $('#rmd-show-all-code').text(t('Afficher tout le code', 'Show all code'));
  $('#rmd-hide-all-code').text(t('Masquer tout le code', 'Hide all code'));
  $('#rmd-download-source').text(t('Télécharger le fichier Rmd', 'Download the Rmd file'));

  // « Figure 1. » et « Tableau 1. » en gras au début des légendes
  $('.caption, caption').each(function () {
    this.innerHTML = this.innerHTML.replace(/^(\s*)((?:Figure|Tableau|Table)(?:\s|&nbsp;)+\d+\.)/, '$1<b>$2</b>');
  });

  // Filtres du tableau des cas : « All » devient « Tous » en français
  if (!EN) $('.datatables thead input[placeholder="All"]').attr('placeholder', 'Tous');

  // Titre du sommaire
  $('#TOC').prepend('<p class="toc-titre">' + t('Sommaire', 'Contents') + '</p>');

  // Repère au-dessus de chacune des quatre étapes, avec l'étape correspondante du cycle de recherche
  var cycle = [t('Question, théorie et hypothèses', 'Question, theory and hypotheses'),
               t('Méthodologie', 'Methodology'), t('Résultats', 'Results'), 'Conclusion'];
  for (var n = 1; n <= 4; n++) {
    var barres = '';
    for (var k = 1; k <= 4; k++) barres += '<i' + (k <= n ? ' class="fait"' : '') + '></i>';
    $('#etape' + n + ' > h1').before('<p class="etape-repere"><span class="etape-barres" aria-hidden="true">'
      + barres + '</span>' + t('Étape ', 'Step ') + n + t(' sur 4', ' of 4') + ' · ' + cycle[n - 1] + '</p>');
  }

  // Temps de lecture complet et en diagonale, et version PDF, sous le sous-titre
  var compter = function (selecteur) {
    var total = 0;
    $(selecteur).each(function () {
      var copie = $(this).clone();
      copie.find('pre, script, style, .html-widget, .ancre, .outils-etape, .etape-repere').remove();
      total += copie.text().split(/\s+/).filter(Boolean).length;
    });
    return total;
  };
  var etapes = '#etape1, #etape2, #etape3, #etape4';
  var complet = Math.max(1, Math.round(compter(etapes) / 230));
  var survol = compter('.resume') + compter($(etapes).find('h1, h2, .caption, caption').toArray())
             + compter('#synthese, #reponse');
  var diagonale = Math.max(1, Math.round(survol / 230 + 0.25 * $('.figure, .html-widget').length));
  $('<p class="infos-lecture">' + t('Lecture complète : environ ', 'Full read: about ') + complet + ' min · '
    + t('en diagonale\u00a0: environ ', 'skimming: about ') + diagonale + ' min · '
    + '<a href="#" id="imprimer">' + t('version PDF', 'PDF version') + '</a></p>').insertAfter('#header .subtitle');
  $('#imprimer').on('click', function (e) { e.preventDefault(); window.print(); });

  // Section en cours de lecture (sert au changement de langue et à la reprise)
  var sections = $('.section.level1, .section.level2').filter(function () {
    return this.id && !$(this).closest('.tab-pane').length;
  });
  var sectionCourante = function () {
    var courante = null;
    sections.each(function () { if (this.getBoundingClientRect().top < 140) courante = this; });
    return courante;
  };
  var titreDe = function (section) {
    var titre = $(section).children('h1, h2').first().clone();
    titre.find('.ancre').remove();
    return $.trim(titre.text().replace(/\s+/g, ' '));
  };

  // Barre en haut à droite : code, langue, taille du texte, mode sombre, mode lecture
  var autrePage = EN ? 'projet.html' : 'projet_en.html';
  $('body').prepend('<div id="barre" role="toolbar" aria-label="' + t('Options de lecture', 'Reading options') + '"></div>');
  var barre = $('#barre');
  var menuCode = $('#header .btn-group').first();
  if (menuCode.length) {
    menuCode.removeClass('pull-right float-right').appendTo(barre);
    barre.append('<span class="sep" aria-hidden="true"></span>');
  }
  barre.append('<a id="langue" href="' + autrePage + '" hreflang="' + t('en', 'fr') + '" lang="' + t('en', 'fr') + '" title="'
    + t('Read this page in English', 'Lire cette page en français') + '">' + t('English', 'Français') + '</a>'
    + '<span class="sep" aria-hidden="true"></span>'
    + '<button type="button" data-action="moins" title="' + t('Réduire le texte', 'Smaller text') + ' (−)" aria-label="' + t('Réduire le texte', 'Smaller text') + '" aria-keyshortcuts="-">A−</button>'
    + '<button type="button" data-action="plus" title="' + t('Agrandir le texte', 'Larger text') + ' (+)" aria-label="' + t('Agrandir le texte', 'Larger text') + '" aria-keyshortcuts="+">A+</button>'
    + '<button type="button" data-action="theme" aria-pressed="false" aria-keyshortcuts="S"><svg viewBox="0 0 16 16" width="15" height="15" aria-hidden="true"><circle cx="8" cy="8" r="6" fill="none" stroke="currentColor" stroke-width="1.5"/><path d="M8 2a6 6 0 0 1 0 12z" fill="currentColor"/></svg></button>'
    + '<button type="button" data-action="lecture" aria-pressed="false" aria-keyshortcuts="L"><svg viewBox="0 0 16 16" width="15" height="15" aria-hidden="true"><rect x="2" y="3" width="12" height="10" rx="1" fill="none" stroke="currentColor" stroke-width="1.5"/><path d="M6.2 3v10" stroke="currentColor" stroke-width="1.5"/></svg></button>');
  // En changeant de langue, on arrive à la même section
  $('#langue').on('click', function (e) {
    var s = sectionCourante();
    if (s && $(window).scrollTop() > 200) {
      e.preventDefault();
      location.href = autrePage + '#' + s.id;
    }
  });

  var tailles = [16, 17, 18, 19.5, 21];
  var taille = parseFloat(memoire('projet-taille')) || parseFloat(getComputedStyle(document.body).fontSize) || 18;
  var rangTaille = function () {
    var meilleur = 0;
    tailles.forEach(function (v, i) { if (Math.abs(v - taille) < Math.abs(tailles[meilleur] - taille)) meilleur = i; });
    return meilleur;
  };
  var majBoutons = function () {
    var sombre = racine.classList.contains('sombre'), lecture = racine.classList.contains('lecture');
    $('[data-action="theme"]').attr({ 'aria-pressed': sombre,
      title: (sombre ? t('Mode clair', 'Light mode') : t('Mode sombre', 'Dark mode')) + ' (S)',
      'aria-label': sombre ? t('Mode clair', 'Light mode') : t('Mode sombre', 'Dark mode') });
    $('[data-action="lecture"]').attr({ 'aria-pressed': lecture, 'aria-label': t('Mode lecture', 'Reading mode'),
      title: (lecture ? t('Afficher le sommaire', 'Show the contents') : t('Mode lecture : masquer le sommaire', 'Reading mode: hide the contents')) + ' (L)' });
  };
  majBoutons();

  // Barre de progression et retour en haut
  $('body').append('<div id="progression" aria-hidden="true"></div><button type="button" id="haut" aria-label="'
    + t('Revenir en haut de la page', 'Back to top') + '">↑</button>');
  var defilement = function () {
    var h = $(document).height() - $(window).height(), y = $(window).scrollTop();
    $('#progression').css('width', (h > 0 ? 100 * y / h : 0) + '%');
    $('#haut').toggleClass('visible', y > 700);
  };
  $(window).on('scroll resize', defilement);
  defilement();
  $('#haut').on('click', function () { window.scrollTo({ top: 0, behavior: 'smooth' }); });

  barre.on('click', 'button[data-action]', function () {
    var action = $(this).data('action');
    if (action === 'moins' || action === 'plus') {
      taille = tailles[Math.max(0, Math.min(tailles.length - 1, rangTaille() + (action === 'plus' ? 1 : -1)))];
      racine.style.setProperty('--taille', taille + 'px');
      memoire('projet-taille', taille);
    } else if (action === 'theme') {
      racine.classList.toggle('sombre');
      memoire('projet-theme', racine.classList.contains('sombre') ? 'sombre' : 'clair');
    } else if (action === 'lecture') {
      racine.classList.toggle('lecture');
      memoire('projet-lecture', racine.classList.contains('lecture') ? 'oui' : 'non');
      $(window).trigger('resize');
    }
    majBoutons();
    defilement();
  });

  // Petit message temporaire en bas de l'écran
  $('body').append('<div id="notification" role="status" aria-live="polite"></div>');
  var minuterieNote;
  var notifier = function (texte) {
    clearTimeout(minuterieNote);
    $('#notification').text(texte).addClass('visible');
    minuterieNote = setTimeout(function () { $('#notification').removeClass('visible'); }, 2200);
  };

  // Mettre brièvement en évidence le titre de la section atteinte
  var signaler = function (id) {
    var titre = $(document.getElementById(id)).children('h1, h2, h3').first();
    titre.removeClass('eclair');
    setTimeout(function () { titre.addClass('eclair'); }, 30);
    setTimeout(function () { titre.removeClass('eclair'); }, 2300);
  };
  $('.parcours a').on('click', function () { signaler(decodeURIComponent($(this).attr('href').slice(1))); });

  // Agrandir une figure au clic
  $('body').append('<div id="loupe" role="dialog" aria-label="' + t('Figure agrandie', 'Enlarged figure') + '" hidden><img alt=""><p></p></div>');
  $('.figure img').addClass('agrandissable').attr('title', t('Cliquer pour agrandir', 'Click to enlarge')).on('click', function () {
    $('#loupe img').attr('src', this.src).attr('alt', this.alt);
    $('#loupe p').text($(this).closest('.figure').find('.caption').text());
    $('#loupe').removeAttr('hidden');
  });
  $('#loupe').on('click', function () { $(this).attr('hidden', true); });
  $(document).on('keydown', function (e) { if (e.key === 'Escape') $('#loupe, #apercu').attr('hidden', true); });

  // Aperçu des références et des notes au survol de la souris
  if (window.matchMedia && window.matchMedia('(hover: hover)').matches) {
    $('body').append('<div id="apercu" role="tooltip" hidden></div>');
    var apercu = $('#apercu'), minuterieApercu;
    var montrer = function (lien) {
      var cible = document.getElementById(decodeURIComponent(lien.getAttribute('href').slice(1)));
      if (!cible) return;
      clearTimeout(minuterieApercu);
      var contenu = $(cible).clone();
      contenu.find('.footnote-back').remove();
      apercu.css({ left: 0, top: 0 }).html(contenu.html()).removeAttr('hidden');
      var r = lien.getBoundingClientRect(), l = apercu.outerWidth(), h = apercu.outerHeight();
      var gauche = Math.max(12, Math.min(r.left, window.innerWidth - l - 12));
      var haut = r.bottom + 8;
      if (haut + h > window.innerHeight - 12) haut = Math.max(12, r.top - h - 8);
      apercu.css({ left: gauche, top: haut });
    };
    var cacher = function () { minuterieApercu = setTimeout(function () { apercu.attr('hidden', true); }, 200); };
    $(document)
      .on('mouseenter focusin', '.citation a[href^="#ref-"], a.footnote-ref', function () { montrer(this); })
      .on('mouseleave focusout', '.citation a[href^="#ref-"], a.footnote-ref', cacher);
    apercu.on('mouseenter', function () { clearTimeout(minuterieApercu); }).on('mouseleave', cacher);
    $(window).on('scroll', function () { apercu.attr('hidden', true); });
  }

  // Reprendre la lecture là où on s'était arrêté
  var dernierePosition = memoire('projet-position');
  var minuteriePosition;
  $(window).on('scroll', function () {
    clearTimeout(minuteriePosition);
    minuteriePosition = setTimeout(function () {
      var y = $(window).scrollTop(), s = sectionCourante();
      memoire('projet-position', s && s.id !== 'etape1' && y > 600 ? s.id : '');
      if (y > 900) $('#reprise').remove();
    }, 400);
  });
  setTimeout(function () {
    var cible = dernierePosition && document.getElementById(dernierePosition);
    if (!cible || location.hash || $(window).scrollTop() > 300) return;
    $('body').append('<div id="reprise" role="status"><span>' + t('Reprendre la lecture à ', 'Resume reading at ') + '<strong></strong>'
      + t(' ?', '?') + '</span>'
      + '<button type="button" class="reprise-oui">' + t('Reprendre', 'Resume') + '</button>'
      + '<button type="button" class="reprise-non" aria-label="' + t('Fermer', 'Close') + '">×</button></div>');
    $('#reprise strong').text(titreDe(cible));
    $('#reprise .reprise-oui').on('click', function () {
      $('#reprise').remove();
      window.scrollTo({ top: $(cible).offset().top - 16, behavior: 'smooth' });
      signaler(cible.id);
    });
    $('#reprise .reprise-non').on('click', function () { $('#reprise').remove(); });
    setTimeout(function () { $('#reprise').addClass('visible'); }, 30);
  }, 600);

  // Arrivée par un lien vers une section (par exemple depuis l'autre langue) : titre mis en évidence
  if (location.hash.length > 1) signaler(decodeURIComponent(location.hash.slice(1)));

  // Raccourcis clavier (sauf pendant la saisie dans un champ)
  $(document).on('keydown', function (e) {
    if (e.ctrlKey || e.metaKey || e.altKey || $(e.target).is('input, textarea, select, [contenteditable]')) return;
    var action = { '+': 'plus', '=': 'plus', '-': 'moins', 's': 'theme', 'l': 'lecture' }[(e.key || '').toLowerCase()];
    if (!action) return;
    e.preventDefault();
    barre.find('[data-action="' + action + '"]').trigger('click');
  });
});
