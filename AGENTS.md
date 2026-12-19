# Mémoire du projet — Site personnel de Gatien Ricotier

Répondre en français. Le site reste en anglais, avec les titres et les noms propres dans leur langue d’origine. Les demandes les plus récentes de Gatien sont prioritaires.

## Ouvrir une nouvelle session dans SiteWeb

Chaque session reprend les fichiers du projet, sans dépendre de l’historique du chat. Choisir le volet d’après la demande, lire sa fiche et poursuivre directement le travail indiqué.

| Début de message ou demande équivalente | Fiche à lire | Périmètre |
| --- | --- | --- |
| **Contenu**, **Fil** | [sessions/CONTENU.md](sessions/CONTENU.md) | Textes, références, images, direction visuelle et déroulé de la visite |
| **Optimisation**, **Affichage** | [sessions/OPTIMISATION.md](sessions/OPTIMISATION.md) | Lisibilité, cadrage, navigation et interactions sur ordinateur et mobile, à contenu constant |

« Continu » ou « Continue » reprend le volet déjà choisi dans la conversation. Dans une nouvelle session sans autre précision, reprendre **Optimisation**. La rubrique « Reprise » de chaque fiche indique le travail terminé, les vérifications faites et la prochaine action utile.

Préserver le travail de l’autre volet. Si une difficulté relève de l’autre session, noter le point et son ancre dans la fiche correspondante. Ne pas lancer un autre fil ou un déploiement sans demande. Conserver les liens directs, l’accessibilité et le travail SEO/GEO.

## À la fin de chaque session

1. Vérifier les changements dans leur contexte. Mettre à jour la rubrique « Reprise » de la fiche du volet traité avec la date, ce qui a changé, les contrôles réellement effectués et la suite éventuelle. Marquer une demande terminée pour éviter de la refaire.
2. Après toute modification du site, exécuter `node scripts/update-date.mjs`, puis `node scripts/update-date.mjs --check`. Le script compare le HTML et ses ressources locales, puis synchronise le mois anglais du pied de page et `ProfilePage.dateModified` avec la date de Paris. Les visites, les copies identiques et les notes de session ne doivent pas changer le mois. Garder les dates propres aux publications.
3. Signaler les limites des vérifications et donner le prochain point d’entrée utile. Une passe d’optimisation peut suivre une modification de contenu dans une nouvelle session.

Le site s’ouvre directement avec `index.html`. Pour revoir l’entrée, partir de `#page-top` car le navigateur peut rouvrir le site sur une référence.

## Parcours en place

1. **Accueil et plongée** — Portrait en couleur, rôle et coordonnées à gauche. Vue de Strasbourg à droite avec trois cigognes blanches, flèche de la cathédrale sans croix. La caméra plonge depuis la pointe vers un grand espace contemporain et lumineux. Le laboratoire reste à gauche, la bibliothèque à droite et la scène au fond. La cathédrale se voit à travers les vitres. Aucun intérieur religieux.
2. **About** (`#shelf-about`) — « Two disciplines », « In the lab », « In the archives », « A shared question ». Les panneaux ne portent ni flèche de direction ni étiquette de transition : Gatien les a fait retirer, ne pas les remettre. « Get in touch » a été retiré, les contacts de l’accueil sont conservés.
3. **Data science** (`#data`) — L’ordinateur montre la descente de gradient en relief pour « Making sense of data » (`#shelf-2-1`), puis le réseau de neurones pour « Building tools that change practice » (`#shelf-2-2`).
4. **Health innovation** (`#innovation`) — La paillasse présente l’électrophorèse des protéines sériques simulée pour B2A Innovation (`#b2a-innovation`), la carte des connaissances pour SynthéSanté et la carte de France pour S’installer en Santé. NutriSuivi a été retiré.
5. **History of mathematics** (`#these`) — Quatre livres sortent de l’étagère et s’ouvrent automatiquement. Le texte occupe les deux pages. Chaque volume est dimensionné selon son contenu, avec une taille de texte commune. Le fac-similé reste accessible par lien. Les couvertures sont visibles un instant de face et les dos portent quatre pictogrammes distincts.
6. **Publications & talks** (`#expose`) — La caméra se rapproche de la présentation générale et marque un temps de lecture. Puis défilent sur le grand écran six travaux d’histoire (`#history-publications`), cinq travaux en biologie et data science (`#medical-publications`) et dix-huit événements (`#history-talks`). Les interventions autrefois regroupées sous « Seminars » et « Novembertagung » ont leurs propres dates et ancres. La photo ouvre les conférences. Ensuite une frise cliquable descend de 2026 à 2016, avec une carte hors ligne qui se déplace entre 14 villes. Les lieux correspondent aux centres des villes. Le cadrage reste stable entre deux événements dans la même ville et prend du recul pour Xi’an.
7. **Fin de parcours** — Le pied de page indique le mois de dernière modification et « Yes, LLMs built this site. I supplied the prompts and an unreasonable amount of attention to detail. » Le fichier `LICENSE` reste en place.

## Couvertures des archives

| Ancre | Thème | Illustration |
| --- | --- | --- |
| `#shelf-4-1` | From mathematics to history | Compas et ligne du temps 2016–2021, `img/history-geometry.svg` |
| `#shelf-4-2` | Open collaboration, then and now | Contributions réunies dans un livre ouvert, `img/history-collaboration.svg` |
| `#shelf-4-3` | Henri Cartan’s drafts | Fac-similé du cahier, `img/308p45-min.webp` |
| `#shelf-4-4` | Academic positions in France | Université et tableau de carrières, `img/history-positions.svg` |

## Interactions et direction visuelle

- Visite dans les deux sens, par étapes : un geste (cran de molette, balayage, flèche du clavier) mène toujours à l’arrêt suivant, sans s’arrêter en chemin ni en sauter. Aucun clic nécessaire pour progresser ou ouvrir les livres. « Data everywhere » s’ouvre dans une fenêtre fermée par la croix, un clic à côté ou Échap. Garder les accès directs, les commandes au clavier et la version de lecture sans caméra pour la préférence système de réduction des animations.
- La barre supérieure dessine des courbes convergentes et un menu déroulant « Publications & talks » avec accès à la présentation générale. La barre inférieure de la scène comporte deux flèches et trois groupes avec un repère par référence. Le bouton à quatre carrés a été retiré pour dégager « Talks ». Conserver cet espace. Pas de compteur global en haut à droite.
- Ambiance contemporaine liée à Strasbourg. Conserver la photo en couleur sans animation du portrait. Pas de mode sombre ni de bouton de pause. Gatien a cité elghoudani.com, microsoft.ai et terminal-industries.com pour les mouvements.

## Repères techniques

- Site statique en HTML, CSS et JavaScript, sans compilation nécessaire. Le contenu, les ancres, les attributs `data-cover` et `data-city`, les dates et les métadonnées sont dans `index.html`. Les onze images de publications sont dans `img/publications/` et rattachées à leurs notices par `img.publication-art`.
- `js/library.js` organise la caméra et les distances de défilement dans `measure()`, les arrêts, le défilement inverse et les ancres. `js/exhibits.js` monte les contenus sur les différents supports. Les animations du laboratoire y sont associées aux identifiants des articles.
- `js/strasbourg.js` dessine la ville, les cigognes et la cathédrale. `js/hall.js`, `js/bays.js`, `js/lab.js`, `js/environment.js` et `js/gallery-gl.js` gèrent le décor, le rendu WebGL et le repli Canvas.
- `js/profile.js`, `js/descent.js` et `js/maps.js` contiennent les animations scientifiques, historiques et les cartes de la paillasse. `js/reader.js` et `css/reader.css` gèrent les livres, le calcul des dimensions, les couvertures et la charnière. Le rythme dépend aussi de `js/library.js`.
- `js/navigation.js` et `css/navigation.css` pilotent les deux barres. `js/talks.js` anime la frise et la carte sur les contours Natural Earth de `js/land.js`, que `js/talks.js` charge après l’affichage de la page (aucune balise dans `index.html`).
- Les arrêts sont des positions d’accroche CSS (`scroll-snap`) posées par `measure()` dans `.snap-rail`, une par arrêt et une par palier de lecture des textes longs. `js/library.js` fait avancer la molette et le balayage d’un arrêt à la fois, puis la caméra rejoint la position de la page avec une vitesse plafonnée. Sur écran tactile, la piste est raccourcie et l’adaptation au repli de la barre d’adresse attend la fin du geste. La hauteur de la scène est tenue par la variable CSS `--stage`. Les tailles relatives aux conteneurs s’écrivent `calc(n*var(--cw))` et `calc(n*var(--ch))`, jamais en `cqw`/`cqh` directs : `js/library.js` fournit ces variables aux Safari antérieurs à la version 16.
- À la racine, `robots.txt`, `sitemap.xml` et `llms.txt` accompagnent `index.html` en ligne. `scripts/update-date.mjs` synchronise aussi la date du sitemap. Le portrait affiché est `img/portrait.webp`, `img/profile.jpg` reste l’image des données structurées et `img/share.jpg` l’image de partage. Le dossier `sources/` garde des originaux hors publication. Les autres styles actifs sont `css/profile.css` et `css/tour.css`.
