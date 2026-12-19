# Optimisation de l’affichage sur ordinateur et mobile

Dans une nouvelle conversation du projet **SiteWeb**, écrire « Optimisation ». Reprendre directement la première vérification restante, corriger les défauts constatés et contrôler le résultat.

## Reprise

**19 décembre 2026 · Défilement par étapes, après retour de Gatien.** Il trouvait le défilement encore pénible : arrêts en pleine transition et passages sautés. Aucun déploiement.

- Le recentrage maison (glissement après 260 ms) est remplacé par des positions d’accroche natives, une par arrêt, avec `scroll-snap-stop:always`. La molette et le balayage sont pris en charge pour avancer d’un arrêt exactement par geste. La caméra rejoint la page avec un départ progressif et une vitesse plafonnée (`unit*.0017` par milliseconde dans `tick()`).
- Les temps morts après chaque arrêt sont réduits (`pause*.45` dans `stop()`). La piste passe d’environ 43 500 à 26 300 px à 390 × 844. Les textes longs se lisent par paliers de moins d’un demi-écran.
- Retirés à sa demande : les flèches « In the lab », « In the archives »… des panneaux About et les étiquettes noires de transition. « Data everywhere » s’ouvre dans une fenêtre (`dialog.lightbox`).
- Contrôles dans le navigateur intégré de Claude, aperçu HTTP local. À 1024 × 768 : un cran de molette avance d’un arrêt, dix crans d’un seul arrêt, deux crans en arrière d’un arrêt, trois crans espacés de trois arrêts, flèche bas et page suivante d’un arrêt. À 390 × 844 avec toucher simulé par événements : chaque balayage avance d’un arrêt ou d’un palier de lecture, un appui de 5 px ne bouge pas, livres 1 à 4 enchaînés, ancres `#expose`, `#work-1`, `#history-talks`, `#work-19` et pied de page atteints. Fenêtre fermée par la croix, un clic à côté et Échap. Console sans erreur.
- Limites : aucun essai sur téléphone physique, pavé tactile réel, Safari ou Firefox. Le balayage a été simulé par événements, sans inertie réelle. Réduction des animations et paysage mobile non retestés.

- Suite du même jour : Gatien trouvait trop rapides la plongée vers la cathédrale et le passage d’un livre à l’autre. La vitesse plafond de la caméra dépend maintenant de la zone dans `tick()` (`pace` : .0008 pour la plongée, .0009 pour les livres, .0017 ailleurs). Gatien a ensuite demandé de ralentir encore les livres : valeur passée à .0006, durée non remesurée (environ 3,3 s attendues). Puis, toujours à sa demande : couverture montrée moins longtemps (ouverture dès .6 de la course dans `js/reader.js`, course d’ouverture ramenée à `unit*.95`) et courte pause livre rangé avant de prendre le suivant (écart entre deux livres porté de `unit*.045` à `unit*.18`). Mesuré à 1024 × 768 dans le navigateur intégré, livre 1 vers 2 : 3,3 s au total, dont 0,3 s livre rangé et 1,0 s de couverture fermée face au lecteur (environ 0,4 s au dépôt, 0,6 s à la prise). Le sens retour déroule la même séquence. Le volet tournait par moments à 12 images par seconde, ce qui étire les durées : seule la première mesure, à cadence normale, est retenue. Durées mesurées à 1024 × 768 dans le navigateur intégré : plongée 2,0 s, livre 1 vers 2 2,3 s, retour 2,1 s, contre 0,7 s entre deux panneaux About.

- 20 décembre 2026 · Signalement en attente : Gatien a vu le site « tout cassé » sur un iPad en paysage. Le site en ligne est encore la version du 16 décembre, sans les changements de cette session. Non reproduit sous Chromium à 1180 × 746 et 1024 × 585 (accueil, About, écran, paillasse, livre, conférences, console sans erreur) : le défaut est donc propre à Safari. Écarté : la mémoire des canevas (24 Mo). Piste non vérifiée : un iPadOS antérieur à 16, qui ignore les unités `cqw`/`cqh`, `@container` et `roundRect` (appel non protégé dans `js/talks.js`). Gatien a confirmé qu’il s’agit d’un vieil iPad (modèle et version non précisés). Correctif appliqué : les unités `cqw`/`cqh` des feuilles `css/profile.css` et `css/tour.css` passent par les variables `--cw` et `--ch` ; là où ces unités manquent, la fin de `js/library.js` donne à chaque conteneur (`.jacket`, `.display`, `.chapter`) sa taille en pixels. `overflow:hidden` précède `overflow:clip` et `roundRect` est protégé dans `js/talks.js`. Contrôle sous Chromium à 1024 × 670 : repli simulé (unités neutralisées), neuf tailles relevées identiques à l’affichage normal, console sans erreur. Limites : jamais essayé sur Safari ni sur l’iPad ; les règles `@container` restent ignorées par ces navigateurs ; un iPad antérieur à iPadOS 15.4 buterait sur d’autres fonctions (`:has`, `svh`, `inert`, `findLastIndex`).

**Prochain essai utile.** Sur téléphone puis au pavé tactile, vérifier qu’un geste donne bien un seul arrêt. Si la caméra paraît lente ou rapide, ajuster `unit*.0017` dans `tick()`. Si un geste au pavé tactile donne deux arrêts, allonger les délais 140 et 520 ms de l’écouteur `wheel`.

**19 décembre 2026 · Audit, allègement et premier travail sur le défilement tactile.** Aucun déploiement. La version en ligne reste celle du 16 décembre.

- Défilement tactile dans `js/library.js` (recentrage remplacé depuis, voir ci-dessus) : piste raccourcie d’environ 17 % sur pointeur tactile. Un repli de la barre d’adresse (même largeur, hauteur modifiée de moins de 22 %) ne recalcule plus la scène pendant le geste : la hauteur est tenue par `--stage` et l’adaptation attend l’arrêt du défilement.
- Mises en page forcées retirées du rendu de chaque image : position de lecture des textes, mesures du livre dans `js/reader.js`, largeur de la carte dans `js/talks.js`. Écritures répétées évitées dans la barre supérieure, les panneaux About, le pied de page et les états `inert`. Carte des conférences dessinée en 640 × 480 sur téléphone.
- Poids du premier chargement passé de 3,4 Mo à 2,3 Mo : `img/308p45-min.webp`, `img/XiAn-min.webp`, `img/portrait.webp` (800 px). `js/land.js` se charge après l’affichage de la page.
- Ajout de `robots.txt`, `sitemap.xml`, `llms.txt` et `img/share.jpg` (1200 × 630). Les données structurées citent les onze travaux. Ces fichiers de la racine sont à publier avec `index.html`, `css/`, `js/` et `img/`.
- Affichage : voile plus dense derrière le livre ouvert, mention de crédit masquée sur les notices en portrait étroit, photo de Xi’an élargie sur la diapositive d’introduction des conférences.
- Fichiers hérités du thème Bootstrap supprimés (`vendor/`, `scss/`, `gulpfile.js`, `package.json`, `css/resume*`, `js/resume*`, `img/orbits.svg`). Originaux déplacés dans `sources/` : les deux PNG et `profil.jpg`.
- Contrôles dans le navigateur intégré de Claude sur un aperçu HTTP local, à 1024 × 768 et en émulation 390 × 844 : parcours par ancres, livres 3 et 4, notices, carte de Xi’an, console sans erreur, aucun débordement horizontal, aucune image manquante. Toucher simulé par événements : la vue reste immobile doigt posé puis glisse vers `#shelf-1-2` au lâcher. Passage de 844 à 790 px de haut : scène inchangée sur le moment, adaptée après l’arrêt. Syntaxe JavaScript et date contrôlées.
- Limites : la fluidité réelle n’est pas mesurable dans ce volet, limité à 30 images par seconde. Aucun essai sur téléphone physique, Safari iOS, paysage mobile ni réduction des animations depuis ces changements.

**Essai antérieur.** Sur téléphone physique après publication, parcourir de l’accueil à `#shelf-2-1` en inversant plusieurs fois le sens pour faire replier et réapparaître la barre d’adresse, puis ouvrir un livre et la frise de `#work-19`. Si la piste paraît encore longue, réduire le facteur `.8` de `unit` dans `measure()`.

**16 décembre 2026 · Explication de la mise à jour sur GitHub terminée.** Aucun changement du site ni déploiement. Le dossier local n’est pas un dépôt Git. Le DNS de `www.gatienr.com` pointe vers Vercel. Pour la page principale, transférer ensemble `index.html`, `css/`, `js/` et `img/` (47 fichiers au total). Date vérifiée avec `node scripts/update-date.mjs --check`. Avant une éventuelle publication, retrouver le dépôt et la branche de production dans les paramètres du projet Vercel. Ces deux éléments restent à confirmer.

**16 décembre 2026 · Première passe terminée.** La comparaison de `#page-top` et de `#electrophoresis`, puis le contrôle du parcours complet, sont faits. Aucun déploiement.

- En portrait étroit, la présentation et les coordonnées précèdent la vue de Strasbourg. La couverture sans caméra tient dans la largeur de l’écran. Le menu garde les cinq étapes et les accès directs.
- Les dimensions des supports et la distance de la caméra s’adaptent ensemble. Le corps des textes du laboratoire et des notices, mesuré après projection, atteint 16 px en portrait et 15 px en paysage sur les téléphones de référence. À 390 × 844, il était inférieur à 6 px sur `#shelf-2-2`. Le défilement continu donne accès aux fins de texte et aux liens.
- Les quatre volumes conservent leurs deux pages et une taille de texte commune. La charnière est horizontale en portrait. La rotation conserve l’étape de la visite et la progression dans les textes longs. La barre inférieure garde les deux flèches et les 29 repères. La frise suit la conférence active et peut défiler horizontalement.
- Contrôles sur `index.html` dans Chrome sous Windows, avec Playwright. Parcours des arrêts à 1280 × 720, 1440 × 900, 360 × 800, 390 × 844, 800 × 360 et 844 × 390. Inspection du rendu WebGL 2 et du repli Canvas. Contrôles complémentaires à 320 × 568, 568 × 320, 375 × 667, 768 × 1024 et 1024 × 768. Lecture sans caméra vérifiée sur les six formats de référence.
- Essais de liens directs, clavier, molette, balayages dans les deux sens et appui tactile simulé sur chacun des 29 repères à 360 × 800. Vérification des couvertures, de la fermeture et du retour au rayon, de la photo, de la carte de Xi’an, du dernier événement à Aarhus, du pied de page et du retour en haut. Rotation sur `#shelf-4-3`, `#electrophoresis`, `#work-19` et le pied de page. Syntaxe JavaScript et synchronisation de la date contrôlées.

**Essai antérieur encore ouvert.** Sur téléphone physique, ouvrir `#electrophoresis`, atteindre « Full text », tourner l’appareil, puis passer à `#work-19` et manipuler la frise pendant le repli des barres du navigateur. Les changements de hauteur ont été simulés dans Chrome. Safari iOS et Chrome Android sur appareil restent à vérifier. Le rattachement du fac-similé est signalé dans la fiche Contenu.

## Périmètre

Adapter tailles de texte, retours à la ligne, espacements, cadrage, hauteur disponible, commandes tactiles et comportement au redimensionnement. Ajuster les calculs de caméra ou de livre quand le format l’exige. Conserver le sens de la visite, son ordre, les arrêts, la direction artistique et les mouvements de référence.

Garder les textes et titres complets, les œuvres, les onze illustrations, les couvertures, les cartes, les dates, les liens, les ancres et les métadonnées. Résoudre un débordement par la mise en page. Si une réécriture semble utile, la proposer dans la fiche Contenu. L’actualisation de la date de modification reste commune aux deux volets.

## Parcours de contrôle

Prendre comme repères 1280 × 720 et 1440 × 900 sur ordinateur, 390 × 844 et 360 × 800 en portrait, puis une rotation en paysage. Ces dimensions servent aux essais. Choisir les seuils de mise en page selon les problèmes observés.

| Étape | À vérifier |
| --- | --- |
| `#page-top` → `#shelf-about` | Portrait, coordonnées, entrée, menu et liens visibles. Contrôler aussi le minimum de 645 px de la couverture en lecture sans caméra dans `css/profile.css`. |
| `#data` → `#innovation` → `#installer-sante` | Lire les textes jusqu’au bout avec les graphiques et légendes. Mesurer la taille réellement affichée après les transformations de la caméra dans `js/library.js`. |
| `#these` → `#shelf-4-3` | Couverture, deux pages, accès au fac-similé, commandes et fermeture. Vérifier les quatre volumes et la rotation en cours de lecture dans `js/reader.js` et `css/reader.css`. |
| `#expose` → `#work-1` → `#leray-bourbaki` → `#electrophoresis` | Présentation lisible avant le premier article. Vérifier titres longs, images carrées, liens et barre inférieure. Contrôler les 29 repères au toucher, sans dépendre du survol. |
| `#history-talks` → `#work-19` → pied de page | Photo, frise, carte de Xi’an, dernier événement et retour en haut. Veiller à garder l’écran dégagé quand les barres du navigateur changent de hauteur. |

Tester les deux sens du défilement, le clavier, le tactile, une arrivée par lien direct et la lecture avec réduction des animations. Vérifier que le changement d’orientation conserve le sujet et la position. Distinguer une émulation de navigateur d’un essai sur appareil physique.

## Clôture et reprise suivante

Dans « Reprise », noter les dimensions réellement testées, les corrections, les points encore ouverts avec leur ancre et le prochain essai utile. Lors d’une passe ultérieure, cibler d’abord les éléments modifiés depuis la dernière vérification. Appliquer la clôture commune d’[AGENTS.md](../AGENTS.md).
