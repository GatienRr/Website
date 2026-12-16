# Optimisation de l’affichage sur ordinateur et mobile

Dans une nouvelle conversation du projet **SiteWeb**, écrire « Optimisation ». Reprendre directement la première vérification restante, corriger les défauts constatés et contrôler le résultat.

## Reprise

**16 décembre 2026 · Explication de la mise à jour sur GitHub terminée.** Aucun changement du site ni déploiement. Le dossier local n’est pas un dépôt Git. Le DNS de `www.gatienr.com` pointe vers Vercel. Pour la page principale, transférer ensemble `index.html`, `css/`, `js/` et `img/` (47 fichiers au total). Date vérifiée avec `node scripts/update-date.mjs --check`. Avant une éventuelle publication, retrouver le dépôt et la branche de production dans les paramètres du projet Vercel. Ces deux éléments restent à confirmer.

**16 décembre 2026 · Première passe terminée.** La comparaison de `#page-top` et de `#electrophoresis`, puis le contrôle du parcours complet, sont faits. Aucun déploiement.

- En portrait étroit, la présentation et les coordonnées précèdent la vue de Strasbourg. La couverture sans caméra tient dans la largeur de l’écran. Le menu garde les cinq étapes et les accès directs.
- Les dimensions des supports et la distance de la caméra s’adaptent ensemble. Le corps des textes du laboratoire et des notices, mesuré après projection, atteint 16 px en portrait et 15 px en paysage sur les téléphones de référence. À 390 × 844, il était inférieur à 6 px sur `#shelf-2-2`. Le défilement continu donne accès aux fins de texte et aux liens.
- Les quatre volumes conservent leurs deux pages et une taille de texte commune. La charnière est horizontale en portrait. La rotation conserve l’étape de la visite et la progression dans les textes longs. La barre inférieure garde les deux flèches et les 29 repères. La frise suit la conférence active et peut défiler horizontalement.
- Contrôles sur `index.html` dans Chrome sous Windows, avec Playwright. Parcours des arrêts à 1280 × 720, 1440 × 900, 360 × 800, 390 × 844, 800 × 360 et 844 × 390. Inspection du rendu WebGL 2 et du repli Canvas. Contrôles complémentaires à 320 × 568, 568 × 320, 375 × 667, 768 × 1024 et 1024 × 768. Lecture sans caméra vérifiée sur les six formats de référence.
- Essais de liens directs, clavier, molette, balayages dans les deux sens et appui tactile simulé sur chacun des 29 repères à 360 × 800. Vérification des couvertures, de la fermeture et du retour au rayon, de la photo, de la carte de Xi’an, du dernier événement à Aarhus, du pied de page et du retour en haut. Rotation sur `#shelf-4-3`, `#electrophoresis`, `#work-19` et le pied de page. Syntaxe JavaScript et synchronisation de la date contrôlées.

**Prochain essai utile.** Sur téléphone physique, ouvrir `#electrophoresis`, atteindre « Full text », tourner l’appareil, puis passer à `#work-19` et manipuler la frise pendant le repli des barres du navigateur. Les changements de hauteur ont été simulés dans Chrome. Safari iOS et Chrome Android sur appareil restent à vérifier. Le rattachement du fac-similé est signalé dans la fiche Contenu.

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
