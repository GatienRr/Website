# Contenu et fil de la visite

Dans une nouvelle conversation du projet **SiteWeb**, écrire par exemple « Contenu — Ajoute cette publication… » ou « Fil — Revois le passage de la bibliothèque à la scène… ».

## Reprise

**16 décembre 2026 · Passe terminée.** Le texte, la direction visuelle, la mise en forme de référence et le déroulé actuel sont prêts pour l’adaptation aux écrans. Aucune nouvelle demande éditoriale en attente. Si Gatien ouvre ce volet avec le seul mot « Contenu », lui demander ce qu’il souhaite ajouter ou modifier.

- Les transitions à la molette ont été revues dans les deux sens. Les couvertures restent plus longtemps face au lecteur. Le rayon reste centré et accessible après fermeture. La présentation de la scène garde son temps de lecture avant le premier article.
- Les six travaux d’histoire et les cinq publications médicales ont chacun une illustration originale en WebP, avec une description anglaise. Les scènes historiques et les courbes scientifiques sont illustratives. Les dix-huit conférences gardent la frise, la photo d’introduction et la carte.
- Le pied de page affiche « Last updated: December 2026. » dans le navigateur. La synchronisation avec les métadonnées a été testée en simulant le passage à janvier 2027, heure de Paris.
- Vérifié dans Chromium à 1280 × 720 sur un aperçu HTTP local. Contrôles de la plongée, du pivot paillasse–rayon, des livres à la molette et au clavier, de l’arrivée sur scène, des accès directs et des onze associations publication–image. Pas de déploiement. La vérification multi-écrans relève de la fiche Optimisation.

### Retouches de texte du 19 décembre 2026

Faites à la demande de Gatien pendant la passe d’optimisation. Anglais des volumes `#shelf-4-3` et `#shelf-4-4` repris (« 20th century » dans le titre du quatrième). Capitales accentuées dans « À l’origine de Bourbaki », « Étude de… » et « À la façon d’un poème ». Tous les liens externes s’ouvrent dans un nouvel onglet. Les illustrations du fac-similé et de Xi’an sont en WebP. À relire par Gatien.

### Point relevé pendant l’optimisation du 16 décembre 2026

Le lien « View manuscript » vient de la figure du premier volume (`#shelf-4-1`). Le troisième volume (`#shelf-4-3`) utilise le même fac-similé en couverture et contient le lien vers le catalogue de l’IRMA. Le rattachement des liens a été conservé. Si Gatien souhaite aussi un accès direct au fac-similé depuis le troisième livre, traiter ce point ici.

## Pour une prochaine demande

1. Partir de la version présente dans le dossier. Respecter les adaptations d’affichage déjà réalisées. Modifier uniquement le contenu, le style ou le mouvement demandé.
2. Garder les contenus dans `index.html`. Conserver les identifiants des notices existantes, même si leur position change. Vérifier les liens, les dates, les crédits, les descriptions d’images et les métadonnées concernées.
3. Pour une publication, placer son `img.publication-art` dans la même `.leaf` que l’article. `js/exhibits.js` reprend cette image pour la projection. Pour une conférence, contrôler `data-city`, le `time`, la frise et les villes de `js/talks.js`. Si le nombre de travaux change, vérifier aussi les repères de groupes dans `js/profile.js`.
4. Contrôler le passage modifié, les deux transitions voisines et l’accès par ancre. Signaler les éléments à retester sur ordinateur et mobile dans la fiche Optimisation. Appliquer la clôture commune d’[AGENTS.md](../AGENTS.md).

**Tirets retirés le 20 décembre 2026.** À la demande de Gatien, les 28 tirets cadratins des textes de `index.html` sont remplacés selon le contexte (virgule, deux-points, parenthèses, point médian dans les sous-titres). Ne pas en réintroduire. Les tirets des plages de dates sont conservés. Trois titres d’événements ont changé de ponctuation et restent à confronter aux intitulés officiels : « Maurice Fréchet : Les mathématiques et le concret », « Second Joint Congress of Mathematics: AMS, EMS & SMF », « Universals’ Locales: International and Global History… ». Contrôle : plus aucun cadratin dans le fichier, données structurées valides ; pas de relecture à l’écran.
