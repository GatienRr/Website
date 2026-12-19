# Site personnel de Gatien Ricotier

Ouvrir [index.html](index.html#page-top) directement. Le site est statique et fonctionne sans installation ni compilation.

## Reprendre dans Codex

Ouvrir une nouvelle conversation dans le projet **SiteWeb** pour chaque passe. Les deux volets partagent les mêmes fichiers et ont chacun leur fiche de reprise.

- **[Contenu](sessions/CONTENU.md)** suivi de la demande pour les textes, les visuels et le déroulé de la visite.
- **[Optimisation](sessions/OPTIMISATION.md)** pour adapter le contenu existant aux écrans d’ordinateur et de téléphone.

[AGENTS.md](AGENTS.md) conserve les règles communes et les repères du parcours.

## Date de mise à jour

Les sessions Codex exécutent `node scripts/update-date.mjs` en clôture. La date de Paris est enregistrée dans le HTML et les métadonnées quand la page ou ses ressources locales changent. La commande `node scripts/update-date.mjs --check` vérifie la synchronisation sans écrire.

Pour une édition manuelle hors Codex, `node scripts/update-date.mjs --watch` surveille les enregistrements jusqu’à Ctrl+C. Ce script de maintenance utilise Node.js sans dépendances.
