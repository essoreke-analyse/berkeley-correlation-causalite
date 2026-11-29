# Corrélation ≠ Causalité : le paradoxe de Berkeley (1973)

En 1973, 45 % des hommes candidats à l'école doctorale de Berkeley sont admis, contre 30 % des femmes.
Pourtant, dans 4 départements sur 6, les femmes sont admises plus souvent que les hommes.

Cette analyse en R montre comment un chiffre global peut raconter l'inverse de la réalité (paradoxe de Simpson),
et pourquoi il faut identifier par où passe l'effet avant de conclure.

**Analyse complète :** [berkeley_correlation_causalite.md](berkeley_correlation_causalite.md)

**Méthodes :** test du khi-deux, régression logistique, test de Cochran-Mantel-Haenszel, schéma causal.

**Données :** `datasets::UCBAdmissions` (R), d'après Bickel, Hammel et O'Connell (1975), *Science*, 187, 398–403.

**Outils :** R, dplyr, tidyr, ggplot2, R Markdown.

![Taux d'admission global et par département](linkedin_1_global_vs_departements.png)
