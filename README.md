# Corrélation ≠ Causalité. Le paradoxe de Simpson : le cas de Berkeley (1973)

En 1973, 45 % des hommes candidats à l'école doctorale de Berkeley sont admis, contre 30 % des femmes.
Pourtant, dans 4 départements sur 6, les femmes sont admises plus souvent que les hommes.

C'est le **paradoxe de Simpson** : une tendance observée dans chaque groupe peut s'inverser quand on regroupe les données.

## Démarche

1. **La corrélation** : le sexe et l'admission sont-ils liés ? Oui, l'écart global est très significatif.
2. **La question causale** : le jury refuse-t-il les candidates *parce que* ce sont des femmes ?
   À département égal, l'écart n'est plus significatif. Il s'explique par le choix du département :
   les femmes ont surtout postulé dans les départements les plus sélectifs.

**Message clé :** un chiffre global peut raconter l'inverse de la réalité. Avant de conclure, il faut regarder par où passe l'effet.

**Analyse complète :** [berkeley_correlation_causalite.md](berkeley_correlation_causalite.md)

**Méthodes :** test du khi-deux, régression logistique, test de Cochran-Mantel-Haenszel, test d'interaction, schéma causal (variable médiatrice).

**Données :** `datasets::UCBAdmissions` (R), d'après Bickel, Hammel et O'Connell (1975), *Science*, 187, 398–403.

**Outils :** R, dplyr, tidyr, ggplot2, R Markdown.

![Taux d'admission global et par département](linkedin_1_global_vs_departements.png)

![Part de femmes et sélectivité des départements](linkedin_2_selectivite.png)

*Auteure : Essoréké KIHEOU*
