# SimNormal — La distribution normale

**Comprendre la loi normale : aires sous la courbe, quantiles, simulation et table, pour n'importe quelles moyenne et écart-type.**

SimNormal est une application pédagogique **R/Shiny**, en français. On fixe la moyenne et l'écart-type (par défaut, la loi normale standard), puis on étudie la portion inférieure, supérieure ou centrale de la distribution, à partir d'une valeur de X ou d'une probabilité.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/SimNormal/)
- [Consulter le manuel pédagogique](https://dcstats.org/SimNormal/)

## Fonctionnalités

| Onglet | Contenu |
| --- | --- |
| Théorie | Densité, cote z, propriétés de la loi normale. |
| Variable X | Aire sous la courbe pour une zone donnée par des valeurs de X. |
| Probabilité | Valeurs de X correspondant à une probabilité (quantiles). |
| Simulation | Données générées selon la distribution choisie; probabilités tirées de la distribution empirique, comparées aux probabilités théoriques. |
| Tableau | Table de la loi normale, cumulative ou non. |
| Calculateur | Calculs rapides de proportions et de quantiles. |

## Exécuter l'application localement

```r
install.packages(c("shiny", "DT", "dplyr", "kableExtra", "latex2exp", "moments"))
shiny::runApp("SimNormal")
```

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
