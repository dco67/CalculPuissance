# CalculPuissance — Comprendre la puissance statistique

**Explorer, planifier et simuler un test d’une moyenne.**

CalculPuissance est une application pédagogique **R/Shiny**, en français. Elle montre comment la différence visée, la variabilité, l’effectif et le seuil déterminent la puissance d’un test z ou t.

- [Utiliser l’application en ligne](https://shiny.dcstats.org/CalculPuissance/)
- [Consulter le manuel pédagogique](https://dcstats.org/CalculPuissance/)

## Fonctionnalités

| Onglet | Contenu |
| --- | --- |
| Introduction | Règle de décision, erreurs de type I et II, déterminants de la puissance. |
| Explorer la puissance | Calcul pas à pas, courbe de puissance, distributions sous H₀ et H₁. |
| Planifier un échantillon | Effectif minimal, comparaison des tests z et t, sensibilité aux hypothèses, pertes anticipées. |
| Simuler des études | Études répétées et fréquence des rejets. |

## Exécuter l’application localement

```r
install.packages(c("shiny", "bslib"))
shiny::runApp("CalculPuissance")
```

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `Manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
