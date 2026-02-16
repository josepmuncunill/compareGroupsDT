
<!-- README.md is generated from README.Rmd. Please edit that file -->

# compareGroupsDT

compareGroupsDT és una extensió pràctica per a l’ecosistema del paquet
compareGroups. Permet transformar les taules generades per createTable()
en una taula interactiva, descarregable i usable dins d’un informe HTML
(R Markdown o Quarto) gràcies a DT::datatable(). Aquest paquet s’ha
creat perquè les taules de compareGroups, encara que visualment bones
per informes, no són fàcils d’exportar, filtrar o manipular.
compareGroupsDT resol aquest problema.

## ✨ Funcionalitats principals

▶️ Renderitza objectes de compareGroups::createTable() com una taula
interactiva DT 🎨 Colors alterns per blocs de variables (variables
“pare” + subvariables) 🖍 Destaca columnes de availability (ALL, 0, 1,
method) 📏 Amplada estreta i centrada per a aquestes columnes 🎯
Ressaltat automàtic de p-values \< 0.05 (amb color i negreta) 🔒 Oculta
la columna tècnica bgcolor i l’exclou dels fitxers exportats 🧹
Capçaleres netes amb salt de línia abans de N= 📥 Botons d’exportació:
CSV, Excel, PDF, Copy 🔗 Sense dependències externes: només
compareGroups, readxl, dplyr, tidyr, DT

## Installation

You can install the development version of compareGroupsDT like so:

``` r

# install.packages("remotes")
remotes::install_github("josepmuncunill/compareGroupsDT")
```

## Example

``` r
library(compareGroups)
library(compareGroupsDT)
data(regicor)

res <- compareGroups(sex ~ .-id-tocv-cv-todeath-death, data = regicor)
res_tab<-createTable(res)
```

``` r
export2DT(res_tab)
```
