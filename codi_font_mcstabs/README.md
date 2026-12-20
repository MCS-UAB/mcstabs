# mcstabs

Taules i gràfics per a anàlisis clíniques, llestos per a Word i PDF.

## Instal·lació

```r
install.packages("remotes")
remotes::install_github("MCS-UAB/mcstabs")
```


Per actualitzar-lo a una versió nova: reinicia R (*Session → Restart R*) i
torna a executar `remotes::install_github("MCS-UAB/mcstabs")`.

## Funcions

| Funció | Què fa |
|---|---|
| `tab_desc()` | Taula descriptiva |
| `tab_indep()` | Comparació de grups independents (amb post-hoc) |
| `tab_paired()` | Comparació de mesures repetides (visites) |
| `tab_trend()` | Tendència entre categories ordenades |
| `tab_cor()` | Correlacions |
| `plot_indep()`, `plot_paired()`, `plot_cor()`, `plot_trend()` | Gràfics de cada anàlisi |
| `export_word()`, `export_pdf()` | Guardar taules i gràfics en Word o PDF |

Manual de cada funció: `mcs_manual("tab_desc")`.
