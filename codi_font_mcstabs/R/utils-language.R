# Diccionari intern de traduccions ---------------------------------------------
# Cada entrada té la versió en català (ca), castellà (es) i anglès (en).
.mcs_dict <- list(
  variable    = c(ca = "Variable", es = "Variable", en = "Variable"),
  global      = c(ca = "Global", es = "Global", en = "Overall"),
  n           = c(ca = "n", es = "n", en = "n"),
  mean_sd     = c(ca = "Mitjana \u00b1 DE", es = "Media \u00b1 DE", en = "Mean \u00b1 SD"),
  median_iqr  = c(ca = "Mediana [Q1; Q3]", es = "Mediana [Q1; Q3]", en = "Median [Q1; Q3]"),
  min_max     = c(ca = "[M\u00edn; M\u00e0x]", es = "[M\u00edn; M\u00e1x]", en = "[Min; Max]"),
  n_pct       = c(ca = "n (%)", es = "n (%)", en = "n (%)"),
  blk_cont    = c(ca = "Variables cont\u00ednues", es = "Variables continuas", en = "Continuous variables"),
  blk_disc    = c(ca = "Variables discretes", es = "Variables discretas", en = "Discrete variables"),
  blk_skew    = c(ca = "Variables asim\u00e8triques", es = "Variables asim\u00e9tricas", en = "Skewed variables"),
  blk_cat     = c(ca = "Variables categ\u00f2riques", es = "Variables categ\u00f3ricas", en = "Categorical variables"),
  # Taula 2: p-valor i noms de les proves
  p           = c(ca = "p", es = "p", en = "p"),
  t_welch     = c(ca = "t de Welch", es = "t de Welch", en = "Welch's t-test"),
  anova_welch = c(ca = "ANOVA de Welch", es = "ANOVA de Welch", en = "Welch's ANOVA"),
  mann_whitney = c(ca = "U de Mann-Whitney", es = "U de Mann-Whitney", en = "Mann-Whitney U test"),
  ph_gh       = c(ca = "Games-Howell", es = "Games-Howell", en = "Games-Howell"),
  ph_dunn     = c(ca = "Dunn (Holm)", es = "Dunn (Holm)", en = "Dunn (Holm)"),
  ph_cat      = c(ca = "khi quadrat o Fisher per parelles (Holm)",
                  es = "ji al cuadrado o Fisher por parejas (Holm)",
                  en = "pairwise chi-square or Fisher (Holm)"),
  posthoc_title = c(ca = "Comparacions per parelles", es = "Comparaciones por parejas",
                    en = "Pairwise comparisons"),
  kruskal     = c(ca = "Kruskal-Wallis", es = "Kruskal-Wallis", en = "Kruskal-Wallis test"),
  chisq       = c(ca = "khi quadrat", es = "ji al cuadrado", en = "Chi-square test"),
  fisher      = c(ca = "exacta de Fisher", es = "exacta de Fisher", en = "Fisher's exact test"),
  fisher_sim  = c(ca = "exacta de Fisher (simulaci\u00f3 de Monte Carlo)",
                  es = "exacta de Fisher (simulaci\u00f3n de Monte Carlo)",
                  en = "Fisher's exact test (Monte Carlo simulation)"),
  # Taula 3: mesures aparellades
  change      = c(ca = "Canvi", es = "Cambio", en = "Change"),
  chg_between = c(ca = "Canvi entre grups", es = "Cambio entre grupos", en = "Change between groups"),
  evo_between = c(ca = "Evoluci\u00f3 entre grups", es = "Evoluci\u00f3n entre grupos",
                  en = "Trajectory between groups"),
  mixed       = c(ca = "model mixt (interacci\u00f3 visita \u00d7 grup)",
                  es = "modelo mixto (interacci\u00f3n visita \u00d7 grupo)",
                  en = "mixed model (visit \u00d7 group interaction)"),
  mixed_rank  = c(ca = "model mixt sobre rangs (interacci\u00f3 visita \u00d7 grup)",
                  es = "modelo mixto sobre rangos (interacci\u00f3n visita \u00d7 grupo)",
                  en = "rank-based mixed model (visit \u00d7 group interaction)"),
  t_paired    = c(ca = "t de Student aparellada", es = "t de Student para datos apareados",
                  en = "Paired t-test"),
  wilcoxon    = c(ca = "Wilcoxon (rangs amb signe)", es = "Wilcoxon (rangos con signo)",
                  en = "Wilcoxon signed-rank test"),
  anova_rm    = c(ca = "ANOVA de mesures repetides", es = "ANOVA de medidas repetidas",
                  en = "Repeated-measures ANOVA"),
  anova_rm_gg = c(ca = "ANOVA de mesures repetides (correcci\u00f3 de Greenhouse-Geisser)",
                  es = "ANOVA de medidas repetidas (correcci\u00f3n de Greenhouse-Geisser)",
                  en = "Repeated-measures ANOVA (Greenhouse-Geisser correction)"),
  friedman    = c(ca = "Friedman", es = "Friedman", en = "Friedman test"),
  mcnemar     = c(ca = "McNemar", es = "McNemar", en = "McNemar test"),
  bowker      = c(ca = "McNemar-Bowker", es = "McNemar-Bowker", en = "McNemar-Bowker test"),
  cochran_q   = c(ca = "Q de Cochran", es = "Q de Cochran", en = "Cochran's Q test"),
  # Taula de tendència
  r2          = c(ca = "R\u00b2", es = "R\u00b2", en = "R\u00b2"),
  p_trend     = c(ca = "p tend\u00e8ncia", es = "p tendencia", en = "p for trend"),
  lin_reg     = c(ca = "regressi\u00f3 lineal", es = "regresi\u00f3n lineal", en = "linear regression"),
  spearman    = c(ca = "correlaci\u00f3 de Spearman", es = "correlaci\u00f3n de Spearman",
                  en = "Spearman correlation"),
  cochran_armitage = c(ca = "Cochran-Armitage", es = "Cochran-Armitage", en = "Cochran-Armitage test"),
  linear_by_linear = c(ca = "lineal per lineal", es = "asociaci\u00f3n lineal por lineal",
                       en = "linear-by-linear association"),
  chisq_assoc = c(ca = "khi quadrat (associaci\u00f3, no tend\u00e8ncia)",
                  es = "ji al cuadrado (asociaci\u00f3n, no tendencia)",
                  en = "chi-square test (association, not trend)"),
  fisher_assoc = c(ca = "exacta de Fisher (associaci\u00f3, no tend\u00e8ncia)",
                   es = "exacta de Fisher (asociaci\u00f3n, no tendencia)",
                   en = "Fisher's exact test (association, not trend)"),
  # Taula 4: correlacions
  pearson     = c(ca = "correlaci\u00f3 de Pearson", es = "correlaci\u00f3n de Pearson",
                  en = "Pearson correlation"),
  r           = c(ca = "r", es = "r", en = "r"),
  ci95        = c(ca = "IC 95%", es = "IC 95%", en = "95% CI"),
  no_plot     = c(ca = "No es pot fer el gr\u00e0fic", es = "No se puede hacer el gr\u00e1fico",
                  en = "The plot cannot be drawn"),
  no_data_na  = c(ca = "la variable no t\u00e9 cap dada (tots els valors s\u00f3n NA)",
                  es = "la variable no tiene ning\u00fan dato (todos los valores son NA)",
                  en = "the variable has no data (all values are NA)"),
  no_data_paired = c(ca = "cap persona t\u00e9 dades a totes les visites",
                     es = "ninguna persona tiene datos en todas las visitas",
                     en = "no subject has data at all visits"),
  no_data_cor = c(ca = "cap persona t\u00e9 dades a les dues variables alhora",
                  es = "ninguna persona tiene datos en las dos variables a la vez",
                  en = "no subject has data on both variables"),
  cor_with    = c(ca = "Correlaci\u00f3 amb", es = "Correlaci\u00f3n con", en = "Correlation with"),
  fisher_sim_assoc = c(ca = "exacta de Fisher, Monte Carlo (associaci\u00f3, no tend\u00e8ncia)",
                       es = "exacta de Fisher, Monte Carlo (asociaci\u00f3n, no tendencia)",
                       en = "Fisher's exact test, Monte Carlo (association, not trend)")
)

#' Tradueix una clau del diccionari intern a l'idioma triat
#' @noRd
.tr <- function(key, language) {
  unname(.mcs_dict[[key]][[language]])
}

#' Valida l'idioma i, si no s'indica, agafa el de la sessió
#' @noRd
.check_language <- function(language) {
  language <- language %||% getOption("mcstabs.language", "ca")
  .match_opt(language, "language", c("ca", "es", "en"))
}

#' Fixa l'idioma per defecte de la sessió
#'
#' Totes les funcions de `mcstabs` faran servir aquest idioma quan no
#' s'indiqui l'argument `language`.
#'
#' @param language Idioma: `"ca"` (català), `"es"` (castellà) o `"en"` (anglès).
#' @return L'idioma anterior, de manera invisible.
#' @examples
#' old <- set_mcs_language("es")
#' set_mcs_language(old)
#' @export
set_mcs_language <- function(language = c("ca", "es", "en")) {
  language <- .match_opt(language, "language")
  old <- getOption("mcstabs.language", "ca")
  options(mcstabs.language = language)
  invisible(old)
}
