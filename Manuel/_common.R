# ===========================================================================
# _common.R — réglages et objets partagés par tous les chapitres du manuel.
#
# Chaque chapitre le charge au début : source("_common.R").
# Les calculs viennent de _moteur.R, copie du moteur de l'application : avec
# les mêmes réglages (et la même graine pour les simulations), on obtient
# exactement les nombres affichés à l'écran.
# ===========================================================================

suppressPackageStartupMessages(library(ggplot2))
source("_moteur.R", encoding = "UTF-8")

knitr::opts_chunk$set(
  echo = FALSE, message = FALSE, warning = FALSE,
  fig.align = "center", out.width = "85%", fig.width = 7.5, fig.height = 4,
  dpi = 200,
  # ragg_png pour tous les formats : le périphérique pdf() ne sait pas écrire μ, σ, −.
  dev = "ragg_png"
)

# ── Raccourcis pour le texte ────────────────────────────────────────────────
nb  <- function(x, d = 3) fmt_n(x, d)                         # 0,500
pct <- function(x, d = 1) fmt_pct(x, d)                       # 66,9 %
nbm <- function(x, d = 3) gsub(",", "{,}", sub("−", "-", fmt_n(x, d)))  # dans $…$
P   <- function(...) puissance(...)
# Petite probabilité en notation scientifique, pour l'intérieur de $…$
tex_sci <- function(x, chiffres = 2) {
  e <- floor(log10(x)); m <- formatC(x / 10^e, format = "f", digits = chiffres, decimal.mark = "{,}")
  paste0(m, "\\times 10^{", e, "}")
}

# Scénario « fil rouge » : scénario Effet moyen de l'application
# (μ0 = 0, μ1 = 0,5, σ = 1, n = 25, α = 0,05, test t bilatéral).
FR <- list(mu0 = 0, mu1 = 0.5, sigma = 1, n = 25, alpha = 0.05, alternative = "bilateral", test = "t")
fr_p  <- do.call(puissance, FR)
fr_z  <- do.call(puissance, modifyList(FR, list(test = "z")))
fr_nt <- do.call(taille, c(FR[setdiff(names(FR), "n")], list(cible = 0.8)))
fr_nz <- do.call(taille, c(modifyList(FR, list(test = "z"))[setdiff(names(FR), "n")], list(cible = 0.8)))
# Scénario « Étude pilote » : μ0 = 50, μ1 = 55, σ = 10, n = 30
PIL <- list(mu0 = 50, mu1 = 55, sigma = 10, n = 30, alpha = 0.05, alternative = "bilateral", test = "t")

# ── Thème graphique ─────────────────────────────────────────────────────────
COUL_H0 <- "#c0392b"; COUL_H1 <- "#2471a3"; COUL_P <- "#2ca25f"; COUL_B <- "#3498db"
theme_set(theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 12)))
virgule <- function(x) vapply(x, function(v) if (is.na(v)) NA_character_ else
  sub("^-", "−", trimws(formatC(v, format = "fg", digits = 4, decimal.mark = ",", big.mark = " "))), character(1))
pourcent <- function(x) paste0(virgule(100 * x), " %")
