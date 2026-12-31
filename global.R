# ===========================================================================
# Comprendre la puissance statistique — test d'une moyenne (z ou t)
# global.R : moteur de calcul et mise en forme.
#
# Le manuel Quarto recopie ce fichier dans _moteur.R : toute modification du
# moteur doit y être reportée pour que les nombres du manuel restent ceux de
# l'écran.
# ===========================================================================

# ── Mise en forme française ─────────────────────────────────────────────────
# Virgule décimale, espace fine insécable pour les milliers, vrai signe moins.
fmt_n <- function(x, d = 3) {
  if (length(x) == 0 || is.null(x)) return("—")
  x <- suppressWarnings(as.numeric(x[1]))
  if (is.na(x) || !is.finite(x)) return("—")
  if (round(x, d) == 0) x <- 0
  s <- formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " ")
  sub("^-", "−", s)
}
fmt_pct <- function(x, d = 1) {
  if (length(x) == 0 || is.na(x[1]) || !is.finite(x[1])) return("—")
  paste0(fmt_n(100 * x[1], d), " %")
}
fmt_entier <- function(n) formatC(n, format = "d", big.mark = " ")
# Avec signe explicite (+ ou −), pour les écarts
fmt_signe <- function(x, d = 1) { s <- fmt_n(x, d); if (!startsWith(s, "−") && s != "—") paste0("+", s) else s }
# Probabilité : 4 décimales, ou notation scientifique pour les très petites
# valeurs (6,34 × 10⁻⁶), afin de ne pas afficher « 0,0000 » pour une valeur positive.
EXPOSANTS <- c("-" = "\u207b", "0" = "\u2070", "1" = "\u00b9", "2" = "\u00b2", "3" = "\u00b3",
               "4" = "\u2074", "5" = "\u2075", "6" = "\u2076", "7" = "\u2077", "8" = "\u2078", "9" = "\u2079")
fmt_prob <- function(x, d = 4) {
  if (is.na(x) || !is.finite(x)) return("—")
  if (x > 0 && x < 5 * 10^(-d - 1)) {
    e <- floor(log10(x))
    return(paste0(formatC(x / 10^e, format = "f", digits = 2, decimal.mark = ","), "\u00a0\u00d7\u00a010",
                  paste(EXPOSANTS[strsplit(as.character(e), "")[[1]]], collapse = "")))
  }
  fmt_n(x, d)
}
# Valeur p : « < 0,001 » sous le millième
fmt_p <- function(p) { if (is.na(p)) return("—"); if (p < 0.001) "< 0,001" else fmt_n(p, 3) }

# Étiquettes d'axe à la française pour les graphiques de base
etiquettes_fr <- function(at) vapply(at, function(a) sub("^-", "−",
  formatC(a, format = "fg", digits = 6, decimal.mark = ",", big.mark = " ")), character(1))
axe_fr <- function(cote, at = NULL) {
  if (is.null(at)) at <- axTicks(cote)
  axis(cote, at = at, labels = etiquettes_fr(at), las = if (cote == 2) 1 else 0)
}

NOMS_ALTERNATIVE <- c(bilateral = "bilatéral", droite = "unilatéral à droite", gauche = "unilatéral à gauche")

# ── Moteur : puissance exacte d'un test d'une moyenne ───────────────────────
# Sous μ1, la statistique z suit N(λ, 1) ; la statistique t suit une loi t
# non centrale à n − 1 degrés de liberté, de paramètre λ = (μ1 − μ0)√n / σ.
puissance <- function(mu0, mu1, sigma, n, alpha, alternative, test = 'z') {
  nc <- (mu1 - mu0) * sqrt(n) / sigma
  if (test == 'z') {
    q <- function(p) qnorm(p)
    prob <- function(x, lower = TRUE) pnorm(x, mean = nc, lower.tail = lower)
  } else {
    q <- function(p) qt(p, df = n - 1)
    prob <- function(x, lower = TRUE) pt(x, df = n - 1, ncp = nc, lower.tail = lower)
  }
  switch(alternative, droite = prob(q(1 - alpha), FALSE), gauche = prob(q(alpha)),
    bilateral = prob(q(alpha / 2)) + prob(q(1 - alpha / 2), FALSE))
}

# Plus petite taille entière atteignant la puissance visée (recherche par
# doublement puis dichotomie ; la puissance croît avec n dans la direction
# du test).
taille <- function(mu0, mu1, sigma, alpha, cible, alternative, test = 'z', maximum = 1000000L) {
  f <- function(n) puissance(mu0, mu1, sigma, n, alpha, alternative, test)
  if (f(2) >= cible) return(list(n = 2L, puissance = f(2)))
  delta <- mu1 - mu0
  if (delta == 0 || (alternative == 'droite' && delta < 0) || (alternative == 'gauche' && delta > 0))
    return(list(n = NA_integer_, raison = 'Cette cible ne peut pas être atteinte avec cet effet et cette direction : augmenter n ne fait pas croître la probabilité de rejet au-delà de α.'))
  haut <- 4L
  while (haut < maximum && f(haut) < cible) haut <- min(maximum, haut * 2)
  if (f(haut) < cible) return(list(n = NA_integer_, raison = 'La cible exige plus de 1 000 000 d’observations.'))
  bas <- 2L
  while (haut - bas > 1) { milieu <- floor((haut + bas) / 2); if (f(milieu) >= cible) haut <- milieu else bas <- milieu }
  list(n = as.integer(haut), puissance = f(haut))
}

# Seuils critiques en unités de la statistique du test
seuils <- function(alpha, alternative, test, n) {
  q <- if (test == 'z') function(p) qnorm(p) else function(p) qt(p, df = n - 1)
  switch(alternative, droite = q(1 - alpha), gauche = q(alpha), bilateral = q(c(alpha / 2, 1 - alpha / 2)))
}

# Décomposition du calcul, pour l'affichage pas à pas
detail_calcul <- function(mu0, mu1, sigma, n, alpha, alternative, test) {
  et <- sigma / sqrt(n); delta <- mu1 - mu0; lambda <- delta / et
  s <- seuils(alpha, alternative, test, n)
  if (test == 'z') {
    bas <- pnorm(min(s), mean = lambda); haut <- pnorm(max(s), mean = lambda, lower.tail = FALSE)
  } else {
    bas <- pt(min(s), df = n - 1, ncp = lambda); haut <- pt(max(s), df = n - 1, ncp = lambda, lower.tail = FALSE)
  }
  queues <- switch(alternative, droite = c(gauche = 0, droite = haut), gauche = c(gauche = bas, droite = 0),
                   bilateral = c(gauche = bas, droite = haut))
  list(delta = delta, d = delta / sigma, et = et, lambda = lambda, seuils = s, queues = queues,
       puissance = sum(queues), df = n - 1)
}

# Approximation normale de la taille requise (test z) :
#   n ≈ ((z_{1−α/2} + z_{1−β}) / d)²  en bilatéral (on néglige la queue opposée),
#   n ≈ ((z_{1−α}   + z_{1−β}) / d)²  en unilatéral.
taille_approx <- function(d, alpha, cible, alternative) {
  if (d == 0) return(NA_real_)
  za <- if (alternative == 'bilateral') qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  ((za + qnorm(cible)) / abs(d))^2
}

# Nombre de personnes à recruter pour obtenir n observations exploitables
recrutement <- function(n, pertes) ceiling(n / (1 - pertes) - 1e-9)

# ── Simulation d'études répétées ────────────────────────────────────────────
# Sous normalité, la moyenne et l'écart-type d'un échantillon sont
# indépendants : x̄ ~ N(μ1, σ²/n) et (n − 1)S²/σ² ~ khi-deux à n − 1 dl.
# On les tire directement, sans construire une matrice n × B.
simuler_etudes <- function(mu0, mu1, sigma, n, alpha, alternative, test, B, graine) {
  set.seed(as.integer(graine))
  moy <- rnorm(B, mean = mu1, sd = sigma / sqrt(n))
  ecart <- sigma * sqrt(rchisq(B, df = n - 1) / (n - 1))
  if (test == 'z') {
    stat <- (moy - mu0) / (sigma / sqrt(n))
    p <- switch(alternative, droite = pnorm(stat, lower.tail = FALSE), gauche = pnorm(stat),
                bilateral = 2 * pnorm(-abs(stat)))
  } else {
    stat <- (moy - mu0) / (ecart / sqrt(n))
    p <- switch(alternative, droite = pt(stat, n - 1, lower.tail = FALSE), gauche = pt(stat, n - 1),
                bilateral = 2 * pt(-abs(stat), n - 1))
  }
  s <- seuils(alpha, alternative, test, n)
  rejet <- switch(alternative, droite = stat > s, gauche = stat < s, bilateral = stat < s[1] | stat > s[2])
  data.frame(moyenne = moy, ecart_type = ecart, stat = stat, p = p, rejet = rejet)
}

# Erreur type Monte-Carlo d'une proportion estimée sur B études
erreur_mc <- function(p, B) sqrt(p * (1 - p) / B)

# Scénarios de départ (μ0, μ1, σ, n)
SCENARIOS <- list(petit = c(0, 0.2, 1, 25), moyen = c(0, 0.5, 1, 25), pilote = c(50, 55, 10, 30))
