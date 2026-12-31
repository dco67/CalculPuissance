# ===========================================================================
# Comprendre la puissance statistique — test d'une moyenne (z ou t)
# app.R : interface et logique réactive. Le moteur est dans global.R.
# ===========================================================================

library(shiny)
library(bslib)
source('global.R', local = TRUE, encoding = 'UTF-8')

# Paragraphe sans espace parasite : htmltools sépare les enfants d'une balise
# par un saut de ligne, ce qui crée une espace avant la ponctuation.
pp <- function(..., class = NULL) {
  morceaux <- vapply(list(...), function(z) if (is.null(z)) "" else paste(as.character(z), collapse = ""), character(1))
  p(class = class, HTML(paste0(morceaux, collapse = "")))
}

css <- '
body {font-size: 16px}
.bslib-card {margin-bottom: 1rem}
.zone-graphique {width: 100%; min-width: 220px; flex: 0 0 auto;}
.zone-graphique .shiny-plot-output {min-width: 220px; flex: 0 0 auto;}
.grille-resultats {display:grid; grid-template-columns:repeat(auto-fit,minmax(min(100%, 420px),1fr)); gap:1.5rem; align-items:start;}
.grille-resultats > div {min-width:0;}
.grille-controles {display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:0 12px;}
.grille-controles .form-group {min-width:0;}
.sidebar .form-group {margin-bottom:0.8rem;}
.select-axe {max-width:320px;}
.calcul-detail {background:#f7f9fc; border-left:4px solid #8fb3d9; padding:10px 14px; margin:0.5rem 0 1rem;}
.calcul-detail table td {padding:2px 10px 2px 0; vertical-align:top;}
details > summary {cursor:pointer; font-weight:600; color:#2c3e50; margin-bottom:0.4rem;}
.table td, .table th {text-align:center;}
.table td:first-child, .table th:first-child {text-align:left;}
'

ui <- page_navbar(title = 'Comprendre la puissance statistique', lang = 'fr',
  theme = bs_theme(bootswatch = 'flatly'),
  header = tagList(tags$head(tags$style(HTML(css))), withMathJax()),
  nav_panel('Introduction', icon = icon('book-open'),
    card(card_body(
      h3('La puissance, une probabilité de détection'),
      p('La puissance est la probabilité de rejeter H₀ lorsque la moyenne réelle est égale à une valeur particulière μ₁. Elle dépend notamment de l’effet, de la variabilité, de la taille de l’échantillon et du seuil α.'),
      tags$ul(tags$li('α : probabilité de rejeter H₀ lorsque μ = μ₀ (erreur de type I).'),
        tags$li('β : probabilité de ne pas rejeter H₀ lorsque μ = μ₁ (erreur de type II).'),
        tags$li('Puissance = 1 − β, pour la valeur de μ₁ choisie.')),
      tags$table(class = 'table table-bordered table-sm', style = 'max-width:680px;',
        tags$thead(tags$tr(tags$th('Dans la population'), tags$th('Rejet de H₀'), tags$th('Non-rejet de H₀'))),
        tags$tbody(
          tags$tr(tags$td('μ = μ₀ (H₀ vraie)'), tags$td('Erreur de type I — probabilité α'), tags$td('Décision correcte — 1 − α')),
          tags$tr(tags$td('μ = μ₁ (H₀ fausse)'), tags$td(strong('Décision correcte — puissance 1 − β')), tags$td('Erreur de type II — probabilité β')))),
      p('Comparez deux tests d’une moyenne : le test z suppose σ connu ; le test t estime σ à partir de l’échantillon. Pour planifier un test t, on doit néanmoins choisir un écart-type anticipé, par exemple à partir d’une étude pilote.'),
      p('Les observations sont supposées indépendantes. Pour le test t exact, elles suivent une distribution normale ; avec un grand échantillon, l’approximation peut être raisonnable selon la forme des données.'),
      p('La direction du test unilatéral doit être choisie avant d’examiner les données. Une différence dans la direction opposée ne procure pas la même puissance.'),
      p('La valeur μ₁ représente une moyenne particulière envisagée pour le calcul. L’hypothèse alternative peut englober de nombreuses autres valeurs : la puissance change selon la valeur retenue.'),
      h4('La formule à retenir'),
      p('Tout passe par le paramètre de non-centralité λ = (μ₁ − μ₀)√n / σ, qui mesure la différence en nombre d’erreurs types de la moyenne. Pour le test z bilatéral :'),
      helpText('$$1-\\beta=\\Phi\\!\\left(\\lambda-z_{1-\\alpha/2}\\right)+\\Phi\\!\\left(-\\lambda-z_{1-\\alpha/2}\\right),\\qquad \\lambda=\\frac{(\\mu_1-\\mu_0)\\sqrt n}{\\sigma}.$$'),
      p('La puissance augmente avec |λ|, donc avec la différence et avec √n, et diminue avec σ. Pour le test t, le calcul utilise la loi t non centrale, de même paramètre λ.'),
      h4('Ce que la puissance permet de dire'),
      p('Pour un scénario précis et dans les conditions du modèle, elle décrit la proportion de rejets de H₀ dans une longue série d’études semblables. Elle ne prédit pas avec certitude le résultat d’une étude particulière.'),
      p('Un résultat significatif ne démontre pas que l’effet est important en pratique. Un résultat non significatif ne démontre pas que l’effet est nul ; l’estimation et son intervalle de confiance aident à examiner les valeurs compatibles avec les données.'),
      h4('Après la collecte : attention à la puissance observée'),
      p('Calculer la puissance après coup en remplaçant l’effet anticipé par l’effet observé fournit une transformation de la valeur p et apporte peu d’information supplémentaire sur le résultat. Pour interpréter l’étude, privilégiez la taille de l’effet estimée, son intervalle de confiance et les différences pertinentes en pratique.'),
      p('Commencez par Explorer pour modifier les paramètres et comparer les deux graphiques. La section Planifier calcule ensuite la plus petite taille entière atteignant la cible ; Simuler illustre la variabilité des résultats entre études.')
    ))),
  nav_panel('Explorer et planifier', icon = icon('chart-line'),
    layout_sidebar(sidebar = sidebar(width = 350,
      selectInput('scenario', 'Scénario de départ', c('Personnalisé' = 'perso', 'Petit effet' = 'petit', 'Effet moyen' = 'moyen', 'Étude pilote' = 'pilote')),
      selectInput('alternative', 'Hypothèse alternative', c('Bilatérale : μ ≠ μ₀' = 'bilateral', 'Unilatérale à droite : μ > μ₀' = 'droite', 'Unilatérale à gauche : μ < μ₀' = 'gauche')),
      div(class = 'grille-controles',
        numericInput('mu0', 'Moyenne H₀ (μ₀)', 0, step = 0.1, width = '100%'),
        numericInput('mu1', 'Moyenne H₁ (μ₁)', 0.5, step = 0.1, width = '100%'),
        numericInput('sigma', 'Écart-type σ', 1, min = 0.01, step = 0.1, width = '100%'),
        numericInput('n', 'Taille actuelle (n)', 25, min = 2, max = 1000000, step = 1, width = '100%')),
      div(class = 'grille-controles',
        selectInput('alpha', 'Seuil α', c('0,10' = 0.1, '0,05' = 0.05, '0,01' = 0.01, '0,001' = 0.001), selected = 0.05, width = '100%'),
        div(style = 'padding-top: 2rem;', checkboxInput('sigma_connu', 'σ connu', value = FALSE))),
      p(class = 'text-muted', 'σ connu : test z ; sinon : test t. Pour le test t, σ représente une valeur anticipée.'),
      p(class = 'text-muted', 'Ces paramètres sont communs aux trois onglets. La taille actuelle n sert à explorer et à simuler ; la planification calcule la taille requise.')),
      navset_card_tab(id = 'onglets',
        nav_panel('Explorer la puissance', tagList(uiOutput('resume'),
          tags$details(open = NA, tags$summary('Le calcul pas à pas'), uiOutput('calcul')),
          div(class = 'grille-resultats',
            div(h4('Courbe de puissance'),
              div(class = 'select-axe', selectInput('axe', 'Faire varier', c('Taille de l’échantillon n' = 'n', 'Différence μ₁ − μ₀' = 'delta', 'Seuil α' = 'alpha', 'Écart-type σ' = 'sigma'), width = '100%')),
              div(class = 'zone-graphique', style = 'height: 360px;', plotOutput('courbe', height = '360px')),
              uiOutput('interpretation_courbe')),
            div(h4('Distributions sous H₀ et sous μ₁'),
              radioButtons('echelle', NULL, inline = TRUE,
                c('Statistique du test (z ou t)' = 'stat', 'Moyenne de l’échantillon x̄ (test z)' = 'moyenne')),
              div(class = 'zone-graphique', style = 'height: 390px;', plotOutput('densites', height = '390px')),
              uiOutput('interpretation_densites'))))),
        nav_panel('Planifier un échantillon', tagList(h3('Quelle taille pour atteindre la puissance visée ?'),
          p('Modifiez les paramètres à gauche pour observer leur effet sur la taille nécessaire.'),
          tags$details(tags$summary('Comment choisir les valeurs de planification ?'),
            p('Différence : définissez si possible la plus petite différence qui aurait une importance pratique, clinique ou scientifique. Elle peut être éclairée par des études antérieures, mais un effet observé dans une petite étude peut être imprécis ou surestimé.'),
            p('Écart-type : utilisez une estimation plausible provenant de données antérieures comparables ou d’une étude pilote. Pour le test t, σ est inconnu au moment de l’analyse : la valeur inscrite ici sert à anticiper la variabilité lors de la planification.'),
            p('Puissance visée : 80 % ou 90 % sont des choix fréquents ; le choix dépend des conséquences d’une différence non détectée et des ressources disponibles. La taille calculée suppose des observations indépendantes et ne tient pas compte d’un plan en grappes.'),
            p('Comparez plusieurs valeurs plausibles : le tableau de sensibilité ci-dessous montre ce qui arrive si la différence est plus faible ou si la variabilité est plus élevée.')),
          div(class = 'grille-resultats',
            div(div(class = 'grille-controles',
                  sliderInput('cible', 'Puissance visée', min = 0.5, max = 0.99, value = 0.8, step = 0.01, width = '100%'),
                  numericInput('pertes', 'Pertes anticipées (%)', value = 0, min = 0, max = 90, step = 5, width = '100%')),
              uiOutput('plan')),
            div(h4('Puissance selon la taille'),
              div(class = 'zone-graphique', style = 'height: 350px;', plotOutput('plan_courbe', height = '350px')))),
          div(class = 'grille-resultats',
            div(h4('Comparer les tests z et t'), tableOutput('comparaison'),
              p(class = 'text-muted', 'Même scénario et même cible : le test z suppose σ connu ; le test t utilise σ comme valeur anticipée. Les tailles sont calculées séparément.')),
            div(h4('Sensibilité aux hypothèses'), tableOutput('sensibilite'),
              p(class = 'text-muted', 'À la taille minimale du test choisi, ces scénarios modifient une hypothèse, puis les deux. Une différence réelle plus faible ou une variabilité plus grande réduit la puissance.'))),
          p('La taille calculée suppose que la différence anticipée et l’écart-type sont plausibles. Une puissance élevée ne garantit ni un résultat significatif ni un effet important en pratique.'))),
        nav_panel('Simuler des études', tagList(
          h3('Répéter une même étude'),
          p('Chaque étude simulée utilise les paramètres de la barre latérale : n observations indépendantes issues d’une population normale de moyenne μ₁ et d’écart-type σ, analysées avec le test choisi.'),
          div(class = 'grille-controles', style = 'grid-template-columns:repeat(3,minmax(0,1fr)); max-width: 720px; align-items:end;',
            numericInput('repetitions', 'Nombre d’études simulées', 1000, min = 100, max = 100000, step = 100, width = '100%'),
            numericInput('graine', 'Graine', 42, min = 1, max = 2147483647, step = 1, width = '100%'),
            div(style = 'padding-bottom: 1rem;', actionButton('lancer_simulation', 'Lancer la simulation', class = 'btn-primary'))),
          uiOutput('simulation_resume'),
          div(class = 'zone-graphique', style = 'height: 400px;', plotOutput('simulation_graphique', height = '400px')),
          uiOutput('simulation_explication'),
          uiOutput('simulation_exemples')
        ))
      ))),
  # Lien vers le manuel
  nav_spacer(),
  nav_item(tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  li:has(> a.lien-manuel), .nav-item:has(> a.lien-manuel) { margin-left: auto; }
  .navbar a.lien-manuel, .nav a.lien-manuel { padding: 4px 14px !important; font-size: 18px; }
"))),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : Comprendre la puissance statistique",
      href = "https://dcstats.org/CalculPuissance/"))

)

server <- function(input, output, session) {
  observeEvent(input$scenario, {
    v <- SCENARIOS[[input$scenario]]
    if (!is.null(v)) {
      updateNumericInput(session, 'mu0', value = v[1]); updateNumericInput(session, 'mu1', value = v[2])
      updateNumericInput(session, 'sigma', value = v[3]); updateNumericInput(session, 'n', value = v[4])
      updateSelectInput(session, 'alternative', selected = 'bilateral'); updateSelectInput(session, 'alpha', selected = '0.05')
    }
  }, ignoreInit = TRUE)

  params <- reactive({
    validate(need(all(vapply(list(input$mu0, input$mu1, input$sigma, input$n), function(x) length(x) == 1 && is.numeric(x) && is.finite(x), logical(1))), 'Veuillez saisir des valeurs numériques valides.'),
      need(input$sigma > 0, 'σ doit être strictement positif.'),
      need(input$n >= 2 && input$n <= 1000000 && input$n == floor(input$n), 'n doit être un entier entre 2 et 1 000 000.'))
    list(mu0 = input$mu0, mu1 = input$mu1, sigma = input$sigma, n = input$n, alpha = as.numeric(input$alpha),
         alternative = input$alternative, test = if (isTRUE(input$sigma_connu)) 'z' else 't')
  })
  pcur <- reactive({ a <- params(); do.call(puissance, a) })
  oppose <- function(a) (a$alternative == 'droite' && a$mu1 < a$mu0) || (a$alternative == 'gauche' && a$mu1 > a$mu0)
  nom_stat <- function(a) if (a$test == 'z') 'z' else 't'

  # ── Explorer ────────────────────────────────────────────────────────────
  output$resume <- renderUI({
    a <- params(); p <- pcur()
    tagList(
      h4(HTML(paste0('Puissance : ', fmt_pct(p), '&nbsp;&nbsp;|&nbsp;&nbsp;β : ', fmt_pct(1 - p)))),
      pp('Test ', a$test, ' ', NOMS_ALTERNATIVE[[a$alternative]], ' ; différence μ₁ − μ₀ = ', fmt_n(a$mu1 - a$mu0),
         ' ; effet standardisé d = ', fmt_n((a$mu1 - a$mu0) / a$sigma), ' ; n = ', fmt_entier(a$n), '.'),
      if (oppose(a)) div(class = 'alert alert-warning', 'La moyenne étudiée se trouve dans la direction opposée à celle du test : la probabilité de rejet est inférieure à α et diminue lorsque n augmente.'))
  })

  output$calcul <- renderUI({
    a <- params(); dc <- do.call(detail_calcul, a); st <- nom_stat(a)
    s <- dc$seuils
    loi1 <- if (a$test == 'z') paste0('N(λ ; 1) = N(', fmt_n(dc$lambda), ' ; 1)') else paste0('t non centrale, ', fmt_entier(dc$df), ' dl, λ = ', fmt_n(dc$lambda))
    loi0 <- if (a$test == 'z') 'N(0 ; 1)' else paste0('t à ', fmt_entier(dc$df), ' degrés de liberté')
    regle <- switch(a$alternative,
      droite = paste0(st, ' > ', fmt_n(s)), gauche = paste0(st, ' < ', fmt_n(s)),
      bilateral = paste0(st, ' < ', fmt_n(s[1]), ' ou ', st, ' > ', fmt_n(s[2])))
    queues <- switch(a$alternative,
      droite = paste0('P(', st, ' > ', fmt_n(s), ' | μ₁) = ', fmt_prob(dc$queues[['droite']])),
      gauche = paste0('P(', st, ' < ', fmt_n(s), ' | μ₁) = ', fmt_prob(dc$queues[['gauche']])),
      bilateral = paste0('P(', st, ' < ', fmt_n(s[1]), ' | μ₁) + P(', st, ' > ', fmt_n(s[2]), ' | μ₁) = ',
                         fmt_prob(dc$queues[['gauche']]), ' + ', fmt_prob(dc$queues[['droite']])))
    ligne <- function(etape, texte) tags$tr(tags$td(strong(etape)), tags$td(HTML(texte)))
    div(class = 'calcul-detail', tags$table(
      ligne('1. Erreur type de x̄', paste0('σ/√n = ', fmt_n(a$sigma), ' / √', fmt_entier(a$n), ' = ', fmt_n(dc$et, 4))),
      ligne('2. Non-centralité', paste0('λ = (μ₁ − μ₀) / (σ/√n) = ', fmt_n(dc$delta), ' / ', fmt_n(dc$et, 4), ' = <strong>', fmt_n(dc$lambda), '</strong>')),
      ligne('3. Loi sous H₀', paste0(loi0, ' ; règle de rejet : ', regle)),
      ligne('4. Loi sous μ₁', loi1),
      ligne('5. Puissance', paste0(queues, if (a$alternative == 'bilateral') paste0(' = <strong>', fmt_prob(dc$puissance), '</strong>') else ''))),
      if (a$alternative == 'bilateral' && min(dc$queues) > 0) pp(class = 'text-muted mb-0 mt-2', 'La queue opposée à l’effet ajoute ', fmt_prob(min(dc$queues)), ' : elle compte dans la puissance du test bilatéral, mais un tel rejet conclurait dans le mauvais sens.'))
  })

  output$interpretation_courbe <- renderUI({
    a <- params(); effet <- a$mu1 - a$mu0; p <- pcur(); opp <- oppose(a); nul <- effet == 0
    explication <- switch(input$axe,
      n = if (nul) 'Lorsque μ₁ = μ₀, la probabilité de rejet est égale à α quelle que soit la taille de l’échantillon.' else if (opp) 'L’effet est opposé à la direction du test : lorsque n augmente, la probabilité de rejet diminue et tend vers zéro.' else 'Pour cet effet dans la direction étudiée, augmenter n rend la détection plus probable. Il faut environ quadrupler n pour doubler λ.',
      delta = if (a$alternative == 'bilateral') 'Pour un test bilatéral, la puissance est minimale (égale à α) en zéro et augmente lorsque la différence s’éloigne de zéro, dans un sens ou dans l’autre.' else 'Pour un test unilatéral, la puissance augmente dans la direction choisie ; elle tombe sous α si la différence s’éloigne dans la direction opposée.',
      alpha = 'Un seuil α plus élevé facilite le rejet de H₀ et augmente la puissance, mais accroît aussi le risque de rejet lorsque H₀ est vraie.',
      sigma = if (nul) 'Lorsque la différence est nulle, la probabilité de rejet demeure égale à α, quelle que soit la valeur de σ.' else if (opp) 'L’effet est opposé à la direction du test : une plus grande variabilité rapproche la probabilité de rejet de α ; une plus faible variabilité la réduit.' else 'À différence fixée, un écart-type plus élevé rend la détection de l’effet plus difficile et réduit la puissance.')
    tagList(pp('Le point rouge indique le scénario courant : puissance de ', fmt_pct(p), '. Les autres paramètres sont maintenus fixes.'), p(explication))
  })

  output$interpretation_densites <- renderUI({
    a <- params(); p <- pcur(); s <- seuils(a$alpha, a$alternative, a$test, a$n); et <- a$sigma / sqrt(a$n)
    if (input$echelle == 'moyenne' && a$test == 'z') {
      sx <- a$mu0 + s * et
      regle <- switch(a$alternative, droite = paste0('rejet si x̄ > ', fmt_n(sx)), gauche = paste0('rejet si x̄ < ', fmt_n(sx)),
                      bilateral = paste0('rejet si x̄ < ', fmt_n(sx[1]), ' ou x̄ > ', fmt_n(sx[2])))
      return(tagList(
        pp('Échelle de la moyenne : sous H₀, x̄ suit N(', fmt_n(a$mu0), ' ; ', fmt_n(et, 4), '²) ; sous μ₁, N(', fmt_n(a$mu1), ' ; ', fmt_n(et, 4), '²). Seuils : μ₀ ± z × σ/√n, soit ', regle, '.'),
        pp('Aire rouge : α = ', fmt_pct(a$alpha), '. Aire verte : puissance (', fmt_pct(p), ') ; aire bleue : β (', fmt_pct(1 - p), ').'),
        p('Cette échelle montre la décision dans les unités de la mesure : la puissance est la probabilité qu’une moyenne d’échantillon tirée sous μ₁ dépasse le seuil.')))
    }
    regle <- switch(a$alternative,
      droite = paste0('rejet si la statistique est supérieure à ', fmt_n(s)),
      gauche = paste0('rejet si la statistique est inférieure à ', fmt_n(s)),
      bilateral = paste0('rejet si la statistique est inférieure à ', fmt_n(s[1]), ' ou supérieure à ', fmt_n(s[2])))
    tagList(
      if (input$echelle == 'moyenne' && a$test == 't') div(class = 'alert alert-info', 'L’échelle de la moyenne n’est proposée que pour le test z : pour le test t, le seuil en unités de x̄ dépend de l’écart-type S de chaque échantillon. Le graphique reste donc en unités de t.'),
      pp('Test ', a$test, if (a$test == 't') paste0(' (', fmt_entier(a$n - 1), ' degrés de liberté)') else '', ' : ', regle, '.'),
      pp('Sous H₀, l’aire rouge représente α = ', fmt_pct(a$alpha), '. Sous la moyenne étudiée μ₁ = ', fmt_n(a$mu1), ', l’aire verte représente la puissance (', fmt_pct(p), ') et l’aire bleue β (', fmt_pct(1 - p), ').'),
      p('Les aires rouges et les aires vertes ou bleues appartiennent à des distributions différentes et peuvent se chevaucher. Les lignes pointillées indiquent les seuils critiques.'),
      if (a$test == 't') p('Sous μ₁, la statistique suit une loi t non centrale ; σ est la valeur anticipée pour ce calcul.'))
  })

  output$courbe <- renderPlot({
    a <- params(); ax <- input$axe
    if (ax == 'n') { x <- unique(round(seq(2, max(100, 2 * a$n), length.out = 300))); cur <- a$n; label <- 'Taille de l’échantillon n' }
    if (ax == 'delta') { lim <- max(1.5 * a$sigma, abs(a$mu1 - a$mu0) * 1.3); x <- seq(-lim, lim, length.out = 301); cur <- a$mu1 - a$mu0; label <- 'Différence μ₁ − μ₀' }
    if (ax == 'alpha') { x <- seq(.001, max(.1, a$alpha), length.out = 300); cur <- a$alpha; label <- 'Seuil α' }
    if (ax == 'sigma') { x <- seq(max(.01, a$sigma / 10), a$sigma * 2.5, length.out = 300); cur <- a$sigma; label <- 'Écart-type σ' }
    y <- vapply(x, function(v) { b <- a; if (ax == 'n') b$n <- v; if (ax == 'delta') b$mu1 <- b$mu0 + v; if (ax == 'alpha') b$alpha <- v; if (ax == 'sigma') b$sigma <- v; do.call(puissance, b) }, numeric(1))
    par(mar = c(4.5, 4.5, 1, 1))
    plot(x, y, type = 'l', lwd = 3, col = '#2464a2', ylim = c(0, 1), xlab = label, ylab = 'Puissance (1 − β)', xaxt = 'n', yaxt = 'n')
    axe_fr(1); axe_fr(2, seq(0, 1, .2)); grid()
    abline(h = a$alpha, lty = 3, col = '#c0392b'); text(min(x), a$alpha, 'α', pos = 3, col = '#c0392b', cex = .9)
    abline(h = pcur(), v = cur, lty = 2, col = 'grey55'); points(cur, pcur(), pch = 19, col = '#d34b35', cex = 1.5)
  }, res = 110)

  output$densites <- renderPlot({
    a <- params(); nc <- (a$mu1 - a$mu0) * sqrt(a$n) / a$sigma
    echelle_moy <- input$echelle == 'moyenne' && a$test == 'z'
    if (a$test == 'z') { q <- function(p) qnorm(p); dens0 <- function(x) dnorm(x); dens1 <- function(x) dnorm(x, nc); quant1 <- function(p) qnorm(p, nc) }
    else { df <- a$n - 1; q <- function(p) qt(p, df); dens0 <- function(x) dt(x, df); dens1 <- function(x) dt(x, df, ncp = nc); quant1 <- function(p) qt(p, df, ncp = nc) }
    seuil <- seuils(a$alpha, a$alternative, a$test, a$n)
    # Quantiles tronqués pour garder les longues queues du t lisibles.
    bornes <- c(q(.001), q(.999), quant1(.001), quant1(.999), seuil)
    bornes <- bornes[is.finite(bornes)]; x <- seq(min(bornes), max(bornes), length.out = 3000)
    f0 <- dens0(x); f1 <- dens1(x)
    rej <- switch(a$alternative, droite = x >= seuil, gauche = x <= seuil, bilateral = x <= seuil[1] | x >= seuil[2])
    # Échelle de la moyenne : changement de variable x̄ = μ0 + z σ/√n.
    et <- a$sigma / sqrt(a$n)
    xx <- if (echelle_moy) a$mu0 + x * et else x
    g0 <- if (echelle_moy) f0 / et else f0; g1 <- if (echelle_moy) f1 / et else f1
    sx <- if (echelle_moy) a$mu0 + seuil * et else seuil
    shade <- function(mask, y, col) { runs <- split(seq_along(mask), cumsum(c(TRUE, diff(mask) != 0))); for (i in runs) if (mask[i[1]] && length(i) > 1) polygon(c(xx[i[1]], xx[i], xx[tail(i, 1)]), c(0, y[i], 0), col = col, border = NA) }
    par(mar = c(4.5, 4.5, 4.2, 1))
    plot(xx, g0, type = 'n', ylim = c(0, max(g0, g1, na.rm = TRUE) * 1.08), xaxt = 'n', yaxt = 'n',
         xlab = if (echelle_moy) 'Moyenne de l’échantillon x̄' else if (a$test == 'z') 'Statistique z' else 'Statistique t', ylab = 'Densité')
    axe_fr(1); axe_fr(2)
    shade(!rej, g1, adjustcolor('#3498db', .30)); shade(rej, g1, adjustcolor('#2ca25f', .45)); shade(rej, g0, adjustcolor('#e74c3c', .55))
    lines(xx, g0, col = '#c0392b', lwd = 2); lines(xx, g1, col = '#2471a3', lwd = 2); abline(v = sx, lty = 2, lwd = 2, col = '#555555')
    u <- par('usr')
    legend(mean(u[1:2]), u[4], xjust = 0.5, yjust = 0, xpd = TRUE, legend = c('Sous H₀', 'Sous μ₁', 'Seuil critique', 'α', 'Puissance', 'β'),
           col = c('#c0392b', '#2471a3', '#555555', NA, NA, NA), lty = c(1, 1, 2, NA, NA, NA), lwd = 2,
           fill = c(NA, NA, NA, adjustcolor('#e74c3c', .55), adjustcolor('#2ca25f', .45), adjustcolor('#3498db', .30)),
           border = NA, bty = 'n', cex = .8, ncol = 3, x.intersp = .6)
  }, res = 110)

  # ── Planifier ───────────────────────────────────────────────────────────
  plan_result <- reactive({ a <- params(); a$n <- NULL; do.call(taille, c(a, list(cible = input$cible))) })
  pertes <- reactive({ x <- input$pertes; if (length(x) != 1 || !is.finite(x) || x < 0 || x >= 100) 0 else x / 100 })

  output$plan <- renderUI({
    a <- params(); r <- plan_result(); p <- pcur()
    scenario <- pp('Test ', a$test, ' ', NOMS_ALTERNATIVE[[a$alternative]], ' ; μ₀ = ', fmt_n(a$mu0), ' ; μ₁ = ', fmt_n(a$mu1), ' ; σ = ', fmt_n(a$sigma), ' ; α = ', fmt_n(a$alpha),
                   '. Différence = ', fmt_n(a$mu1 - a$mu0), ' ; effet standardisé d = ', fmt_n((a$mu1 - a$mu0) / a$sigma), '.')
    courant <- pp('Pour la taille actuelle n = ', fmt_entier(a$n), ', la puissance est de ', fmt_pct(p, 2), ' (β = ', fmt_pct(1 - p, 2), ').')
    if (is.na(r$n)) return(tagList(scenario, courant, div(class = 'alert alert-warning', r$raison), p('Essayez une différence non nulle dans la direction du test, ou une cible plus faible. La recherche est limitée à 1 000 000 observations.')))
    avant <- a; avant$n <- r$n - 1
    d <- (a$mu1 - a$mu0) / a$sigma; napp <- taille_approx(d, a$alpha, input$cible, a$alternative)
    za <- if (a$alternative == 'bilateral') qnorm(1 - a$alpha / 2) else qnorm(1 - a$alpha)
    pe <- pertes()
    tagList(scenario, courant,
      div(class = 'alert alert-success', h4(paste('Taille minimale :', fmt_entier(r$n))),
        pp('Pour une cible de ', fmt_pct(input$cible), ', la puissance atteinte est ', fmt_pct(r$puissance, 2), ' et β vaut ', fmt_pct(1 - r$puissance, 2), '.'),
        if (r$n > 2) pp('Avec n = ', fmt_entier(r$n - 1), ', la puissance serait ', fmt_pct(do.call(puissance, avant), 2), ' : la cible ne serait pas atteinte.') else p('La recherche commence à n = 2.'),
        if (pe > 0) pp('<strong>À recruter</strong>, avec ', fmt_n(100 * pe, 0), ' % de pertes anticipées : ', fmt_entier(r$n), ' / (1 − ', fmt_n(pe, 2), ') = ', fmt_n(r$n / (1 - pe), 2), ', soit <strong>', fmt_entier(recrutement(r$n, pe)), '</strong> personnes.')),
      tags$details(tags$summary('Vérification par l’approximation normale'),
        div(class = 'calcul-detail',
          withMathJax(helpText(paste0('$$n\\approx\\left(\\frac{z_{', if (a$alternative == 'bilateral') '1-\\alpha/2' else '1-\\alpha', '}+z_{1-\\beta}}{d}\\right)^2=\\left(\\frac{',
            gsub(',', '{,}', fmt_n(za)), '+', gsub(',', '{,}', fmt_n(qnorm(input$cible))), '}{', gsub(',', '{,}', fmt_n(abs(d))), '}\\right)^2=', gsub(',', '{,}', fmt_n(napp, 2)), '$$'))),
          pp('Arrondie vers le haut, l’approximation donne ', fmt_entier(ceiling(napp - 1e-9)), '. ',
             if (a$test == 't') 'Le test t demande un peu plus d’observations, parce qu’il estime σ : la recherche exacte en tient compte.' else 'Pour le test z, l’écart avec la recherche exacte vient surtout de la queue opposée, que l’approximation néglige en bilatéral.'))),
      pp('Interprétation : si μ = ', fmt_n(a$mu1), ' et que les hypothèses du modèle sont respectées, environ ', fmt_pct(r$puissance), ' des échantillons de taille ', fmt_entier(r$n), ' conduiraient au rejet de H₀.'))
  })

  output$plan_courbe <- renderPlot({
    a <- params(); r <- plan_result(); maxn <- if (is.na(r$n)) max(100, 2 * a$n) else max(100, 2 * a$n, ceiling(1.25 * r$n)); maxn <- min(maxn, 1000000)
    x <- unique(round(seq(2, maxn, length.out = 400))); y <- vapply(x, function(n) { b <- a; b$n <- n; do.call(puissance, b) }, numeric(1))
    par(mar = c(4.5, 4.5, 1, 1))
    plot(x, y, type = 'l', lwd = 3, col = '#2464a2', ylim = c(0, 1), xlab = 'Taille de l’échantillon n', ylab = 'Puissance (1 − β)', xaxt = 'n', yaxt = 'n')
    axe_fr(1); axe_fr(2, seq(0, 1, .2)); grid()
    abline(h = input$cible, col = '#b03a2e', lty = 2, lwd = 2); points(a$n, pcur(), pch = 19, col = '#d35400', cex = 1.4)
    if (!is.na(r$n)) { abline(v = r$n, col = '#218c5b', lty = 2); points(r$n, r$puissance, pch = 19, col = '#218c5b', cex = 1.4) }
    legend('bottomright', legend = c('Puissance visée', 'Taille actuelle', if (!is.na(r$n)) 'Taille minimale'), col = c('#b03a2e', '#d35400', if (!is.na(r$n)) '#218c5b'),
           lty = c(2, NA, if (!is.na(r$n)) NA), pch = c(NA, 19, if (!is.na(r$n)) 19), bty = 'n', cex = .8, inset = c(.08, .03))
  }, res = 110)

  output$comparaison <- renderTable({
    a <- params()
    do.call(rbind, lapply(c('z', 't'), function(test) {
      b <- a; b$test <- test; p <- do.call(puissance, b); b$n <- NULL; r <- do.call(taille, c(b, list(cible = input$cible)))
      data.frame(Test = paste('Test', test), `Puissance actuelle` = fmt_pct(p, 2),
                 `Taille minimale` = if (is.na(r$n)) 'Non atteinte' else fmt_entier(r$n), check.names = FALSE)
    }))
  }, striped = TRUE, bordered = TRUE)

  output$sensibilite <- renderTable({
    a <- params(); r <- plan_result(); if (is.na(r$n)) return(NULL); a$n <- r$n; effet <- a$mu1 - a$mu0
    scenarios <- list('Hypothèses de départ' = a, 'Différence réduite de 20\u00a0%' = within(a, mu1 <- mu0 + 0.8 * effet),
                      'Écart-type augmenté de 20\u00a0%' = within(a, sigma <- 1.2 * sigma),
                      'Les deux à la fois' = within(a, { mu1 <- mu0 + 0.8 * effet; sigma <- 1.2 * sigma }))
    data.frame(Scénario = names(scenarios),
      `Différence` = vapply(scenarios, function(b) fmt_n(b$mu1 - b$mu0), ''),
      `Écart-type` = vapply(scenarios, function(b) fmt_n(b$sigma), ''),
      `d` = vapply(scenarios, function(b) fmt_n((b$mu1 - b$mu0) / b$sigma), ''),
      Puissance = vapply(scenarios, function(b) fmt_pct(do.call(puissance, b), 1), ''), check.names = FALSE) |>
      setNames(c('Scénario', 'Différence', 'Écart-type', 'd', paste0('Puissance à n\u00a0=\u00a0', fmt_entier(r$n))))
  }, striped = TRUE, bordered = TRUE)

  # ── Simuler ─────────────────────────────────────────────────────────────
  simulation <- eventReactive(input$lancer_simulation, {
    a <- params(); B <- input$repetitions; g <- input$graine
    validate(need(length(B) == 1 && is.numeric(B) && is.finite(B) && B == floor(B) && B >= 100 && B <= 100000, 'Indiquez un nombre entier d’études entre 100 et 100 000.'),
             need(length(g) == 1 && is.numeric(g) && is.finite(g) && g >= 1 && g <= .Machine$integer.max && g == floor(g), 'La graine doit être un entier positif valide.'))
    etudes <- do.call(simuler_etudes, c(a, list(B = B, graine = g)))
    list(params = a, B = B, graine = g, etudes = etudes, seuil = seuils(a$alpha, a$alternative, a$test, a$n), theorique = do.call(puissance, a))
  })
  simulation_perimee <- reactive({
    r <- simulation(); a <- tryCatch(params(), error = function(e) NULL)
    is.null(a) || !identical(a, r$params) || !identical(as.numeric(input$repetitions), as.numeric(r$B)) || !identical(as.numeric(input$graine), as.numeric(r$graine))
  })

  output$simulation_resume <- renderUI({
    if (input$lancer_simulation == 0) return(div(class = 'alert alert-info', 'Choisissez le nombre d’études et la graine, puis cliquez sur « Lancer la simulation ».'))
    r <- simulation(); nb <- sum(r$etudes$rejet); prop <- mean(r$etudes$rejet)
    emc <- erreur_mc(r$theorique, r$B)
    tagList(if (simulation_perimee()) div(class = 'alert alert-warning', 'Les paramètres, le nombre d’études ou la graine ont changé depuis cette simulation. Relancez-la pour utiliser les valeurs actuelles.'),
      div(class = 'alert alert-success', h4(HTML(paste0(fmt_entier(nb), ' rejets sur ', fmt_entier(r$B), ' études : ', fmt_pct(prop)))),
        pp('Puissance théorique : ', fmt_pct(r$theorique), ' ; écart simulation − théorie : ', fmt_signe(100 * (prop - r$theorique)), ' points de pourcentage.'),
        pp('Erreur type Monte-Carlo attendue : √(p(1 − p)/B) = ', fmt_n(100 * emc, 2), ' points. Environ 95 % des simulations de ', fmt_entier(r$B), ' études donnent une proportion entre ',
           fmt_pct(max(0, r$theorique - 1.96 * emc)), ' et ', fmt_pct(min(1, r$theorique + 1.96 * emc)), '.')),
      pp('Simulation enregistrée : test ', r$params$test, ' ', NOMS_ALTERNATIVE[[r$params$alternative]], ', n = ', fmt_entier(r$params$n), ', μ₀ = ', fmt_n(r$params$mu0),
         ', μ₁ = ', fmt_n(r$params$mu1), ', σ = ', fmt_n(r$params$sigma), ', α = ', fmt_n(r$params$alpha), ', graine ', r$graine, '.'))
  })

  output$simulation_graphique <- renderPlot({
    req(input$lancer_simulation > 0); r <- simulation(); x <- r$etudes$stat
    limites <- range(c(quantile(x, c(.005, .995), names = FALSE), r$seuil))
    b <- pretty(limites, n = 35); b <- sort(unique(c(b, r$seuil))); b <- b[is.finite(b)]
    b <- c(-Inf, b, Inf); counts <- tabulate(findInterval(x, b, all.inside = TRUE), nbins = length(b) - 1)
    # Les deux classes extrêmes, qui regroupent les rares valeurs hors plage, ne sont pas tracées.
    milieux <- (head(b, -1) + tail(b, -1)) / 2; keep <- is.finite(milieux)
    mi <- milieux[keep]; cnt <- counts[keep]
    rej <- switch(r$params$alternative, droite = mi > r$seuil, gauche = mi < r$seuil, bilateral = mi < r$seuil[1] | mi > r$seuil[2])
    par(mar = c(4.5, 4.5, 1, 1))
    plot(range(b[is.finite(b)]), c(0, max(1, cnt) * 1.15), type = 'n', xaxt = 'n', yaxt = 'n',
         xlab = if (r$params$test == 'z') 'Statistique z simulée' else 'Statistique t simulée', ylab = 'Nombre d’études')
    axe_fr(1); axe_fr(2)
    lo <- head(b, -1)[keep]; hi <- tail(b, -1)[keep]; rect(lo, 0, hi, cnt, col = ifelse(rej, '#2ca25f', '#5b9bd5'), border = 'white')
    abline(v = r$seuil, lty = 2, lwd = 2, col = '#555555')
    legend('topright', legend = c('Rejet de H₀', 'Non-rejet de H₀', 'Seuil critique'), fill = c('#2ca25f', '#5b9bd5', NA), border = c(NA, NA, NA),
           lty = c(NA, NA, 2), col = c(NA, NA, '#555555'), bty = 'o', box.col = NA, bg = adjustcolor('white', 0.9), cex = .85, inset = .03)
  }, res = 110)

  output$simulation_explication <- renderUI({
    req(input$lancer_simulation > 0); r <- simulation(); tagList(
    p('Chaque barre regroupe les statistiques des études simulées : le vert indique un rejet de H₀ et le bleu un non-rejet. Les pointillés marquent les seuils critiques. Les rares valeurs hors de la plage affichée sont comptées dans les pourcentages, mais ne sont pas tracées.'),
    p('La proportion observée fluctue d’une simulation à l’autre. Un plus grand nombre d’études réduit cette fluctuation ; il ne modifie pas la puissance théorique de chaque étude, qui dépend de n.'),
    if (r$params$mu1 == r$params$mu0) p('Ici, μ₁ = μ₀ : les rejets simulés sont des erreurs de type I ; leur fréquence attendue est α.')
    else p('La puissance décrit la probabilité de rejeter H₀ pour la moyenne μ₁ choisie, sous les hypothèses du modèle. Un rejet ne prouve pas à lui seul qu’un effet est important en pratique.'))
  })

  exemples_table <- reactive({
    req(input$lancer_simulation > 0); r <- simulation(); e <- head(r$etudes, 10); st <- if (r$params$test == 'z') 'z' else 't'
    df <- data.frame(Étude = as.character(seq_len(nrow(e))), `Moyenne x̄` = vapply(e$moyenne, fmt_n, ''),
      `Écart-type S` = vapply(e$ecart_type, fmt_n, ''), Statistique = vapply(e$stat, fmt_n, ''),
      `Valeur p` = vapply(e$p, fmt_p, ''), Décision = ifelse(e$rejet, 'Rejet de H₀', 'Non-rejet'), check.names = FALSE)
    names(df)[4] <- paste('Statistique', st)
    df
  })
  output$sim_table <- renderTable(exemples_table(), striped = TRUE, bordered = TRUE)

  output$simulation_exemples <- renderUI({
    req(input$lancer_simulation > 0); r <- simulation()
    sig <- r$etudes$rejet; moy <- r$etudes$moyenne
    tagList(h4('Les dix premières études simulées'),
      tableOutput('sim_table'),
      pp(class = 'text-muted', 'Chaque ligne est une étude complète de ', fmt_entier(r$params$n), ' observations. ',
         if (r$params$test == 't') 'Le test t utilise l’écart-type S de chaque échantillon ; z utiliserait σ. ' else 'Le test z utilise σ ; S est donné à titre indicatif. ',
         'Une étude est significative lorsque sa valeur p est inférieure à α = ', fmt_n(r$params$alpha), '.'),
      if (any(sig) && r$params$mu1 != r$params$mu0) pp(class = 'text-muted',
         'Sur l’ensemble des études, la moyenne x̄ vaut en moyenne ', fmt_n(mean(moy)), ' ; parmi les seules études significatives, elle vaut ', fmt_n(mean(moy[sig])),
         '. Retenir seulement les résultats significatifs surestime la différence lorsque la puissance est faible.'))
  })
}

# ── Page partagée ─────────────────────────────────────────────────────────
# Sans cela, Shiny refabrique la page entière pour chaque visiteur, ce qui fait
# attendre une classe qui ouvre l'application en même temps. La page est ici
# fabriquée une seule fois, puis servie à tous. En cas d'imprévu, l'application
# revient d'elle-même au fonctionnement habituel de Shiny.
page_partagee <- function(ui, cle = function(req) "page") {
  pages <- new.env(parent = emptyenv())
  function(req) {
    k <- paste0("p_", cle(req))
    if (is.null(pages[[k]])) {
      contenu <- if (is.function(ui)) ui(req) else ui
      html <- tryCatch(
        enc2utf8(paste(get("renderPage", asNamespace("shiny"))(contenu), collapse = "\n")),
        error = function(e) { message("Page partagée indisponible : ", conditionMessage(e)); NULL })
      if (is.null(html) || !grepl("</html>", html, fixed = TRUE)) return(contenu)
      pages[[k]] <- html
    }
    shiny::httpResponse(200L, "text/html; charset=UTF-8", pages[[k]])
  }
}

shinyApp(page_partagee(ui), server)
