library(shiny)
library(DT)

# Asymétrie et voussure (définitions des moments ; voussure = 3 pour la loi normale)
fr <- function(x, d = 4) ifelse(is.infinite(x), ifelse(x > 0, "+∞", "−∞"),
                                formatC(x, format = "f", digits = d, decimal.mark = ","))
skewness <- function(x) { m <- mean(x); s <- sqrt(mean((x - m)^2)); mean((x - m)^3) / s^3 }
kurtosis <- function(x) { m <- mean(x); s2 <- mean((x - m)^2); mean((x - m)^4) / s2^2 }

source("global.R")


ui <- fluidPage(
  withMathJax(),
  tags$div(HTML("<script type='text/x-mathjax-config' >
                MathJax.Hub.Config({
                tex2jax: {inlineMath: [['$','$'], ['\\\\(','\\\\)']]}
                });
                </script >
                ")),
  tags$head(tags$style(HTML("body { font-size: 17px; } table.dataTable { font-size: 16px; }"))),
  # Lien vers le manuel
  div(class = "titre-et-manuel",
    tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .titre-et-manuel { display: flex; align-items: center; justify-content: space-between; gap: 20px; }
  .titre-et-manuel a.lien-manuel { margin-left: auto; }
  @media (max-width: 600px) { .titre-et-manuel { flex-wrap: wrap; row-gap: 0; } }
"))),
    titlePanel("La loi normale"),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : Distribution normale",
      href = "https://dcstats.org/SimNormal/")),
  sidebarLayout(
    sidebarPanel(
      h4("Paramètres de la Distribution"),
      radioButtons("inputmode",
        "Modalité d'entrée:",
        c(
          "Glissière" = "slider",
          "Numérique" = "box"
        ),
        inline = TRUE
      ),
      conditionalPanel(
        condition = "input.inputmode == 'slider'",
        sliderInput("mu",
          expression("\u03BC"),
          min = -100,
          max = 100,
          step = 1,
          value = 0
        ),
        sliderInput("sigma",
          expression("\u03C3"),
          min = 0.1,
          max = 40,
          step = 0.1,
          value = 10
        )
      ),
      conditionalPanel(
        condition = "input.inputmode == 'box'",
        fluidPage(
          column(
            6,
            numericInput("mu2",
              expression("\u03BC"),
              min = -100,
              max = 100,
              step = 1,
              value = 0
            )
          ),
          column(
            6,
            numericInput("sigma2",
              expression("\u03C3"),
              min = 0.1,
              max = 40,
              step = 0.1,
              value = 10
            )
          )
        )
      ),
      p(),
      wellPanel(
  style = "background: lightblue",

  titlePanel(h3("Mode d'emploi")),

  helpText(

    strong("Paramètres de la distribution"), p(),

    "La moyenne $\\mu$ détermine la position de la distribution et l'écart-type $\\sigma$ sa dispersion. ",
    "Ces paramètres peuvent être définis à l'aide de glissières ou saisis numériquement. ",
    "La distribution normale standard correspond à $\\mu=0$ et $\\sigma=1$.",

    p(),

    strong("Parcours de l'application"), p(),

    strong("Théorie"), " — Comprendre les paramètres $\\mu$ et $\\sigma$, la standardisation, la fonction de densité, ",
    "les probabilités et les principales propriétés de la distribution normale.",

    p(),

    strong("Variable X"), " — Choisir une ou deux valeurs de X et observer la probabilité correspondant à la région ",
    "inférieure, supérieure ou comprise entre deux valeurs.",

    p(),

    strong("Probabilité"), " — Effectuer l'opération inverse : fixer une probabilité et déterminer la ou les valeurs de X correspondantes.",

    p(),

    strong("Simulation"), " — Générer un échantillon aléatoire et comparer sa distribution, ses probabilités et ses caractéristiques ",
    "aux valeurs théoriques attendues.",

    p(),

    strong("Tableau"), " — Consulter deux formes classiques de la table de la normale standard : l'aire entre 0 et z ",
    "et la probabilité cumulative $P(Z\\leq z)$.",

    p(),

    strong("Calculateur"), " — Calculer directement une probabilité entre deux valeurs de X ou déterminer un quantile ",
    "à partir d'une probabilité cumulative."
  )
)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Théorie",
          h4(
            helpText(
              "La distribution normale permet de modéliser une vaste gamme de variables aléatoires continues. Elle ",
              "est définie par deux paramètres: la moyenne, notée $\\mu$, reflétant le centre de la distribution, ",
              "et l'écart-type, noté $\\sigma$, reflétant sa dispersion."
            ),
            p(),
            strong("Effet des paramètres sur la distribution :"),
            fluidRow(
              column(
                8,
                align = "center",
                plotOutput(
                  "paramNorm",
                  width = "100%",
                  height = "280px"
                )
              )
            ),
            helpText(
              "Une simple transformation linéaire impliquant ces deux quantités permet de définir ",
              "la distance séparant $x$ de $\\mu$ en termes d'écart-type : ",
              "$$z=\\frac{x-\\mu}{\\sigma}$$",
              "Si $X$ est une variable normalement distribuée avec les paramètres $\\mu$ et $\\sigma$, ",
              "alors la variable standardisée $Z$ suit une distribution normale de moyenne 0 et d'écart-type 1 : ",
              "$$X \\sim N(\\mu, \\sigma)\\quad \\Rightarrow \\quad Z \\sim N(0,1)$$",
              "Ce score standardisé intervient directement dans la définition de la ",
              strong("fonction de densité normale"), " :",
              h4(
                "$$f(x) = \\frac{1}{\\sigma\\sqrt{2\\pi}}
      e^{-\\frac{1}{2}\\left(\\frac{x-\\mu}{\\sigma}\\right)^2},
      \\qquad -\\infty < x < \\infty$$"
              ),
              "La fonction de densité décrit la forme de la distribution et la concentration relative des valeurs autour de la moyenne. ",
              "Sa hauteur en un point donné n'est pas une probabilité : une probabilité correspond à une aire sous la courbe, calculée sur un intervalle.",
              p(),
              "La forme caractéristique de la distribution normale est illustrée ci-dessous :"
            ),
            fluidRow(
              column(
                8,
                align = "center",
                plotOutput("basenorm", width = "100%")
              )
            ),
            helpText(
              "Pour la distribution normale standard, l'aire sous la courbe à gauche d'une valeur $z$ correspond à la probabilité que $Z$ soit inférieur ou égal à cette valeur. ",
              "Par exemple, environ 97,5 % de la distribution se trouve à gauche de $z = 1,96$ :",
              h4(
                "$$P(Z \\leq 1,96)
    = \\int_{-\\infty}^{1,96}
    \\frac{1}{\\sqrt{2\\pi}}
    e^{-\\frac{z^2}{2}}\\,dz
    \\approx 0,975$$"
              ),
              "Pour une variable $X$ suivant une loi normale de moyenne $\\mu$ et d'écart-type $\\sigma$, la probabilité qu'elle prenne une valeur comprise entre deux bornes $a$ et $b$ est :",
              h4(
                "$$P(a \\leq X \\leq b)
    = \\int_a^b
    \\frac{1}{\\sigma\\sqrt{2\\pi}}
    e^{-\\frac{1}{2}
    \\left(\\frac{x-\\mu}{\\sigma}\\right)^2}\\,dx$$"
              ),
              "La ", strong("fonction de répartition"), ", notée $F(x)$, donne directement la probabilité cumulative à gauche d'une valeur $x$ :",
              h4(
                "$$F(x)=P(X\\leq x)
    = \\int_{-\\infty}^{x}
    \\frac{1}{\\sigma\\sqrt{2\\pi}}
    e^{-\\frac{1}{2}
    \\left(\\frac{t-\\mu}{\\sigma}\\right)^2}\\,dt$$"
              ),
              "La ", strong("fonction quantile"), " réalise l'opération inverse : à partir d'une probabilité cumulative $p$, elle détermine la valeur de $X$ correspondante. ",
              "Si $\\Phi^{-1}(p)$ désigne le quantile de la distribution normale standard, alors :",
              h4(
                "$$Q(p)=\\mu+\\sigma\\Phi^{-1}(p)$$"
              ),
              "Ces deux opérations seront explorées directement dans les onglets ",
              strong("Variable X"), " et ", strong("Probabilité"), ".", p(),
              "La distribution normale possède également plusieurs propriétés caractéristiques :", p(),
              "$\\bullet$ Elle est symétrique autour de sa moyenne.", br(),
              "$\\bullet$ Elle est unimodale.", br(),
              "$\\bullet$ Sa moyenne, sa médiane et son mode coïncident.", br(),
              "$\\bullet$ Son coefficient d'asymétrie est nul.", br(),
              "$\\bullet$ Sa kurtose est égale à 3 (excès de kurtose égal à 0).", br(),
              "$\\bullet$ Ses points d'inflexion se trouvent à $\\mu-\\sigma$ et $\\mu+\\sigma$.", br(),
              "$\\bullet$ Ses deux extrémités s'approchent asymptotiquement de l'axe horizontal.", br(),
              "$\\bullet$ L'aire totale sous la courbe est égale à 1.", p()
            )
          )
        ),
        tabPanel(
          "Variable X",
          h4("Aire sous la courbe:"),
          radioButtons("tail",
            "Zone étudiée:",
            choices = list(
              "Supérieure" = "upper",
              "Inférieure" = "lower",
              "Entre 2 points" = "two"
            ),
            selected = "lower",
            inline = TRUE
          ),
          plotOutput("distPlot"),
          uiOutput("vxctrl"),
          plotOutput("cumPlot")
        ),
        tabPanel(
          "Probabilité",
          h4("Aire sous la courbe:"),
          radioButtons("tail2",
            "Zone étudiée:",
            choices = list(
              "Supérieure" = "upper",
              "Inférieure" = "lower",
              "Bilatérale" = "two"
            ),
            selected = "upper",
            inline = TRUE
          ),
          plotOutput("distPlot2"),
          uiOutput("pctrl"),
          plotOutput("quantPlot")
        ),
        tabPanel(
          "Simulation",
          numericInput("n",
            "Nombre de données à générer:",
            value = 5000,
            step = 10,
            width = "20%"
          ),
          actionButton(
  "simuler",
  "Générer un nouvel échantillon"
),
p(),
          plotOutput("DatHist"),
          fluidRow(
            column(
              7,
              uiOutput("probbtw2")
            ),
            column(
              5,
              uiOutput("calc32"),
              tags$head(tags$style("#calc32{color: red;
                                 font-size: 25px;
                                 font-style: bold;
                                 }"))
            )
          ),
          h4("Statistiques Descriptives"),
          dataTableOutput("DatStats")
        ),
        tabPanel(
          "Tableau",
          radioButtons("TblType",
            h4("Distribution Normale:"),
            choices = c(
  "Probabilité cumulative" = "cum",
  "Aire entre 0 et z" = "ncum"
),
            selected = "ncum",
            inline = TRUE
          ),
          conditionalPanel(
            condition = "input.TblType == 'ncum'",
            fluidRow(
              column(6,
                aligh = "left",
                uiOutput("NormTblLbl")
              ),
              column(6,
                align = "center",
                plotOutput("NormTblGrf", width = 400, height = 300)
              )
            ),
            dataTableOutput("NormTbl")
          ),
          conditionalPanel(
            condition = "input.TblType == 'cum'",
            fluidRow(
              column(6,
                aligh = "left",
                uiOutput("NormTblLbl2")
              ),
              column(6,
                align = "center",
                plotOutput("NormTblGrf2", width = 400, height = 300)
              )
            ),
            dataTableOutput("NormTbl2")
          )
        ),
        tabPanel(
          "Calculateur",
          uiOutput("calc")
        )
      )
    )
  )
)


server <- function(input, output, session) {
  n <- reactive(input$n)
  mu <- reactive({
    ifelse(input$inputmode == "slider", input$mu, input$mu2)
  })
  sigma <- reactive({
    ifelse(input$inputmode == "slider", input$sigma, input$sigma2)
  })
  
  observeEvent(input$inputmode, {

  if (input$inputmode == "box") {

    updateNumericInput(
      session,
      "mu2",
      value = input$mu
    )

    updateNumericInput(
      session,
      "sigma2",
      value = input$sigma
    )

  } else {

    updateSliderInput(
      session,
      "mu",
      value = input$mu2
    )

    updateSliderInput(
      session,
      "sigma",
      value = input$sigma2
    )
  }

}, ignoreInit = TRUE)

sim <- eventReactive(
  input$simuler,
  {
    list(
      data = sort(rnorm(n(), mu(), sigma())),
      mu = mu(),
      sigma = sigma(),
      n = n()
    )
  },
  ignoreNULL = FALSE
)

dat <- reactive({
  sim()$data
})

mu_sim <- reactive({
  sim()$mu
})

sigma_sim <- reactive({
  sim()$sigma
})

n_sim <- reactive({
  sim()$n
})

  output$vxctrl <- renderUI({
    pas <- sigma() / 50

    if (input$inputmode == "slider") {
      if (input$tail == "lower" || input$tail == "upper") {
        valeur_initiale <- if (input$tail == "lower") {
          mu() - 1.96 * sigma()
        } else {
          mu() + 1.96 * sigma()
        }

        sliderInput(
          "rng",
          "Valeur de X :",
          min = round(mu() - 4 * sigma(), 2),
          max = round(mu() + 4 * sigma(), 2),
          value = round(valeur_initiale, 2),
          step = pas,
          width = "100%"
        )
      } else {
        sliderInput(
          "rng",
          "Valeurs de X :",
          min = round(mu() - 4 * sigma(), 2),
          max = round(mu() + 4 * sigma(), 2),
          value = c(
            round(mu() - 1.96 * sigma(), 2),
            round(mu() + 1.96 * sigma(), 2)
          ),
          step = pas,
          width = "100%"
        )
      }
    } else {
      if (input$tail == "lower" || input$tail == "upper") {
        valeur_initiale <- if (input$tail == "lower") {
          mu() - 1.96 * sigma()
        } else {
          mu() + 1.96 * sigma()
        }

        numericInput(
          "rng",
          "Valeur de X :",
          min = round(mu() - 4 * sigma(), 2),
          max = round(mu() + 4 * sigma(), 2),
          value = round(valeur_initiale, 2),
          step = pas,
          width = "20%"
        )
      } else {
        fluidRow(
          column(
            4,
            numericInput(
              "rngL",
              "Limite inférieure :",
              min = round(mu() - 4 * sigma(), 2),
              max = round(mu() + 4 * sigma(), 2),
              value = round(mu() - 1.96 * sigma(), 2),
              step = pas,
              width = "100%"
            )
          ),
          column(
            4,
            numericInput(
              "rngU",
              "Limite supérieure :",
              min = round(mu() - 4 * sigma(), 2),
              max = round(mu() + 4 * sigma(), 2),
              value = round(mu() + 1.96 * sigma(), 2),
              step = pas,
              width = "100%"
            )
          )
        )
      }
    }
  })

  output$pctrl <- renderUI({
    if (input$inputmode == "slider") {
      sliderInput("rngp",
        "Probabilité:",
        min = 0,
        max = 1,
        value = 0.05,
        step = 0.01,
        width = "100%"
      )
    } else if (input$inputmode == "box") {
      fluidPage(
        column(
          8,
          numericInput("rngp",
            "Probabilité:",
            min = 0,
            max = 1,
            value = 0.05,
            step = 0.01,
            width = "50%"
          )
        )
      )
    }
  })

  output$distPlot <- renderPlot({
    req(input$rng, length(input$rng) == (if (input$tail == "two") 2 else 1))
    if (input$tail == "upper" || input$tail == "lower") {
      req(input$rng)

      pgnorm(
        input$rng,
        mean = mu(),
        sd = sigma(),
        tail = input$tail
      )
    } else {
      if (input$inputmode == "box") {
        req(input$rngL, input$rngU)

        pgnorm(
          c(input$rngL, input$rngU),
          mean = mu(),
          sd = sigma(),
          tail = "two"
        )
      } else {
        req(input$rng)
        req(length(input$rng) == 2)

        pgnorm(
          input$rng,
          mean = mu(),
          sd = sigma(),
          tail = "two"
        )
      }
    }
  })

  output$cumPlot <- renderPlot({
    req(input$rng, length(input$rng) == (if (input$tail == "two") 2 else 1))
    xseq <- seq(
      mu() - 4 * sigma(),
      mu() + 4 * sigma(),
      length.out = 500
    )

    cumulative <- pnorm(xseq, mean = mu(), sd = sigma())

    if (input$tail == "two") {
      if (input$inputmode == "slider") {
        rg <- input$rng
      } else {
        rg <- c(input$rngL, input$rngU)
      }
    } else {
      rg <- input$rng
    }

    req(rg)

    plot(
      xseq,
      cumulative,
      col = "darkorange",
      xlab = "Variable X",
      ylab = "Probabilité cumulative",
      type = "l",
      lwd = 2,
      main = "Fonction de répartition",
      cex.axis = 1.2,
      cex.main = 1.8,
      cex.lab = 1.5
    )

    # Un seul point
    if (input$tail != "two") {
      p_cum <- pnorm(rg, mean = mu(), sd = sigma())

      segments(
        rg, 0,
        x1 = rg, y1 = p_cum,
        lty = 2, lwd = 2, col = "red"
      )

      segments(
        min(xseq), p_cum,
        x1 = rg, y1 = p_cum,
        lty = 2, lwd = 2, col = "red"
      )

      points(
        rg, p_cum,
        pch = 19,
        col = "darkgreen",
        cex = 1.5
      )

      text(
        min(xseq),
        p_cum,
        paste0(
          "P(X ≤ ", round(rg, 2), ") = ",
          round(p_cum, 4)
        ),
        adj = if (p_cum < 0.8) c(0, -1) else c(0, 2),
        cex = 1.2,
        col = "red"
      )
    } else {
      p1 <- pnorm(rg[1], mean = mu(), sd = sigma())
      p2 <- pnorm(rg[2], mean = mu(), sd = sigma())
      p_between <- p2 - p1

      segments(
        rg, 0,
        x1 = rg,
        y1 = c(p1, p2),
        lty = 2,
        lwd = 2,
        col = "red"
      )

      segments(
        min(xseq),
        c(p1, p2),
        x1 = rg,
        y1 = c(p1, p2),
        lty = 2,
        lwd = 2,
        col = "red"
      )

      points(
        rg,
        c(p1, p2),
        pch = 19,
        col = "darkgreen",
        cex = 1.5
      )

      text(
        min(xseq),
        p1,
        paste0(
          "F(", round(rg[1], 2), ") = ",
          round(p1, 4)
        ),
        adj = if (p1 < 0.8) c(0, -1) else c(0, 2),
        cex = 1.1,
        col = "red"
      )

      text(
        min(xseq),
        p2,
        paste0(
          "F(", round(rg[2], 2), ") = ",
          round(p2, 4)
        ),
        adj = if (p2 < 0.8) c(0, -1) else c(0, 2),
        cex = 1.1,
        col = "red"
      )

      legend(
        "bottomright",
        legend = paste0(
          "P(",
          round(rg[1], 2),
          " ≤ X ≤ ",
          round(rg[2], 2),
          ") = ",
          round(p_between, 4)
        ),
        bty = "n",
        text.col = "red",
        cex = 1.2
      )
    }
  })

  output$distPlot2 <- renderPlot({
    if (is.null(input$rngp)) {
      return(NULL)
    }

    if (input$tail2 == "upper") {
      qgnorm(input$rngp, mean = mu(), sd = sigma(), tail = "upper")
    } else if (input$tail2 == "lower") {
      qgnorm(input$rngp, mean = mu(), sd = sigma(), tail = "lower")
    } else {
      qgnorm(input$rngp, mean = mu(), sd = sigma(), tail = "two")
    }
  })

  output$quantPlot <- renderPlot({
    req(input$rngp)

    p <- input$rngp

    # La fonction quantile standard correspond toujours
    # à une probabilité cumulative à gauche.
    pseq <- seq(0.001, 0.999, by = 0.001)
    quant <- qnorm(pseq, mean = mu(), sd = sigma())

    plot(
      pseq,
      quant,
      col = "darkorange",
      xlab = "Probabilité cumulative",
      ylab = "Variable X",
      type = "l",
      lwd = 2,
      main = "Fonction quantile",
      cex.axis = 1.2,
      cex.main = 1.8,
      cex.lab = 1.5
    )

    if (input$tail2 == "lower") {
      p_cum <- p
      q <- qnorm(p_cum, mean = mu(), sd = sigma())

      points(
        p_cum, q,
        pch = 19,
        col = "darkgreen",
        cex = 1.5
      )

      segments(
        p_cum, min(quant),
        p_cum, q,
        lty = 2,
        lwd = 2,
        col = "red"
      )

      segments(
        0.001, q,
        p_cum, q,
        lty = 2,
        lwd = 2,
        col = "red"
      )

      text(
        p_cum, q,
        paste0(
          "P(X ≤ ", round(q, 4), ") = ",
          round(p, 4)
        ),
        adj = c(if (p_cum > 0.5) 1.05 else -0.05, -0.8),
        cex = 1.3,
        col = "red"
      )
    } else if (input$tail2 == "upper") {
      # Une probabilité p dans la queue supérieure
      # correspond à une probabilité cumulative 1 - p.
      p_cum <- 1 - p
      q <- qnorm(p_cum, mean = mu(), sd = sigma())

      points(
        p_cum, q,
        pch = 19,
        col = "darkgreen",
        cex = 1.5
      )

      segments(
        p_cum, min(quant),
        p_cum, q,
        lty = 2,
        lwd = 2,
        col = "red"
      )

      segments(
        0.001, q,
        p_cum, q,
        lty = 2,
        lwd = 2,
        col = "red"
      )

      text(
        p_cum, q,
        paste0(
          "P(X ≥ ", round(q, 4), ") = ",
          round(p, 4)
        ),
        adj = c(if (p_cum > 0.5) 1.05 else -0.05, -0.8),
        cex = 1.3,
        col = "red"
      )
    } else {
      # Probabilité totale répartie également
      # entre les deux queues.
      p_cum <- c(p / 2, 1 - p / 2)

      q <- qnorm(
        p_cum,
        mean = mu(),
        sd = sigma()
      )

      points(
        p_cum, q,
        pch = 19,
        col = "darkgreen",
        cex = 1.5
      )

      segments(
        p_cum,
        min(quant),
        p_cum,
        q,
        lty = 2,
        lwd = 2,
        col = "red"
      )

      segments(
        0.001,
        q,
        p_cum,
        q,
        lty = 2,
        lwd = 2,
        col = "red"
      )

      legend(
        "bottomright",
        legend = paste0(
          "P(X ≤ ",
          round(q[1], 4),
          " ou X ≥ ",
          round(q[2], 4),
          ") = ",
          round(p, 4)
        ),
        bty = "n",
        text.col = "red",
        cex = 1.3
      )
    }
  })

  output$DatHist <- renderPlot({

  req(dat(), input$ll2)

  x <- dat()

  hist_breaks <- hist(
    x,
    breaks = 30,
    plot = FALSE
  )$breaks

  color_list <- rep(
    "darkgrey",
    length(hist_breaks) - 1
  )

  centres <- (
    hist_breaks[-1] +
      hist_breaks[-length(hist_breaks)]
  ) / 2

  color_list[
    centres >= input$ll2[1] &
      centres <= input$ll2[2]
  ] <- "steelblue"

  hist(
    x,
    main = paste(
      "Distribution de",
      n_sim(),
      "données aléatoires"
    ),
    freq = FALSE,
    breaks = hist_breaks,
    xlab = "X",
    ylab = "Densité",
    col = color_list,
    cex.main = 1.5,
    cex.lab = 1.2
  )

  lines(
    density(x),
    col = "red",
    lwd = 2
  )

  curve(
    dnorm(
      x,
      mean = mu_sim(),
      sd = sigma_sim()
    ),
    add = TRUE,
    lwd = 2,
    lty = 2,
    col = "darkgreen"
  )

  legend(
    "topright",
    legend = c(
      "Densité empirique",
      "Densité théorique"
    ),
    lty = c(1, 2),
    lwd = 2,
    col = c("red", "darkgreen"),
    bty = "n"
  )
})

  output$probbtw2 <- renderUI({

  req(sim())

  sliderInput(
    "ll2",
    label = h3("P(x ≤ X ≤ y)"),
    value = c(
      mu_sim() - sigma_sim(),
      mu_sim() + sigma_sim()
    ),
    min = mu_sim() - 4 * sigma_sim(),
    max = mu_sim() + 4 * sigma_sim(),
    step = sigma_sim() / 50,
    width = "100%"
  )
})

 output$calc32 <- renderUI({

  req(input$ll2, dat())

  borne_inf <- input$ll2[1]
  borne_sup <- input$ll2[2]

  p_emp <- mean(
    dat() >= borne_inf &
      dat() <= borne_sup
  )

  p_theo <- pnorm(
    borne_sup,
    mean = mu_sim(),
    sd = sigma_sim()
  ) -
    pnorm(
      borne_inf,
      mean = mu_sim(),
      sd = sigma_sim()
    )

  HTML(paste0("Empirique : ", fr(p_emp, 4), "<br>Théorique : ", fr(p_theo, 4)))
})


  output$DatStats <- renderDataTable({

  x <- dat()

  statidxn <- c(
    "Moyenne",
    "Variance",
    "Écart-type",
    "Asymétrie",
    "Kurtose",
    "Minimum",
    "Q1",
    "Médiane",
    "Q3",
    "Maximum"
  )

  observe <- c(
    mean(x),
    var(x),
    sd(x),
    skewness(x),
    kurtosis(x),
    min(x),
    quantile(x, 0.25),
    median(x),
    quantile(x, 0.75),
    max(x)
  )

  theorique <- c(
    mu_sim(),
    sigma_sim()^2,
    sigma_sim(),
    0,
    3,
    -Inf,
    qnorm(
      0.25,
      mean = mu_sim(),
      sd = sigma_sim()
    ),
    mu_sim(),
    qnorm(
      0.75,
      mean = mu_sim(),
      sd = sigma_sim()
    ),
    Inf
  )

  res <- data.frame(
    "Indice descriptif" = statidxn,
    "Valeur théorique" = fr(theorique, 4),
    "Valeur observée" = fr(observe, 4),
    check.names = FALSE
  )

  datatable(
    res,
    rownames = FALSE,
    class = "cell-border stripe",
    options = list(
      info = FALSE,
      paging = FALSE,
      searching = FALSE,
      autoWidth = TRUE,
      columnDefs = list(
        list(
          width = "30%",
          targets = "_all"
        )
      )
    )
  )
})

  output$paramNorm <- renderPlot({
    req(mu(), sigma())
    req(is.finite(mu()), is.finite(sigma()), sigma() > 0)

    # Axes fixes : indispensables pour voir l'effet réel
    # des changements de mu et sigma.
    xmin <- -150
    xmax <- 150
    ymax <- dnorm(mu(), mean = mu(), sd = sigma())

    x <- seq(xmin, xmax, length.out = 1000)

    y <- dnorm(
      x,
      mean = mu(),
      sd = sigma()
    )

    plot(
      x, y,
      type = "l",
      lwd = 3,
      col = "darkgreen",
      xlim = c(xmin, xmax),
      ylim = c(0, ymax * 1.05),
      xlab = "Variable X",
      ylab = "Densité",
      main = paste0(
        "μ = ", round(mu(), 2),
        "     σ = ", round(sigma(), 2),
        "     f(μ) = ", round(ymax, 3)
      ),
      cex.main = 1.4,
      cex.lab = 1.2,
      cex.axis = 1.1
    )

    abline(
      v = mu(),
      lty = 2,
      lwd = 2,
      col = "red"
    )

    points(
      mu(),
      dnorm(mu(), mean = mu(), sd = sigma()),
      pch = 19,
      col = "red",
      cex = 1.2
    )
  })

  output$basenorm <- renderPlot({
    z <- seq(-3, 3, by = 0.001)
    densite <- dnorm(z, mean = 0, sd = 1)

    plot(
      z,
      densite,
      type = "l",
      xlab = "z",
      ylab = "Densité",
      main = expression(f(z) == frac(1, sqrt(2 * pi)) * e^{-z^2 / 2}),
      col = "darkgreen",
      lwd = 2,
      cex.lab = 1.5,
      cex.main = 1.5,
      cex.axis = 1.2,
      tck = 0.02
    )

    abline(
      v = 0,
      lty = 2,
      col = "grey50"
    )
  })

  output$NormTblLbl <- renderUI({

  withMathJax(
    helpText(

      h4(
        "$$P(0 \\leq Z \\leq z)
        = \\int_{0}^{z}
        \\frac{1}{\\sqrt{2\\pi}}
        e^{-\\frac{t^2}{2}}\\,dt$$"
      ),

      "Ce tableau donne l'aire sous la courbe normale standard entre la moyenne, $Z=0$, et une valeur positive $z$.", p(),

      "La première colonne indique la valeur de $z$ jusqu'à sa première décimale. ",
      "La deuxième décimale est indiquée dans l'en-tête des colonnes. ",
      "La probabilité recherchée se trouve à l'intersection de la rangée et de la colonne correspondant à la valeur de $z$."
    )
  )
})

  output$NormTblGrf <- renderPlot({
    withMathJax()
    u <- seq(-3, 3, by = .01)
    plot(u,
      dnorm(u),
      main = expression(Z %~% N(0, 1)),
      type = "l",
      axes = FALSE,
      xlab = "",
      ylab = "",
      col = "white",
      cex.main = 2
    )
    
    axis(1)
    I <- which((u > 0 & u < 1.5))
    polygon(
      c(
        u[I],
        rev(u[I])
      ),
      c(dnorm(u)[I], rep(0, length(I))),
      col = "red",
      border = NA
    )
    lines(u,
      dnorm(u),
      lwd = 2,
      col = "blue"
    )
  })

  output$NormTbl <- renderDataTable({

  z_base <- seq(0, 3.0, by = 0.1)
  decimales <- seq(0, 0.09, by = 0.01)

  valeurs <- sapply(
    decimales,
    function(d) {
      pnorm(z_base + d) - 0.5
    }
  )

  m <- data.frame(
    Z = sub(".", ",", sprintf("%.1f", z_base), fixed = TRUE),
    matrix(formatC(valeurs, format = "f", digits = 4, decimal.mark = ","), nrow = nrow(valeurs)),
    check.names = FALSE
  )

  colnames(m) <- c(
    "Z",
    sub(".", ",", sprintf("%.2f", decimales), fixed = TRUE)
  )

  datatable(
    m,
    rownames = FALSE,
    caption = "Aire entre 0 et z",
    class = "cell-border stripe",
    width = "100%",
    options = list(
  info = FALSE,
  paging = TRUE,
  pageLength = 15,
  lengthChange = FALSE,
  language = list(paginate = list(previous = "Précédent", "next" = "Suivant")),
  searching = FALSE,
  autoWidth = FALSE,

  headerCallback = JS(
    "function(thead, data, start, end, display) {
       $(thead).find('th').css('background-color', 'lightblue');
     }"
  ),

  columnDefs = list(
    list(
      width = "9.09%",
      targets = 0:10
    )
  )
)
  ) %>%
    formatStyle(
      "Z",
      backgroundColor = "lightblue"
    )
})

 output$NormTblLbl2 <- renderUI({

  withMathJax(
    helpText(

      h4(
        "$$P(Z \\leq z)
        = \\Phi(z)
        = \\int_{-\\infty}^{z}
        \\frac{1}{\\sqrt{2\\pi}}
        e^{-\\frac{t^2}{2}}\\,dt$$"
      ),

      "Ce tableau donne la probabilité cumulative à gauche d'une valeur $z$ de la distribution normale standard.", p(),

      "La première colonne indique la valeur de $z$ jusqu'à sa première décimale. ",
      "La deuxième décimale est indiquée dans l'en-tête des colonnes. ",
      "La probabilité recherchée se trouve à l'intersection de la rangée et de la colonne correspondant à la valeur de $z$."
    )
  )
})

  output$NormTblGrf2 <- renderPlot({
    withMathJax()
    u <- seq(-3, 3, by = .01)
    plot(u,
      dnorm(u),
      main = expression(Z %~% N(0, 1)),
      type = "l",
      axes = FALSE,
      xlab = "",
      ylab = "",
      col = "white",
      cex.main = 2
    )

    axis(1)
    I <- which((u < 1.5))
    polygon(
      c(
        u[I],
        rev(u[I])
      ),
      c(dnorm(u)[I], rep(0, length(I))),
      col = "red",
      border = NA
    )
    lines(u,
      dnorm(u),
      lwd = 2,
      col = "blue"
    )
  })

  output$NormTbl2 <- renderDataTable({

  # Rangées négatives -3,0 ... -0,0 (on soustrait la 2e décimale), puis 0,0 ... 3,0
  z_neg <- -seq(3.0, 0, by = -0.1)
  z_pos <- seq(0, 3.0, by = 0.1)
  decimales <- seq(0, 0.09, by = 0.01)
  valeurs <- rbind(
    t(sapply(z_neg, function(zb) pnorm(zb - decimales))),
    t(sapply(z_pos, function(zb) pnorm(zb + decimales))))

  m <- data.frame(
    Z = sub(".", ",", c(paste0("-", sprintf("%.1f", abs(z_neg))), sprintf("%.1f", z_pos)), fixed = TRUE),
    matrix(formatC(valeurs, format = "f", digits = 4, decimal.mark = ","), nrow = nrow(valeurs)),
    check.names = FALSE
  )

  colnames(m) <- c(
    "Z",
    sub(".", ",", sprintf("%.2f", decimales), fixed = TRUE)
  )

  datatable(
    m,
    rownames = FALSE,
    caption = "Probabilité cumulative P(Z ≤ z)",
    class = "cell-border stripe",
    width = "100%",
    options = list(
  info = FALSE,
  paging = TRUE,
  pageLength = 15,
  lengthChange = FALSE,
  language = list(paginate = list(previous = "Précédent", "next" = "Suivant")),
  searching = FALSE,
  autoWidth = FALSE,

  headerCallback = JS(
    "function(thead, data, start, end, display) {
       $(thead).find('th').css('background-color', 'lightblue');
     }"
  ),

  columnDefs = list(
    list(
      width = "9.09%",
      targets = 0:10
    )
  )
)
  ) %>%
    formatStyle(
      "Z",
      backgroundColor = "lightblue"
    )
})

 output$calc <- renderUI({

  pas <- sigma() / 50

  fluidPage(

    h4("Calcul d'une probabilité"),

    helpText(
      "Définissez deux valeurs de X pour calculer la probabilité qu'une observation se situe entre ces deux bornes."
    ),

    fluidRow(

      column(
        3,
        numericInput(
          "x1",
          "Limite inférieure :",
          value = mu() - sigma(),
          step = pas,
          width = "140px"
        )
      ),

      column(
        3,
        numericInput(
          "x2",
          "Limite supérieure :",
          value = mu() + sigma(),
          step = pas,
          width = "140px"
        )
      )
    ),

    fluidRow(
      column(
        7,
        plotOutput(
          "NormClcGrf",
          width = "100%",
          height = 400
        )
      )
    ),

    fluidRow(
      column(
        12,
        uiOutput("CalcProb")
      )
    ),

    tags$hr(),

    h4("Calcul d'un quantile"),

    helpText(
      "Indiquez une probabilité cumulative pour déterminer la valeur de X sous laquelle se trouve cette proportion de la distribution."
    ),

    fluidRow(
      column(
        4,
        numericInput(
          "p1",
          "Probabilité cumulative :",
          value = 0.95,
          min = 0.001,
          max = 0.999,
          step = 0.01,
          width = "175px"
        )
      )
    ),

    fluidRow(
      column(
        7,
        plotOutput(
          "NormQtlGrf",
          width = "100%",
          height = 400
        )
      )
    ),

    fluidRow(
      column(
        12,
        uiOutput("CalcQuant")
      )
    )
  )
})
  
  output$CalcProb <- renderUI({

  req(input$x1, input$x2)

  bornes <- sort(c(input$x1, input$x2))
  x1 <- bornes[1]
  x2 <- bornes[2]

  z1 <- (x1 - mu()) / sigma()
  z2 <- (x2 - mu()) / sigma()

  p1 <- pnorm(z1)
  p2 <- pnorm(z2)
  p <- p2 - p1

  withMathJax(
    helpText(
      withMathJax(
        h4(
          paste(
            "$$P(", x1, " \u2264 X \u2264", x2,
            ") = \\displaystyle \\int_{", x1, "}^{", x2,
            "} \\frac{1}{(", sigma(),
            ")\\sqrt{2 \\pi}}",
            "e^{\\left[-0.5 \\left( \\frac{x -",
            mu(), "}{", sigma(), "}\\right)^2 \\right]}",
            "dx = \\color{red}{",  round(p, 4), "}$$"
          )
        )
      )
    ),
    helpText(
      h4(
        paste0(
          "$$P(", round(x1, 4), " \\leq X \\leq ", round(x2, 4), ")",
          " = P(",
          round(z1, 4), " \\leq Z \\leq ", round(z2, 4), ")",
          " = \\Phi(", round(z2, 4), ") - \\Phi(", round(z1, 4), ")",
          " = ", round(p2, 4), " - ", round(p1, 4),
          " = \\color{red}{", round(p, 4), "}$$"
        )
      )
    )
  )
})
  
  output$NormClcGrf <- renderPlot({

  req(input$x1, input$x2)

  bornes <- sort(c(input$x1, input$x2))
  x1 <- bornes[1]
  x2 <- bornes[2]

  normTail(
    m = mu(),
    s = sigma(),
    M = c(x1, x2),
    main = paste0(
      "Distribution normale : μ = ",
      round(mu(), 2),
      ", σ = ",
      round(sigma(), 2)
    ),
    cex.main = 1.5
  )

  points(
    c(x1, x2),
    c(0, 0),
    col = "red",
    pch = 19
  )
})

  output$CalcQuant <- renderUI({

  req(input$p1)

  p <- input$p1
  z <- qnorm(p)
  q <- qnorm(
    p,
    mean = mu(),
    sd = sigma()
  )

  withMathJax(
    helpText(
      h4(
        paste0(
          "$$Q(", round(p, 4), ")",
          " = \\mu + \\sigma\\Phi^{-1}(", round(p, 4), ")",
          " = ", round(mu(), 4),
          " + ", round(sigma(), 4),
          " \\times ", round(z, 4),
          " = \\color{red}{", round(q, 4), "}$$"
        )
      ),

      paste0(
        "La valeur sous laquelle se trouve ",
        round(100 * p, 2),
        " % de la distribution est ",
        round(q, 4),
        "."
      )
    )
  )
})

  output$NormQtlGrf <- renderPlot({

  req(input$p1)

  q <- qnorm(
    input$p1,
    mean = mu(),
    sd = sigma()
  )

  normTail(
    m = mu(),
    s = sigma(),
    L = q,
    main = paste0(
      "Distribution normale : μ = ",
      round(mu(), 2),
      ", σ = ",
      round(sigma(), 2)
    ),
    cex.main = 1.5
  )

  points(
    q,
    0,
    col = "red",
    pch = 19
  )
})
  
}

# Run the application
shinyApp(ui = ui, server = server)
