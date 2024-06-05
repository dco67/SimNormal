
library(shiny)
library(moments)
library(DT)
library(latex2exp)
library(kableExtra)
library(dplyr)

source("global.R")


ui <- fluidPage(
  withMathJax(),
  tags$div(HTML("<script type='text/x-mathjax-config' >
                MathJax.Hub.Config({
                tex2jax: {inlineMath: [['$','$'], ['\\(','\\)']]}
                });
                </script >
                ")),
  titlePanel("Distribution Normale"),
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
          min = 0,
          max = 100,
          step = 1,
          value = 0
        ),
        sliderInput("sigma",
          expression("\u03C3"),
          min = 0.1,
          max = 15,
          step = 0.1,
          value = 1
        )
      ),
      conditionalPanel(
        condition = "input.inputmode == 'box'",
        fluidPage(
          column(
            6,
            numericInput("mu2",
              expression("\u03BC"),
              value = 0
            )
          ),
          column(
            6,
            numericInput("sigma2",
              expression("\u03C3"),
              value = 1
            )
          )
        )
      ),
      p(),
      wellPanel(
        style = "background: lightblue",
        titlePanel(h3("Mode d'emploi")),
        strong(h4("Tableau de bord:")),
        helpText(h4(
          "Trois éléments se trouvent dans le tableau de bord: ", p(),
          "* La modalité d'entrée des informations: par glissière, ou par champs numérique; ", br(),
          "* La moyenne de la distribution; ", br(),
          "* l'écart-type de la distribution,", p(),
          "Par défaut, la moyenne est nulle et l'écart-type est égal à 1, définissant la distribution normale standard.", p(),
          strong(h4("Onglets:")),
          "On peut étudier la distribution normale, avec les paramètres définis ci-dessus, en manipulant ",
          "la variable aléatoire X (onglet ", strong("Variable X"), "), représentée par l'axe horizontal, ou en variant la proportion de l'aire sous ",
          "différentes régions de la courbe (onglet ", strong("Probabilité"), ". ", p(),
          "Dans chacun des cas, il est possible d'examiner la portion inférieure, la portion supérieure, ",
          "ou une zone comprise entre deux points, sous la courbe. ", p(),
          "Les probabilités résultantes d'une opération sont affichées dans le diagramme.", p(),
          "Sous l'onglet libellé ", strong("Simulation"), ", on peut généré (n) données suivant la ",
          "distribution spécifiée, obtenir les probabilités à partir de la distribution empirique, et ",
          "comparer les caractéristiques des distributions théorique et empirique.", p(),
          "Sous l'onglet ", strong("Tableau"), " on trouvera le tableau de la distribution normale standard, sous ",
          "sa forme cumulative et non-cumulative. ", p(),
          "Finalement, sous l'onglet ", strong("Calculateur"), " le calcul de l'aire sous la courbe normale est illustré ",
          "de manière numérique.", p(),
          "Cette application accompagne le contenu pertinent du manuel ", strong("Probabilités & Statistiques"), ": ", p(),
          tags$a(href = "http://biblio4haiti.ddns.net:8080/statistiques-descriptives.html#distributions-de-probabilit%C3%A9-variables-quantitatives-continues", "Distributions de probabilité: Variables quantitatives continues"), p(),
        ))
      ),
      wellPanel(
        style = "background: lightblue",
        fluidRow(
          shiny::column(
            4,
            a(h4("Par Daniel Coulombe, Ph.D.")),
            p("2022")
          ),
          shiny::column(
            4,
            tags$a(
              href = "https://isteah.org",
              tags$img(
                src = "ISTEAH_LOGO.png",
                title = "ISTEAH",
                width = "160",
                height = "140"
              )
            )
          )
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
              "et l'écart-type, noté $\\sigma$, reflétant sa dispersion. Une simple transformation linéaire impliquant ",
              "ces deux quantités permet de définir la distance séparant $x$ de $\\mu$ en terme de d'écart-type: ",
              "$$z=\\frac{x-\\mu}{\\sigma}$$",
              "Si $x$ est une variable normalement distribuée avec les paramètres $\\mu$ et $\\sigma$, alors la distribution ",
              "de $z$ est aussi normale, avec $\\mu_z=0$ et $\\sigma_z=1$: ",
              "$$X \\sim N(\\mu, \\sigma)\\quad \\Rightarrow \\quad z \\sim N(0, 1)$$",
              "Ce score (standardisé) est au coeur de la définition formelle de la ", strong("fonction de densité Normale"), ":",
              h4(
                "$$f(x) = \\frac{1}{\\sigma  \\sqrt{2\\pi }} e^{-\\frac{1}{2} \\left[ \\color{red}{\\frac{X-\\mu}{\\sigma} }\\right] ^2} \\quad , \\, \\forall \\quad -\\infty < x< \\infty$$"
              ),
              "En effet, elle détermine la forme de cloche, caractéristique de la distribution normale:"
            ),
            fluidRow(
              column(8,
                align = "center",
                plotOutput("basenorm", width = "100%")
              )
            ),
            helpText(
              "Le paramètre $\\mu$ détermine la position de la courbe sur l'axe horizontal, alors que le paramètre $\\sigma$ en ",
              "détermine l'étalement, sur cet axe.", p(),
              "On pourra démontrer que l'aire totale sous cette fonction est égale à:",
              "$$\\int_{-\\infty}^{\\infty}e^{-\\frac{1}{2}z^2}\\,dz = \\sqrt{2\\pi}$$", p(),
              "de sorte qu'en calculant ",
              "$$f(x) = \\frac{1}{\\sqrt{2\\pi }} e^{-\\frac{1}{2} z^2}$$ ",
              "on obtient une proportion de l'aire sous la courbe, ou une probabilité. ",
              "Ainsi, la probabilité que $z$ soit inférieur à 1.96, ou en d'autres termes, que $X$ soit situé à 1.96 $\\sigma$ au-dessus de $\\mu$, est:",
              "$$P(z<1.96)=\\int_{-\\infty}^{1.96}\\frac{1}{\\sqrt{2\\pi }}e^{-\\frac{1}{2}z^2} \\,dz = 0.975$$",
              "De manière générale, pour toute variable normalement distribuée, $X \\sim N(\\mu, \\sigma)$, l'aire comprise entre deux points, $a \\leq X \\leq b$ , est égale à:",
              "$$\\displaystyle CDF(a,b,\\mu,\\sigma) =  \\int_a^b \\frac{1}{ \\sigma \\sqrt{2 \\pi}} e^{\\left[-\\frac{{\\left(x - \\mu\\right)}^{2}}{2 \\, \\sigma^{2}}\\right]} dx  $$",
              "La fonction de densité cumulative, couvrant l'aire comprise entre $-\\infty$ et $x$, sous la courbe, s'obtient à l'aide ",
              "$$ \\Phi(x)={\\frac{1}{\\sqrt{2\\pi}}}\\int_{-\\infty}^{x}e^{-\\frac{1}{2} \\left[ \\frac{X-\\mu}{\\sigma} \\right] ^2}\\,dx $$", p(),
              
              "Pour une variable aléatoire $X$ suivant une loi normale $N(\\mu, \\sigma)$, la fonction quantile, ou inverse de la fonction cumulative, est définie par : ",
              "$$Q(p) = \\mu + \\sigma \\Phi_{(p)}^{-1}$$"), p(),

            "Cette distribution possède, en théorie, les propriétés suivantes:", p(),
            "$\\bullet $ Elle est symétrique autour de son centre", br(),
            "$\\bullet $ Elle est unimodale", br(),
            "$\\bullet $ La moyenne, le mode et la médiane coïncidents, conséquence de la symétrie", br(),
            "$\\bullet $ Elle est mésokurtique, les extrémités ayant une ‘lourdeur’ intermédiaire", br(),
            "$\\bullet $ Elle est asymptotique par rapport à l’axe définissant la variable concernée", br(),
            "$\\bullet $ Les points d'inflexion de la courbe se trouvent à $\\pm 1\\sigma$ de $\\mu$.", br(),
            "$\\bullet $ L’aire sous la courbe est égale à l’unité: 100% des observations se trouvent à l’intérieur des limites de la distribution.", p(),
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
          plotOutput("DatHist"),
          fluidRow(
            column(
              7,
              uiOutput("probbtw2")
            ),
            column(
              5,
              textOutput("calc32"),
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
            choices = c("Cumulative" = "cum", "Non Cumulative" = "ncum"),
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
                plotOutput("NormTblGrf",  width = 400, height = 300)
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




server <- function(input, output) {
  n <- reactive(input$n)
  mu <- reactive({
    ifelse(input$inputmode == "slider", input$mu, input$mu2)
  })
  sigma <- reactive({
    ifelse(input$inputmode == "slider", input$sigma, input$sigma2)
  })

  dat <- reactive(sort(rnorm(n(), mu(), sigma())))

  output$vxctrl <- renderUI({
    if (input$inputmode == "slider") {
      if (input$tail == "lower" || input$tail == "upper") {
        sliderInput("rng",
          "Quantile:",
          min = round(mu() - 4 * sigma(), 2),
          max = round(mu() + 4 * sigma(), 2),
          value = round(mu() - 1.96 * sigma(), 2),
          step = (mu() + 4 * sigma()) / 100,
          width = "100%"
        )
      } else {
        sliderInput("rng",
          "Quantile:",
          min = round(mu() - 4 * sigma(), 2),
          max = round(mu() + 4 * sigma(), 2),
          value = c(round(mu() - 1.96 * sigma(), 2), round(mu() + 1.96 * sigma(), 2)),
          step = (mu() + 4 * sigma()) / 100,
          width = "100%"
        )
      }
    } else {
      if (input$tail == "lower" || input$tail == "upper") {
        numericInput("rng",
          "Quantile:",
          min = round(mu() - 4 * sigma(), 2),
          max = round(mu() + 4 * sigma(), 2),
          value = round(mu() + 1.96 * sigma(), 2),
          step = (mu() + 4 * sigma()) / 100,
          width = "20%"
        )
      } else {
        fluidPage(
          column(
            4,
            numericInput("rngL",
              "Limite inférieure:",
              min = round(mu() - 4 * sigma(), 2),
              max = round(mu() + 4 * sigma(), 2),
              value = round(mu() - 1.96 * sigma(), 2),
              step = (mu() + 4 * sigma()) / 100,
              width = "40%"
            )
          ),
          column(4,
            offset = 4,
            numericInput("rngU",
              "Limite supérieure:",
              min = round(mu() - 4 * sigma(), 2),
              max = round(mu() + 4 * sigma(), 2),
              value = round(mu() + 1.96 * sigma(), 2),
              step = (mu() + 4 * sigma()) / 100,
              width = "40%"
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
        value = 0.10,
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
    #    if(is.null(input$rng) || is.null(input$rngL)){return(NULL)}

    if (input$tail == "upper") {
      pgnorm(input$rng, mean = mu(), sd = sigma(), tail = "upper")
    } else if (input$tail == "lower") {
      pgnorm(input$rng, mean = mu(), sd = sigma(), tail = "lower")
    } else {
      if (input$inputmode == "box") {
        pgnorm(c(input$rngL, input$rngU), mean = mu(), sd = sigma(), tail = "two")
      } else {
        pgnorm(c(input$rng[1], input$rng[2]), mean = mu(), sd = sigma(), tail = "two")
      }
    }
  })

  output$cumPlot <- renderPlot({
    xseq <- seq(mu() - 4 * sigma(), mu() + 4 * sigma(), (mu() + 4 * sigma()) / 500)
    cumulative <- pnorm(xseq, mu(), sigma())
    if (input$tail != "two" & input$inputmode == "slider") {
      rg <- input$rng
    } else if (input$tail != "two" & input$inputmode == "box") {
      rg <- input$rng
    }
    if (input$tail == "two" & input$inputmode == "slider") {
      rg <- input$rng
    } else if (input$tail == "two" & input$inputmode == "box") {
      rg <- c(input$rngL, input$rngU)
    }

    plot(xseq,
      cumulative,
      col = "darkorange",
      xlab = "Variable X",
      ylab = "Probabilité Cumulative",
      type = "l",
      lwd = 2,
      cex = 2,
      main = "Distribution Cumulative",
      cex.axis = 1.2,
      cex.main = 1.8,
      cex.lab = 1.5
    )
    segments(rg, 0,
      x1 = rg, y1 = pnorm(rg, mu(), sigma()),
      lty = 2,
      lwd = 2,
      col = "red"
    )
    segments(mu() - 4 * sigma(), pnorm(rg, mu(), sigma()),
      x1 = rg, y1 = pnorm(rg, mu(), sigma()),
      lty = 2,
      lwd = 2,
      col = "red"
    )
    points(rg,
      pnorm(rg, mu(), sigma()),
      type = "p",
      pch = 19,
      col = "darkgreen",
      cex = 1.5
    )

    if (input$tail != "two") {
      if (pnorm(rg, mu(), sigma()) < 0.8) {
        adjtxt <- c(0, -1)
      } else {
        adjtxt <- c(0, 2)
      }
      text(mu() - 4 * sigma(),
        pnorm(rg, mu(), sigma()),
        paste("P(X \u2264 ", rg, ") = ", round(pnorm(rg, mu(), sigma()), 4)),
        adj = adjtxt,
        cex = 1.2,
        col = "red"
      )
    } else {
      if (pnorm(rg[1], mu(), sigma()) < 0.8) {
        adjtxt <- c(0, -1)
      } else {
        adjtxt <- c(0, 2)
      }
      text(mu() - 4 * sigma(),
        pnorm(rg[1], mu(), sigma()),
        paste("P(", rg[1], "\u2264 X \u2264 ", input$rg[2], ") = ", round(pnorm(rg[1], mu(), sigma()), 4)),
        adj = adjtxt,
        cex = 1.2,
        col = "red"
      )

      if (pnorm(rg[2], mu(), sigma()) < 0.8) {
        adjtxt <- c(0, -1)
      } else {
        adjtxt <- c(0, 2)
      }
      text(mu() - 4 * sigma(),
        pnorm(rg[2], mu(), sigma()),
        paste("P(X \u2264 ", input$rng[2], ") = ", round(pnorm(rg[2], mu(), sigma()), 4)),
        adj = adjtxt,
        cex = 1.2,
        col = "red"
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
    pseq <- seq(from = 0.001, to = 0.999, by = 0.001)
    quant <- qnorm(pseq, mu(), sigma())
    rg <- input$rngp

    plot(pseq,
      quant,
      col = "darkorange",
      xlab = "Probabilité",
      ylab = "Variable X",
      type = "l",
      lwd = 2,
      cex = 2,
      main = "Fonction Quantile",
      cex.axis = 1.2,
      cex.main = 1.8,
      cex.lab = 1.5
    )
    points(rg,
      qnorm(rg, mu(), sigma()),
      type = "p",
      pch = 19,
      col = "darkgreen",
      cex = 1.5
    )
    segments(rg,
      qnorm(rg, mu(), sigma()),
      x1 = 0.001,
      y1 = qnorm(rg, mu(), sigma()),
      lty = 2,
      lwd = 2,
      col = "red"
    )
    segments(rg,
      qnorm(rg, mu(), sigma()),
      x1 = rg,
      y1 = qnorm(0.001, mu(), sigma()),
      lty = 2,
      lwd = 2,
      col = "red"
    )

    text(0.1,
      qnorm(rg, mu(), sigma()),
      paste("P", rg * 100, " = ", round(qnorm(rg, mu(), sigma()), 4)),
      adj = c(0.5, -1),
      cex = 1.2,
      col = "red"
    )
  })

  output$DatHist <- renderPlot({
    hist_breaks <- hist(dat(), breaks = 30)$breaks
    color_list <- rep("darkgrey", length(hist_breaks))
    color_list[hist_breaks < input$ll2[2] & hist_breaks > input$ll2[1]] <- "steelblue"

    hist(dat(),
      main = paste("Distribution de ", n(), "données aléatoires"),
      freq = FALSE,
      breaks = 30,
      xlab = "X",
      ylab = "Probabilité",
      col = color_list,
      cex.main = 1.5,
      cex.lab = 1.2
    )
    lines(density(dat()), col = "red", lwd = 2)
  })

  output$probbtw2 <- renderUI({
    sliderInput("ll2",
      label = h3("P( x \u2264 X \u2264 y )"),
      value = c(min(dat()), max(dat())),
      min = mu() - 4 * sigma(),
      max = mu() + 4 * sigma(),
      step = (mu() + 4 * sigma()) / 200,
      width = "100%"
    )
  })

  output$calc32 <- renderText({
    if (is.null(input$ll2)) {
      return()
    }
    txt <- matrix(c(
      paste(
        " = ",
        round(mean(dat() <= input$ll2[2]) - mean(dat() <= input$ll2[1]), 4),
        " (Empirique)  "
      ),
      paste(
        " / ",
        round(pnorm(input$ll2[2], mu(), sigma()) - pnorm(input$ll2[1], mu(), sigma()), 4),
        " (Théorique)"
      )
    ), nrow = 2)
    txt
  })


  output$DatStats <- renderDataTable({
    x <- dat()
    statidxn <- c(
      "Moyenne",
      "Variance",
      "Écart-Type",
      "Symétrie",
      "Voussure",
      "Mininum",
      "Q1",
      "Médiane",
      "Q3",
      "Maximum"
    )
    statidx <- c(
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
    param <- c(
      mu(),
      sigma()^2,
      sigma(),
      0,
      3.0,
      -Inf,
      qnorm(0.25, mu(), sigma()),
      mu(),
      qnorm(0.75, mu(), sigma()),
      Inf
    )
    res <- data.frame(statidxn, round(param, 4), round(statidx, 4))

    datatable(res,
      colnames = c("Indice descriptif", "Valeur Théorique", "Valeur Observée"),
      rownames = FALSE,
      class = "cell-border stripe",
      options = list(
        info = FALSE,
        paging = FALSE,
        searching = FALSE,
        autoWidth = TRUE,
        columnDefs = list(list(width = "30%", targets = "_all"))
      )
    )
  })

  output$basenorm <- renderPlot({
    z <- seq(-3, 3, by = 0.001)
    x <- exp(-.5 * z^2)
    yl <- expression(e^z^2 / 2)
    plot(z, x,
      type = "l",
      ylab = "",
      main = TeX(r"($f(x)=e^{-\frac{z^2}{2}}$)"),
      col = "darkgreen",
      lwd = 2,
      yaxt = "n",
      cex.lab = 1.5,
      cex.main = 1.5,
      cex.axis = 1.2,
      tck = 0.02
    )
    axis(2, labels = FALSE)
    title(
      ylab = TeX(r"($e^{-\frac{z^2}{2}}$)"),
      line = 1,
      cex.lab = 2
    )
  })

  output$NormTblLbl <- renderUI({
    withMathJax(
      helpText(
        h4(
          "$\\color{red}{P(0 \\leq X \\leq x)=\\displaystyle \\int_{0}^x \\frac{1}{\\sqrt{2 \\pi}}e^{\\frac{z^2}{2}} dz }$", p(),
        "Ce tableau affiche la probabilité qu'un score se trouve entre 0, la moyenne de la distribution, et ",
        "une valeur spécifique, standardisée.", p(),
        "Les scores Z incluant la première décimale occupent la première colonne du tableau. La ",
        "seconde décimale occupe la première rangée. La probabilité recherchée se trouve à la jonction ",
        "de la rangée et de la colonne correspondant au score Z cible."
      )
      )
    )
  })

  output$NormTblGrf <- renderPlot({
    withMathJax()
    u <- seq(-3, 3, by = .01)
    plot(u,
      dnorm(u),
      main = TeX(r'($X\sim N(0,1)$)'),
      type = "l",
      axes = FALSE,
      xlab = "",
      ylab = "",
      col = "white",
      cex.main = 2
    )
    width <- 200
    height <- 100
    axis(1)
    I <- which((u > 0 & u < 1.5))
    polygon(c(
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
    u <- seq(0, 3.09, by = 0.01)
    p <- pnorm(u) - 0.5
    m <- round(matrix(p, ncol = 10, byrow = TRUE), 4)
    m <- as.data.frame(cbind(seq(0, 3.09, by = 0.1), m))
    colnames(m) <- c("Z", as.character((0:9) / 10))

    datatable(m,
      rownames = FALSE,
      caption = "Distribution Normale non-cumulative",
      class = "cell-border stripe",
      options = list(
        info = FALSE,
        paging = TRUE,
        searching = FALSE,
        autoWidth = TRUE,
        columnDefs = list(list(width = "40%", targets = "_all"))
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
        "$\\color{red}{P(-\\infty \\leq X)=\\displaystyle \\int_{-\\infty}^x \\frac{1}{\\sqrt{2 \\pi}}e^{\\frac{z^2}{2}} dz }$", p(),
        "Ce tableau affiche le rang centile, ou la probabilité qu'un score soit inférieur à une valeur spécifique, standardisée.", p(),
        "Les scores Z incluant la première décimale occupent la première colonne du tableau. La ",
        "seconde décimale occupe la première rangée. La probabilité recherchée se trouve à la jonction ",
        "de la rangée et de la colonne correspondant au score Z cible."
      )
    )
    )
  })

  output$NormTblGrf2 <- renderPlot({
    withMathJax()
    u <- seq(-3, 3, by = .01)
    plot(u,
      dnorm(u),
      main = TeX(r'($X \sim N(0,1)$)'),
      type = "l",
      axes = FALSE,
      xlab = "",
      ylab = "",
      col = "white",
      cex.main = 2
    )
    width <- 200
    height <- 100
    axis(1)
    I <- which((u < 1.5))
    polygon(c(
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
    u <- seq(-3.0, 3.09, by = 0.01)
    p <- pnorm(u)
    m <- round(matrix(p, ncol = 10, byrow = TRUE), 4)
    m <- as.data.frame(cbind(round(seq(-3, 3.09, by = 0.1), 1), m))
    colnames(m) <- c("Z", as.character((0:9) / 10))

    datatable(m,
      rownames = FALSE,
      caption = "Distribution Normale non-cumulative",
      class = "cell-border stripe",
      options = list(
        info = FALSE,
        paging = TRUE,
        searching = FALSE,
        autoWidth = TRUE,
        columnDefs = list(list(width = "40%", targets = "_all"))
      )
    ) %>%
      formatStyle(
        "Z",
        backgroundColor = "lightblue"
      )
  })
  
  output$calc <- renderUI({

      fluidPage(
      fluidRow(
        h4("Calcul de la probabilité que X soit..."),
        column(
          3,
          numericInput("x1",
                       h4("entre:"),
                       value = mu(),
                       min = -1e1000,
                       max = 1e1000,
                       step = (mu() + 3 * sigma()) / 100,
                       width = "125px"
          )
        ),
        column(
          3,
          numericInput("x2",
                       h4("et:"),
                       value = mu() + 1.645 * sigma(),
                       min = -1e1000,
                       max = 1e1000,
                       step = (mu() + 3 * sigma()) / 100,
                       width = "125px"
          )
        )
        ),
      
      fluidRow(
        column(
          6,
               plotOutput(("NormClcGrf"), width=500, height=400)
      )
      ),
      
      fluidRow(
        column(
          12,
          tags$div(
            style = "margin-left: -75px", offset = 0,
            uiOutput("CalcProb")
        )
      ),
      p()
      ),

      p("_________________________________________________________________________________"),
      
      fluidRow(
        h4("Calcul d'un quantile:"),
        column(
          5, align = "left",
          numericInput("p1",
                       "Proportion sous X:",
                       value = .95,
                       min = 0,
                       max = 1,
                       step = 0.01,
                       width = "125px"
          )
        )
        ),
      
      fluidRow(
        column(12,
        plotOutput(("NormQtlGrf"), width=500, height=400),
        )
      ),
      
      fluidRow(
          column(
            8,
              uiOutput("CalcQuant")
            )
          
        )
        
      )
  })

  output$CalcProb <- renderUI({
    x1 <- input$x1
    x2 <- input$x2
    if (x1 > x2) {
      x0 <- x1
      x1 <- x2
      x2 <- x0
    }
    low <- ifelse(min(x1, x2) < mu() - 5 * sigma(), "\u221E", as.character(x1))
    hi <- ifelse(max(x1, x2) > mu() + 5 * sigma(), "\u221E", as.character(x2))
    p <- round(pnorm(x2, mu(), sigma()) - pnorm(x1, mu(), sigma()), 6)
    helpText(
      withMathJax(
        h4(
        paste("$$P(", low, " \u2264 X \u2264", hi, 
              ") = \\displaystyle \\int_{", low, "}^{", hi, 
              "} \\frac{1}{(", sigma(), 
              ")\\sqrt{2 \\pi}}",
              "e^{\\left[-0.5 \\left( \\frac{x -", 
              mu(), "}{", sigma(), "}\\right)^2 \\right]}",
              "dx = \\color{red}{", p, "}$$")
        )
      )
    )
  })
  
  output$NormClcGrf <- renderPlot({
    withMathJax()
    u <- seq(-3 * sigma() + mu(), 3 * sigma() + mu(), by = .01 * sigma() + mu())
    txtmain <- paste("X \u223C N(", mu(), ",", sigma(), ")")
    
    normTail(
      m = mu(),
      s = sigma(),
      M = c(input$x1, input$x2),
      main = paste("X \u223C N(", mu(), ",", sigma(),")"),
      cex.main=1.5
    )
    points(c(input$x1, input$x2), c(0, 0), col = "red", pch = 19)
  })
  
  output$CalcQuant <- renderUI({
    p1 <- input$p1
    q <- round(qnorm(input$p1, mu(), sigma()), 6)
    helpText(
      withMathJax(
        helpText(
        h4(
          paste("$X = P_{", 100 * input$p1, "} = ", input$mu, " + ", input$sigma, " \\times \\Phi_{", input$p1, "}^{-1} =  ", input$mu, " + ", input$sigma, " \\times ", round(qnorm(input$p1), 3), " = \\color{red}{", q, "} $"), p(),
          paste("Le score sous lequel se trouve ", 
                input$p1 * 100, 
                "% de la distribution $($soit le $", 
                input$p1 * 100, 
                "^{ième}$ percentile$)$ est égal à ", q, ".")
        )
      )
      )
    )
    
  })
  
  output$NormQtlGrf <- renderPlot({
    
    withMathJax()
    u <- seq(-3 * sigma() + mu(), 3 * sigma() + mu(), by = .01 * sigma() + mu())
    txtmain <- paste("X \u223C N(", mu(), ",", sigma(), ")")
    
    normTail(
      m = mu(),
      s = sigma(),
      L = qnorm(input$p1, mu(), sigma()),
      main = paste("X \u223C N(", mu(), ",", sigma(), ")"),
      cex.main=1.5
    )
    points(qnorm(input$p1, mu(), sigma()), 0, col = "red", pch = 19)
  })
}

# Run the application
shinyApp(ui = ui, server = server)
