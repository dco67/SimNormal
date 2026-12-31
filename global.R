# Virgule décimale dans les graphiques, sans toucher aux curseurs de Shiny
# (sliderInput formate ses valeurs avec format(), qui suit l'option OutDec).
renderPlot <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  expr <- bquote({
    .op <- options(OutDec = ","); on.exit(options(.op), add = TRUE)
    .p <- .(expr)
    if (inherits(.p, c("ggplot", "grob", "gtable", "recordedplot"))) print(.p)
    invisible(NULL)
  })
  shiny::renderPlot(expr, ..., env = env, quoted = TRUE)
}
PlotNormal <- function(lb, ub,
                       mean = 0, sd = 1,
                       limits = c(mean - 3 * sd, mean + 3 * sd),
                       type = "lower_upper_bounds") {
  if (type == "lower_upper_bounds") {
    # X axis
    x <- seq(limits[1],
      limits[2],
      length.out = 100
    )
    # Define the lower and upper bound
    xmin <- max(lb, limits[1])
    xmax <- min(ub, limits[2])
    # Define the lower tail area x axis
    areax1 <- seq(limits[1],
      xmin,
      length.out = 100
    )
    # Define the upper tail area x axis
    areax2 <- seq(limits[2], xmax, length.out = 100)
    # Calculate densities for the areas
    area1 <- data.frame(
      x = areax1,
      ymin = 0,
      ymax = dnorm(areax1, mean, sd)
    )
    area2 <- data.frame(
      x = areax2,
      ymin = 0,
      ymax = dnorm(areax2, mean, sd)
    )
    return(ggplot()
    # Normal pdf representation
    +
      geom_line(
        data.frame(
          x = x,
          y = dnorm(x, mean, sd)
        ),
        mapping = aes(x = x, y = y)
      )
      # Lower tail area
      +
      geom_ribbon(
        data = area1,
        mapping = aes(
          x = x,
          ymin =
            ymin,
          ymax =
            ymax
        ),
        fill = "dodgerblue", alpha = 0.4
      )
      # Upper tail area
      +
      geom_ribbon(
        data = area2,
        mapping = aes(
          x = x,
          ymin = ymin,
          ymax = ymax
        ),
        fill = "dodgerblue", alpha = 0.4
      )
      # X axis
      +
      scale_x_continuous(limits = limits)
      +
      labs(y = "Density", x = "z-score") +
      theme_bw())
  }
  # The same than before, but now
  # only matters the lower tail
  else if (type == "lower_bound") {
    x <- seq(limits[1],
      limits[2],
      length.out = 100
    )
    xmin <- max(lb, limits[1])
    xmax <- min(ub, limits[2])
    areax1 <- seq(limits[1],
      xmin,
      length.out = 100
    )
    areax2 <- seq(limits[2],
      xmax,
      length.out = 100
    )
    area1 <- data.frame(
      x = areax1,
      ymin = 0,
      ymax = dnorm(areax1, mean, sd)
    )
    area2 <- data.frame(
      x = areax2,
      ymin = 0,
      ymax = dnorm(areax2, mean, sd)
    )
    return(ggplot()
    +
      geom_line(
        data.frame(
          x = x,
          y = dnorm(x, mean, sd)
        ),
        mapping = aes(
          x = x,
          y = y
        )
      )
      +
      geom_ribbon(
        data = area1,
        mapping = aes(
          x = x,
          ymin = ymin,
          ymax = ymax
        ),
        fill = "dodgerblue", alpha = 0.4
      )
      +
      scale_x_continuous(limits = limits)
      +
      labs(y = "Density", x = "z-score") +
      theme_bw())
  }
  # Only matters the upper tail
  else if (type == "upper_bound") {
    x <- seq(limits[1],
      limits[2],
      length.out = 100
    )
    xmin <- max(lb, limits[1])
    xmax <- min(ub, limits[2])
    areax1 <- seq(limits[1],
      xmin,
      length.out = 100
    )
    areax2 <- seq(limits[2],
      xmax,
      length.out = 100
    )
    area1 <- data.frame(
      x = areax1,
      ymin = 0,
      ymax = dnorm(areax1, mean, sd)
    )
    area2 <- data.frame(
      x = areax2,
      ymin = 0,
      ymax = dnorm(areax2, mean, sd)
    )
    return(ggplot()
    +
      geom_line(
        data.frame(
          x = x,
          y = dnorm(x, mean, sd)
        ),
        mapping = aes(
          x = x,
          y = y
        )
      )
      +
      geom_ribbon(
        data = area2,
        mapping = aes(
          x = x,
          ymin = ymin,
          ymax = ymax
        ),
        fill = "dodgerblue", alpha = 0.4
      )
      +
      scale_x_continuous(limits = limits)
      +
      labs(y = "Density", x = "z-score") +
      theme_bw())
  }
  # Shade the inner zone between the bounds
  else if (type == "inner") {
    # X axis
    x <- seq(limits[1],
      limits[2],
      length.out = 100
    )
    # Define the lower and upper bound
    xmin <- lb
    xmax <- ub
    # Define the area to be shaded
    areax <- seq(xmin,
      xmax,
      length.out = 100
    )
    # Calculate densities for the areas
    area <- data.frame(
      x = areax,
      ymin = 0,
      ymax = dnorm(areax, mean, sd)
    )
    return(ggplot()
    # Normal pdf representation
    +
      geom_line(
        data.frame(
          x = x,
          y = dnorm(x, mean, sd)
        ),
        mapping = aes(x = x, y = y)
      )

      # Area
      +
      geom_ribbon(
        data = area,
        mapping = aes(
          x = x,
          ymin = ymin,
          ymax = ymax
        ),
        fill = "dodgerblue", alpha = 0.4
      )
      # X axis
      +
      scale_x_continuous(limits = limits)
      +
      labs(y = "Density", x = "z-score") +
      theme_bw())
  }
}

normTail <-
  function(m = 0, s = 1, L = NULL, U = NULL, M = NULL, df = 1000, curveColor = 1, border = 1, col = "#569BBD", xlim = NULL, main = NULL, ylim = NULL, xlab = "", ylab = "", digits = 2, axes = 1, detail = 999, xLab = c("number", "symbol"), cex.axis = 1, xAxisIncr = 1, ...) {
    if (is.null(xlim)[1]) {
      xlim <- m + c(-1, 1) * 3.5 * s
    }
    temp <- diff(range(xlim))
    x <- seq(xlim[1] - temp / 4, xlim[2] + temp / 4, length.out = detail)
    y <- dt((x - m) / s, df) / s
    if (is.null(ylim)[1]) {
      ylim <- range(c(0, y))
    }
    plot(x, y, type = "l", xlim = xlim, ylim = ylim, main = main, xlab = xlab, ylab = ylab, axes = FALSE, col = curveColor, ...)
    if (!is.null(L[1])) {
      these <- (x <= L)
      X <- c(x[these][1], x[these], rev(x[these])[1])
      Y <- c(0, y[these], 0)
      polygon(X, Y, border = border, col = col)
    }
    if (!is.null(U[1])) {
      these <- (x >= U)
      X <- c(x[these][1], x[these], rev(x[these])[1])
      Y <- c(0, y[these], 0)
      polygon(X, Y, border = border, col = col)
    }
    if (all(!is.null(M[1:2]))) {
      these <- (x >= M[1] & x <= M[2])
      X <- c(x[these][1], x[these], rev(x[these])[1])
      Y <- c(0, y[these], 0)
      polygon(X, Y, border = border, col = col)
    }

    if (axes == 1 || axes > 2) {
      if (xLab[1] == "symbol") {
        xAt <- m + (-3:3) * s
        xLab <- expression(
          mu - 3 * sigma, mu - 2 * sigma,
          mu - sigma, mu, mu + sigma,
          mu + 2 * sigma, mu + 3 * sigma
        )
      } else if (xLab[1] != "number") {
        stop('Argument "xLab" not recognized.\n')
      } else {
        temp <- seq(xAxisIncr, max(abs(xlim - m)) / s, xAxisIncr) * s
        xAt <- m + c(-temp, 0, temp)
        xLab <- round(xAt, digits = digits)
      }
    }
    if (axes > 2) {
      axis(1, at = xAt, labels = xLab, cex.axis = cex.axis)
      buildAxis(2, c(y, 0), n = 3, nMax = 3, cex.axis = cex.axis)
    } else if (axes > 1) {
      buildAxis(2, c(y, 0), n = 3, nMax = 3, cex.axis = cex.axis)
    } else if (axes > 0) {
      axis(1, at = xAt, labels = xLab, cex.axis = cex.axis)
    }

    abline(h = 0)
  }


#' Graphical display for a Standard Normal distribution, given a specified
#' quantile ("Z") value
#'
#' A function to draw a Standard Normal distribution and shade a region defined
#' by the quantile argument
#'
#'
#' @param quantile The quantile value ("Z" value) to be evaluated.  Note that
#' quantile should be positive if a two-tailed result is requested.
#' @param tail Area(s) to be shaded on the graph.  If \code{"upper"}, the
#' function returns a graph with the upper tail area shaded and the upper tail
#' probability displayed.  If \code{"lower"}, the function returns a graph with
#' the lower tail area shaded and the lower tail probability displayed.  If
#' \code{"two"} the function returns a graph with both tails shaded and a
#' summed two-tailed probability displayed.
#'
#' @section Warning: Specifying extremely high or low quantiles may not yield
#' visible shaded areas if the regions are beyond the limits of the X axis
#' scale of the graph. \cr In addition, probabilities are rounded to five
#' decimal places and will display as zero if below .000005.  Use the
#' \code{pnorm} function in this case.
#'
#' @author Bruce Dudek <bruce.dudek@@albany.edu>
#'
#' @examples
#' # shows upper tail by default
#' pgnormz(1.2)
#' pgnormz(1.0, tail = "upper")
#' pgnormz(-1.64, tail = "lower")
#' pgnormz(2.0, tail = "lower")
#' pgnormz(1.96, tail = "upper")
#'
#' @export pgnormz
pgnormz <-
  function(quantile, tail = "upper") {
    mean <- 0
    sd <- 1
    xmin <- -4
    xmax <- 4
    x <- seq(xmin, xmax, length = 5000) * sd + mean
    hx <- dnorm(x, mean, sd)

    if (tail == "two") {
      lb <- -quantile
      ub <- quantile
      cvupper <- round(ub, 5)
      cvlower <- round(lb, 5)
      plot(x, hx,
        type = "n", xlab = "Z Values", ylab = "Density",
        main = "Standard Normal Distribution", axes = T
      )
      #   main = paste("Normal Distribution with mu=",mean,", sigma=",sd ))

      i <- x <= lb
      j <- x >= ub
      lines(x, hx)
      abline(h = 0)
      abline(v = mean)
      abline(v = lb, col = "red")
      abline(v = ub, col = "red")
      polygon(c(xmin, x[i], lb), c(0, hx[i], 0), col = "steelblue1")
      polygon(c(ub, x[j], xmax), c(0, hx[j], 0), col = "steelblue1")

      area <- pnorm(ub, mean, sd) - pnorm(lb, mean, sd)
      prob <- round(1 - area, 5)
      result <- paste(
        "P(", cvupper, "<= Z or  Z <=", cvlower, ") =",
        prob
      )
      mtext(result, 3)
    } else if (tail == "upper") {
      ub <- quantile
      cvupper <- round(ub, 5)
      plot(x, hx,
        type = "n", xlab = "Z Values", ylab = "Density",
        main = "Standard Normal Distribution", axes = T
      )
      #  main = paste("Normal Distribution with mu=",mean,", sigma=",sd ))
      j <- x >= ub
      lines(x, hx)
      abline(h = 0)
      abline(v = mean)
      abline(v = ub, col = "red")
      polygon(c(ub, x[j], xmax), c(0, hx[j], 0), col = "steelblue1")
      prob <- round(pnorm(quantile, lower.tail = F), 5)
      result <- paste(
        "P(Z >=", cvupper, ") =",
        prob
      )
      mtext(result, 3)
    } else if (tail == "lower") {
      lb <- quantile
      cvlower <- round(lb, 5)
      plot(x, hx,
        type = "n", xlab = "Z Values", ylab = "Density",
        main = "Standard Normal Distribution", axes = T
      )
      #  main = paste("Normal Distribution with mu=",mean,", sigma=",sd ))
      i <- x <= lb
      lines(x, hx)
      abline(h = 0)
      abline(v = mean)
      abline(v = lb, col = "red")
      polygon(c(xmin, x[i], lb), c(0, hx[i], 0), col = "steelblue1")
      prob <- round(pnorm(quantile, lower.tail = T), 5)
      result <- paste(
        "P(Z <=", cvlower, ") =",
        prob
      )
      mtext(result, 3)
    }
  }

#' Graphical display for a normal distribution, given a specified quantile
#'
#' A function to draw a normal distribution and shade a region defined by the
#' quantile
#'
#' \code{pgnorm}, \code{pgnormz}, \code{qgnormz}, and \code{gnorm} will display
#' two-tailed shaded regions for normal distributions (and std normal)
#'
#' @param quantile The quantile value (RV value) to be evaluated.  Note that
#' quantile should be positive if a two-tailed result is requested.
#' @param mean Arithmetic Mean of the Distribution
#' @param sd Standard Deviation of the Distribution
#' @param tail Area(s) to be shaded on the graph.  If \code{"upper"}, the
#' function returns a graph with the upper tail area shaded and the upper tail
#' probability displayed.  If \code{"lower"}, the function returns a graph with
#' the lower tail area shaded and the lower tail probability displayed.  This
#' function will not display two-tailed shaded regions.
#'
#' @section Warning: Specifying extremely high or low quantiles may not yield
#' visible shaded areas if the regions are beyond the limits of the X axis
#' scale of the graph. \cr In addition, probabilities are rounded to five
#' decimal places and will display as zero if below .000005.  Use the
#' \code{pnorm} function in this case.
#'
#' @author Bruce Dudek <bruce.dudek@@albany.edu>
#'
#' @examples
#' # shows upper tail by default
#' pgnorm(2500, mean = 2000, sd = 400)
#' pgnorm(115, mean = 100, sd = 15, tail = "upper")
#' # note that 75.25 is 1.65 sd below the mean)
#' pgnorm(75.25, mean = 100, sd = 15, tail = "lower")
#' pgnorm(130, mean = 100, sd = 15, tail = "lower")
#' # note that pgnormz also yields the std normal without
#' # mean and sd arguments required
#' pgnorm(1.96, mean = 0, sd = 1, tail = "upper")
#'
#' @export pgnorm
pgnorm <-
  function(quantile, mean = 0, sd = 1, tail = "upper") {
    xmin <- -4
    xmax <- 4
    x <- seq(xmin, xmax, length = 5000) * sd + mean
    hx <- dnorm(x, mean, sd)

    if (length(quantile) == 2) {
      quantile2 <- quantile[2]
      quantile <- quantile[1]
    }

    if (tail == "upper") {
      ub <- quantile
      prob <- round(pnorm(quantile, mean, sd, lower.tail = F), 5)
      cvupper <- round(ub, 5)
      plot(x, hx,
        type = "n",
        xlab = "Variable X",
        ylab = "Densité",
        main = paste("Distribution Normale, avec \u03BC =", mean, ", \u03C3 =", sd),
        cex.main = 1.8,
        cex.lab = 1.5,
        cex.axis = 1.2,
        axes = TRUE
      )
      j <- x >= ub
      lines(x, hx)
      abline(h = 0)
      abline(v = mean, lwd = 2, lty = 2, col = "darkgreen")
      abline(v = ub, col = "red")
      polygon(c(ub, x[j], xmax), c(0, hx[j], 0), col = "steelblue1")

      result <- paste("P(X \u2265", cvupper, ") =", round(prob, 4))
      # mtext(result, 3, cex = 1.4, col = "red")
      legend("topright", legend = result, cex = 1.7, text.col = "red")
    } else if (tail == "lower") {
      lb <- quantile
      cvlower <- round(lb, 5)
      prob <- round(pnorm(quantile, mean, sd, lower.tail = T), 5)
      plot(x, hx,
        type = "n",
        xlab = "Variable X",
        ylab = "Densité",
        main = paste("Distribution Normale, avec \u03BC =", mean, ", \u03C3 =", sd),
        cex.main = 1.8,
        cex.lab = 1.5,
        cex.axis = 1.2,
        axes = T
      )
      i <- x <= lb
      lines(x, hx)
      abline(h = 0)
      abline(v = mean, lwd = 2, lty = 2, col = "darkgreen")
      abline(v = lb, col = "red")
      polygon(c(xmin, x[i], lb), c(0, hx[i], 0), col = "steelblue1")

      result <- paste("P(X \u2264", cvlower, ") =", round(prob, 4))
      # mtext(result, 3, cex = 1.4, col = "red")
      legend("topleft", legend = result, cex = 1.5, text.col = "red")
    } else if (tail == "two") {
      lb <- quantile
      ub <- quantile2
      cvlower <- round(lb, 5)
      cvupper <- round(ub, 5)
      prob <- round(pnorm(quantile2, mean, sd, lower.tail = T) - pnorm(quantile, mean, sd, lower.tail = T), 5)
      plot(x, hx,
        type = "n",
        xlab = "Variable X",
        ylab = "Densité",
        main = paste("Distribution Normale, avec \u03BC =", mean, ", \u03C3 =", sd),
        cex.main = 1.8,
        cex.lab = 1.5,
        cex.axis = 1.2,
        axes = T
      )
      i <- x <= lb
      j <- x >= ub
      lines(x, hx)
      abline(h = 0)
      abline(v = mean, lwd = 2, lty = 2, col = "darkgreen")
      abline(v = c(lb, ub), col = "red")
      # polygon(c(xmin,x[i],lb), c(0,hx[i],0), col="steelblue1")
      # polygon(c(ub,x[j],xmax), c(0,hx[j],0), col="steelblue1")
      polygon(c(lb, x[x > lb & x < ub], ub), c(0, hx[x > lb & x < ub], 0), col = "steelblue1")

      result <- paste("P(", cvlower, "\u2264 X \u2264", cvupper, ") =", round(prob, 4))
      # mtext(result, 3, cex = 1.4, col = "red")
      legend("topleft", legend = result, cex = 1.2, text.col = "red")
    }
  }

#' Graphical display for a normal distribution, given a specified tail
#' probability
#'
#' A function to draw a normal distribution and shade the region(s) defined by
#' the probability argument
#'
#'
#' @param prob The tail probability value to define the region to be shaded on
#' the graph and the corresponding quantile to be displayed.  note that if
#' \code{tail="two"}, this probability is halved for display in each tail.
#' @param mean \code{mean} is the Distribution Mean
#' @param sd \code{sd} is the Distribution Standard Deviation
#' @param tail Area(s) to be shaded on the graph.  If \code{"upper"}, the
#' function returns a graph with the upper tail area shaded and the upper tail
#' probability displayed.  If \code{"lower"}, the function returns a graph with
#' the lower tail area shaded and the lower tail probability displayed.  If
#' \code{"two"} the function returns a graph with both tails shaded and the
#' specified probability is halved between these two tails. tail=\code{"upper"}
#' is the default.
#'
#' @note This function can be very helpful in instructional situations and can
#' replace the "t table" from textbooks.
#'
#' @section Warning: Specifying extremely high or low probabilities may not
#' yield visible shaded areas if the regions are beyond the limits of the X
#' axis scale of the graph.
#'
#' @author Bruce Dudek <bruce.dudek@@albany.edu>
#'
#' @examples
#'
#' qgnorm(.35, mean = 2000, sd = 400) # shows upper tail by default
#' qgnorm(.16, mean = 100, sd = 15, tail = "upper")
#' qgnorm(.16, mean = 100, sd = 15, tail = "lower")
#' qgnorm(.975, mean = 100, sd = 15, tail = "lower")
#' qgnorm(.025, mean = 0, sd = 1, tail = "upper")
#' # note that pgnormz also yields the std normal
#' # without mean and sd arguments required#'
#' @export qgnorm
qgnorm <-
  function(prob, mean = 0, sd = 1, tail = "upper") {
    xmin <- -4
    xmax <- 4
    x <- seq(xmin, xmax, length = 5000) * sd + mean
    hx <- dnorm(x, mean, sd)

    # if(length(prob) != 2 & tail == "two"){stop("Requires 2 values...")}

    if (tail == "two") {
      lb <- qnorm(prob / 2, mean, sd, lower.tail = TRUE)
      ub <- qnorm(prob / 2, mean, sd, lower.tail = FALSE)
      cvupper <- round(ub, 5)
      cvlower <- round(lb, 5)
      plot(x, hx,
        type = "n",
        xlab = "Variable X",
        ylab = "Densité",
        main = paste("Distribution Normale, avec \u03BC =", mean, ", \u03C3 =", sd),
        cex.main = 1.8,
        cex.lab = 1.5,
        cex.axis = 1.2,
        axes = TRUE
      )

      i <- x <= lb
      j <- x >= ub
      lines(x, hx)
      abline(h = 0)
      abline(v = mean)
      abline(v = ub, col = "red")
      abline(v = lb, col = "red")
      polygon(c(xmin, x[i], lb), c(0, hx[i], 0), col = "steelblue1")
      polygon(c(ub, x[j], xmax), c(0, hx[j], 0), col = "steelblue1")
      # polygon(c(lb, x[x>lb & x<ub], ub), c(0, hx[x>lb & x<ub], 0), col="steelblue1")

      result <- paste0("P(X \u2264 ", round(cvlower, 4), " ou X \u2265 ", round(cvupper, 4), ") = ", round(prob, 4))
      legend("topright", legend = result, cex = 1.2, text.col = "red")
    } else if (tail == "upper") {
      ub <- qnorm(prob, mean, sd, lower.tail = F)
      cvupper <- round(ub, 5)
      plot(x, hx,
        type = "n",
        xlab = "Variable X",
        ylab = "Densité",
        main = paste("Distribution Normale, avec \u03BC =", mean, ", \u03C3 =", sd),
        cex.main = 1.8,
        cex.lab = 1.5,
        cex.axis = 1.2,
        axes = TRUE
      )
      j <- x >= ub
      lines(x, hx)
      abline(h = 0)
      abline(v = mean)
      abline(v = ub, col = "red")
      polygon(c(ub, x[j], xmax), c(0, hx[j], 0), col = "steelblue1")

      result <- paste(
        "P(X \u2265", round(cvupper, 4), ") =",
        prob
      )
      legend("topright", legend = result, cex = 1.7, text.col = "red")
    } else if (tail == "lower") {
      lb <- qnorm(prob, mean, sd, lower.tail = T)
      cvlower <- round(lb, 5)
      plot(x, hx,
        type = "n", xlab = "Variable X", ylab = "Densité",
        main = paste("Distribution Normale, avec \u03BC =", mean, ", \u03C3 =", sd),
        cex.main = 1.8,
        cex.lab = 1.5,
        cex.axis = 1.2,
        axes = T
      )
      i <- x <= lb
      lines(x, hx)
      abline(h = 0)
      abline(v = mean)
      abline(v = lb, col = "red")
      polygon(c(xmin, x[i], lb), c(0, hx[i], 0), col = "skyblue1")

      result <- paste(
        "P(X \u2264", round(cvlower, 4), ") =",
        prob
      )
      legend("topright", legend = result, cex = 1.7, text.col = "red")
    }
  }


#' Graphical display for a Standard Normal distribution, given a specified tail
#' probability
#'
#' A function to draw a Standard Normal distribution and shade the region(s)
#' defined by the probability argument
#'
#'
#' @param prob \code{prob} is the tail probability value to define the region
#' to be shaded on the graph and the corresponding quantile to be displayed.
#' note that if \code{tail="two"}, this probability is halved for display in
#' each tail.
#' @param tail Area(s) to be shaded on the graph.  If \code{"upper"}, the
#' function returns a graph with the upper tail area shaded and the upper tail
#' probability displayed.  If \code{"lower"}, the function returns a graph with
#' the lower tail area shaded and the lower tail probability displayed.  If
#' \code{"two"} the function returns a graph with both tails shaded and the
#' specified probability is halved between these two tails. tail=\code{"upper"}
#' is the default.
#'
#' @note This function can be very helpful in instructional situations and can
#' replace the "Z table" from textbooks.
#'
#' @section Warning: Specifying extremely high or low probabilities may not
#' yield visible shaded areas if the regions are beyond the limits of the X
#' axis scale of the graph.
#'
#' @author Bruce Dudek <bruce.dudek@@albany.edu>
#'
#' @examples
#'
#' qgnormz(.35) # shows upper tail by default
#' qgnormz(.16, tail = "upper")
#' qgnormz(.16, tail = "lower")
#' qgnormz(.975, tail = "lower")
#' qgnormz(.025, tail = "upper")
#'
#' @export qgnormz
qgnormz <-
  function(prob, tail = "upper") {
    mean <- 0
    sd <- 1
    xmin <- -4
    xmax <- 4
    x <- seq(xmin, xmax, length = 5000) * sd + mean
    hx <- dnorm(x, mean, sd)

    if (tail == "two") {
      if (tail == "two") {
        lb <- qnorm(prob / 2, mean, sd, lower.tail = TRUE)
        ub <- qnorm(prob / 2, mean, sd, lower.tail = FALSE)

        cvlower <- round(lb, 5)
        cvupper <- round(ub, 5)

        plot(
          x, hx,
          type = "n",
          xlab = "Variable X",
          ylab = "Densité",
          main = paste(
            "Distribution Normale, avec μ =", mean,
            ", σ =", sd
          ),
          cex.main = 1.8,
          cex.lab = 1.5,
          cex.axis = 1.2,
          axes = TRUE
        )

        i <- x <= lb
        j <- x >= ub

        lines(x, hx)
        abline(h = 0)
        abline(v = mean)
        abline(v = lb, col = "red")
        abline(v = ub, col = "red")

        polygon(
          c(xmin, x[i], lb),
          c(0, hx[i], 0),
          col = "steelblue1"
        )

        polygon(
          c(ub, x[j], xmax),
          c(0, hx[j], 0),
          col = "steelblue1"
        )

        result <- paste0(
          "P(X ≤ ", round(cvlower, 4),
          " ou X ≥ ", round(cvupper, 4),
          ") = ", round(prob, 4)
        )

        legend(
          "topright",
          legend = result,
          cex = 1.5,
          text.col = "red"
        )
      } else if (tail == "upper") {
        ub <- qnorm(prob, mean, sd, lower.tail = F)
        cvupper <- round(ub, 5)
        plot(x, hx,
          type = "n", xlab = "Z Values", ylab = "Density",
          main = "Standard Normal Distribution", axes = T
        )
        #  main = paste("Normal Distribution with mu=",mean,", sigma=",sd ))
        j <- x >= ub
        lines(x, hx)
        abline(h = 0)
        abline(v = mean)
        abline(v = ub, col = "red")
        polygon(c(ub, x[j], xmax), c(0, hx[j], 0), col = "steelblue1")

        result <- paste(
          "P(Z >=", cvupper, ") =",
          prob
        )
        mtext(result, 3)
      } else if (tail == "lower") {
        lb <- qnorm(prob, mean, sd, lower.tail = T)
        cvlower <- round(lb, 5)
        plot(x, hx,
          type = "n", xlab = "Z Values", ylab = "Density",
          main = "Standard Normal Distribution", axes = T
        )
        #  main = paste("Normal Distribution with mu=",mean,", sigma=",sd ))
        i <- x <= lb
        lines(x, hx)
        abline(h = 0)
        abline(v = mean)
        abline(v = lb, col = "red")
        polygon(c(xmin, x[i], lb), c(0, hx[i], 0), col = "steelblue1")

        result <- paste(
          "P(Z <=", cvlower, ") =",
          prob
        )
        mtext(result, 3)
      }
    }
  }


#' Graphing a Normal Distribution (from Brett Larget)
#'
#' \code{gnorm} plots a density function for a normal distribution of specified
#' mean and standard deviation.  It will also accept specification of one, or
#' two "cutpoints" and shade the corresponding tail regions or the region
#' between two cutpoints.  The function also displays the corresponding tail or
#' region probability.
#'
#'
#' @param mu \code{mu} is the Normal Distribution mean. Required.  Use 0 for
#' std normal.
#' @param sigma \code{sigma} is the Normal Distribution Std Deviation.
#' Required.  Use 1.0 for std normal.
#' @param a optional specification of a quantile value that can serve as a
#' "cutpoint".  \code{gnorm} will shade the tail region demarcated by this
#' value.  \code{a} can be used in conjunction with \code{b} to find
#' probabilities between the two values.
#' @param b optional specification of a quantile value that can serve as a
#' "cutpoint".  \code{gnorm} will shade the tail region demarcated by this
#' value.  \code{b} can be used in conjunction with \code{a} to find
#' probabilities between the two values.
#' @param findquantile Takes a cumulative left tail probability for
#' which a quantile is returned. Default is NA.  Arguments \code{a}
#' and \code{b} override \code{findquantile}
#'
#' @note This function can be very helpful in an instructional setting.

#' @author Bruce Dudek <bruce.dudek@@albany.edu>
#'
#' @seealso \code{\link[bcdstats:pgnorm]{pgnorm}},
#' \code{\link[bcdstats:pgnormz]{pgnormz}},
#' \code{\link[bcdstats:qgnorm]{qgnorm}},
#' \code{\link[bcdstats:qgnormz]{qgnormz}}
#' @references This function is a modification of a function coded by Brett
#' Larget, Univ Wisconsin.\cr http://www.stat.wisc.edu/~larget/R/prob.R
#' @examples
#'
#' gnorm(0, 1)
#' gnorm(0, 1, a = 1.65)
#' gnorm(0, 1, a = -1.65)
#' gnorm(0, 1, b = 1.65)
#' gnorm(0, 1, a = 1.65, b = 1.65)
#' gnorm(0, 1, a = 1.96, b = -1.65)
#' gnorm(100, 15, a = 130)
#' gnorm(100, 15, a = 85)
#' gnorm(100, 15, a = 85, b = 115)
#' gnorm(800, 20, a = 837, b = 763)
#'
#' @export gnorm
#' @importFrom graphics axis
#' @importFrom graphics text
#' @importFrom stats pnorm
#' @importFrom stats qnorm
gnorm <-
  function(mu, sigma, a = NA, b = NA, findquantile = NA) {
    calcProb <- !all(is.na(c(a, b)))
    calcQuant <- !is.na(findquantile)
    values <- seq(-1, 1, .005) * 4 * sigma + mu
    probs <- dnorm(values, mu, sigma)
    plot(values, probs,
      axes = F, type = "n", xlab = "Possible Values",
      ylab = "Probability Density",
      main = substitute(paste("Normal Distribution with ", mu == m, ", ", sigma == s), list(m = mu, s = sigma))
    )
    axis(1, pos = 0)
    abline(0, 0, col = 1)
    abline(v = mu)
    lines(values, probs, col = "tomato4")
    lo <- mu - 4 * sigma
    hi <- mu + 4 * sigma
    h <- dnorm(mu, mu, sigma)
    cex <- 0.8
    if (calcProb == T) {
      if (!is.na(a) && !is.na(b) && a > b) {
        d <- a
        a <- b
        b <- d
      }
      if (is.na(a) || a <= lo) {
        ulo <- lo
      } else if (a <= hi) {
        ulo <- a
      } else {
        ulo <- hi
      }
      if (is.na(b) || b >= hi) {
        uhi <- hi
      } else if (b >= lo) {
        uhi <- b
      } else {
        uhi <- lo
      }
      u <- seq(ulo, uhi, length = 601)
      lines(u, dnorm(u, mu, sigma), type = "h", col = "tomato4")
      if (!is.na(a) && !is.na(b)) {
        text(mu - 3.9 * sigma, 0.8 * h,
          paste("P( ", a, " < X < ", b, " ) = ",
            round(pnorm(b, mu, sigma) - pnorm(a, mu, sigma), digits = 4),
            sep = ""
          ),
          adj = 0, col = "tomato4", cex = cex
        )
        text(mu - 3.9 * sigma, 0.6 * h,
          paste("P( X < ", a, " ) = ",
            round(pnorm(a, mu, sigma), digits = 4),
            sep = ""
          ),
          adj = 0, col = "blue4", cex = cex
        )
        text(mu + 3.9 * sigma, 0.5 * h,
          paste("P( X > ", b, " ) = ",
            round(1 - pnorm(b, mu, sigma), digits = 4),
            sep = ""
          ),
          adj = 1, col = "blue4", cex = cex
        )
      } else if (!is.na(a) && is.na(b)) {
        text(mu - 3.9 * sigma, 0.6 * h,
          paste("P( X < ", a, " ) = ",
            round(pnorm(a, mu, sigma), digits = 4),
            sep = ""
          ),
          adj = 0, col = "blue4", cex = cex
        )
        text(mu + 3.9 * sigma, 0.5 * h,
          paste("P( X > ", a, " ) = ",
            round(1 - pnorm(a, mu, sigma), digits = 4),
            sep = ""
          ),
          adj = 1, col = "blue4", cex = cex
        )
      } else if (is.na(a) && !is.na(b)) {
        text(mu - 3.9 * sigma, 0.6 * h,
          paste("P( X < ", b, " ) = ",
            round(pnorm(b, mu, sigma), digits = 4),
            sep = ""
          ),
          adj = 0, col = "blue4", cex = cex
        )
        text(mu + 3.9 * sigma, 0.5 * h,
          paste("P( X > ", b, " ) = ",
            round(1 - pnorm(b, mu, sigma), digits = 4),
            sep = ""
          ),
          adj = 1, col = "blue4", cex = cex
        )
      }
    } else if (calcQuant == T) {
      zoffset <- -0.02
      if (findquantile <= 0 || findquantile >= 1) findquantile <- 0.5
      x <- qnorm(findquantile, mu, sigma)
      if (x > lo && x < hi) {
        u <- seq(lo, x, length = 601)
        lines(u, dnorm(u, mu, sigma), type = "h", col = "tomato4")
        text(x, zoffset * h,
          paste("z = ", round(qnorm(findquantile), 2), sep = ""),
          adj = 0.5, col = "blue4", cex = cex
        )
      } else if (x >= hi) {
        u <- seq(lo, hi, length = 601)
        lines(u, dnorm(u, mu, sigma), type = "h", col = "tomato4")
        text(hi, zoffset * h,
          paste("z = ", round(qnorm(findquantile), 2), sep = ""),
          adj = 0.5, col = "blue4", cex = cex
        )
      } else if (x <= lo) {
        text(lo, zoffset * h,
          paste("z = ", round(qnorm(findquantile), 2), sep = ""),
          adj = 0.5, col = 4, cex = cex
        )
      }
      text(mu - 3.9 * sigma, 0.5 * h,
        paste("P( X < ", signif(x, 4), " ) = ",
          round(findquantile, digits = 4),
          sep = ""
        ),
        adj = 0, col = "blue4", cex = cex
      )
    }
    return(invisible())
  }
