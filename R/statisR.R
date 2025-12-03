#' @name statisR
#' @aliases statisR
#' @title STATIS and STATIS Dual Multivariate Methods
#' @author Oldemar Rodriguez Rojas \cr
#' Maintainer: Oldemar Rodriguez Rojas <oldemar.rodriguez@ucr.ac.cr>
#' @description
#' STATIS is a multivariate technique developed in France in the 1970s by L'Hermier des Plantes and Escoufier, designed to analyze multiple data tables.
#' This package provides an implementation of methods for the joint analysis of multiple data tables sharing the same set of observations.
#' Includes functions for performing inter-structure and intra-structure analyses, as well as graphical representations of compromise
#' structures and the shared variability across different groups of variables.
#' @details
#' \tabular{ll}{
#' Package: \tab statisR\cr
#' Type: \tab Package\cr
#' Version: \tab 1.0.1\cr
#' Date: \tab 2025-11-28\cr
#' License: \tab GPL (>=2)\cr
#' }
#' @references
#' Abdi, H., & Valentin, D. (2007). The STATIS method. Encyclopedia of measurement and statistics, 955-962.
#'
#' González, J., & Rodrıguez, O. (1995). Algoritmo e implementación del método Statis. In IX Simposio Métodos Matemáticos Aplicados a las Ciencias. UCR-ITCR, Turrialba.
#'
#' Elizondo, W. C., & Varela, J. G. (1998). Stadis dual: software y análisis de datos reales. Revista de Matemática: Teoría y Aplicaciones, 5(2), 149-162.
#'
#' Abdi, H. (2007). RV coefficient and congruence coefficient. Encyclopedia of measurement and statistics, 849(853), 92.
#'
#' Abdi, H. (2007). Singular value decomposition (SVD) and generalized singular value decomposition. Encyclopedia of measurement and statistics, 907(912), 44.
#'
#' Xiang, G. (2007). Fast algorithms for computing statistics under interval uncertainty, with applications to computer science and to electrical and computer engineering. The University of Texas at El Paso.
#'
#' McHale, D., & Lavit, C. (1990). Analyse Conjointe de Tableaux Quantitatifs. Biometrics, 46(2), 542.
#'
#' @keywords package
"_PACKAGE"

NULL
utils::globalVariables(c(
  "x", "y", "cx", "cy", "xend", "yend",
  "lab", "label", "ave", "group", "xfin",
  "yfin", "x0", "y0", "r"))

