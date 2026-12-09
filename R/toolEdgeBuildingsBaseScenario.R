#' Map EDGE-Buildings scenarios to available base scenarios
#'
#' EDGE-Buildings scenario variants (e.g. \code{SSP3fixAC} or \code{SSP3highInc125})
#' share the socio-economic drivers of their base SSP. This function maps each
#' scenario to itself if it is available, otherwise to its base SSP
#' (\code{SSP1} to \code{SSP5}, taken from the beginning of the name) if that is
#' available, and otherwise to the fallback scenario.
#'
#' @param scenario character vector of scenario names
#' @param available character vector of available scenario names
#' @param fallback character, scenario used if neither the scenario nor its base
#'   SSP is available
#' @returns named character vector with the mapped scenario for each element of
#'   \code{scenario}
#'
#' @author Hagen Tockhorn
#'
#' @examples
#' toolEdgeBuildingsBaseScenario(c("SSP2", "SSP3fixAC", "SDP_EI"), c("SSP2", "SSP3"))
#'
#' @export
toolEdgeBuildingsBaseScenario <- function(scenario, available, fallback = "SSP2") {
  baseSSP <- sub("^(SSP[1-5]).*$", "\\1", scenario)
  mapped <- ifelse(scenario %in% available, scenario,
                   ifelse(baseSSP %in% available, baseSSP, fallback))
  stats::setNames(mapped, scenario)
}
