#' Run the claims simulator application
#'
#' Opens NetSimulator, a Shiny app for running the frequency-severity model of
#' \code{\link{simulate_function}} from a form, with charts, a report and saved settings,
#' without writing any code. It also simulates claims from their loss to their last
#' payment, for triangles whose true reserve is known.
#'
#' A run with Multiprocessing on, or on "auto" when that is faster, starts parallel workers
#' for the session, one per available core: the \code{mc.cores} option when it is set,
#' otherwise \code{parallel::detectCores()}. They stay running for the session's later
#' runs and stop when it ends. When the app is hosted for several people, as on Shiny
#' Server, each session has workers of its own, so set \code{options(mc.cores = 2)} (or
#' another small number) in the app's \code{app.R} to keep the number of R processes in
#' check.
#'
#' @return A shiny app object (class \code{shiny.appobj}). Printing it, as happens when
#'   \code{run_shiny_simulator()} is called at the console, opens the app; pass it to
#'   \code{shiny::runApp()} to choose options such as the port.
#' @seealso \code{\link{simulate_claims}} and \code{\link{simulate_function}}, which run
#'   the same model from R code.
#' @export
#' @examples
#' if (interactive()) {
#'   run_shiny_simulator()
#' }
run_shiny_simulator <- function() {
  shinyApp(ui = shiny_simulator_ui, server = shiny_simulator_server)
}

# The rows of the data download: with layers, whose total claims are what they pay, also the net claims
# that are left after them (a structure that excludes a layer has them as its total claims)
sim_download_rows <- function(settings, data) {
  kinds <- c(settings$reinsuranceStructureEEL, settings$reinsuranceStructureAL)
  layers <- kinds %in% c("Unlimited Layer", "Limited Layer")
  if (!any(layers) || "Exclude Layer" %in% kinds || is.null(data$gross_claims)) return(data)
  at <- match("gross_claims", names(data))
  data.frame(data[seq_len(at)], net_claims = data$gross_claims - data$total_claims, data[-seq_len(at)], check.names = FALSE)
}
