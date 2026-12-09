#' rstatmcp: Practice and Review Local R Analyses with Desktop AI Apps
#'
#' @description
#' `rstatmcp` connects 'ChatGPT Work' and 'Claude Cowork' to the R session you
#' have open. The AI practices on invented data that resembles yours, its code,
#' output, and figures appear in your console, and you approve the analysis
#' that R then runs on the real data.
#'
#' A typical session:
#'
#' 1. Run [connect()] once to install the connection in the app.
#' 2. Run [add_data()] at the start of every R session to choose a CSV file
#'    and its columns.
#' 3. Ask the app for an analysis. Its practice code, output, and figures
#'    appear in the console and the Plots pane.
#' 4. Run [review()] to approve or decline the AI's requests. Results are
#'    saved under \file{~/rstatmcp-results}.
#'
#' [practice_data()] returns the practice data the AI works on. Set
#' `options(rstatmcp.language = "ko")` for Korean messages.
#'
#' @keywords internal
#' @useDynLib rstatmcp, .registration = TRUE, .fixes = "C_"
#' @importFrom later create_loop
#' @importFrom Rcpp evalCpp
"_PACKAGE"
