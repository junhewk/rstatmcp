\name{connect}
\alias{connect}
\title{Open the local R installer for a desktop AI app}
\usage{
connect(app = NULL)
}
\arguments{
  \item{app}{Either \code{"Claude"} or \code{"ChatGPT"}. The default
    opens a menu in an interactive R session.}
}
\description{
Creates and opens a local installer for Claude Cowork or ChatGPT Work.
Choose Install in the app. Keep Claude Desktop open while using Cowork,
or start a new Work conversation in ChatGPT. In the interactive R
session, run \code{library(rstatmcp)} and save a dataset with
\code{\link{add_data}}. Ask the app to call \code{describe_data} to
check the connection to that session.
}
\details{
For ChatGPT, confirm the prompt in an interactive R session before
\code{connect()} creates the installer files and updates
\file{~/.agents/plugins/marketplace.json}.

The installed server starts the R version used to call \code{connect()}
and relays requests to the newest listening session. Practice code,
output, and plots appear in that session. Keep real data out of the
listening workspace. Saving with \code{\link{add_data}} refreshes a
previously installed ChatGPT launcher for the current R and package
versions. Run \code{connect("Claude")} again to update the Claude
installer.

The ChatGPT launcher serves MCP when run without arguments. From a
shell, use \code{sh "/path/to/run.sh"} or \code{run.cmd} and append
the arguments for the tool you want to call.
\preformatted{describe_data
try_code "title" code.R ["title" code.R ...]
request_run "summary" code.R [package ...]
request_packages package ...
get_status 1}
Code paths are relative to the caller's working directory. The command
prints tool replies and saves practice PNGs there as
\file{practice-NN-k.png}. It exits with status 1 if any call fails.
}
\value{
Invisibly, the path to the Claude bundle or the ChatGPT installation link.
Canceling the menu returns \code{NULL} invisibly.
}
\examples{
if (interactive()) {
  connect()
}
}
