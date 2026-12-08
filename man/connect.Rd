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
session, run \code{library(rstatmcp)} to receive requests. Ask the app
to call \code{describe_data} to check the connection to that session.
}
\details{
The installed server starts the R version used to call \code{connect()}
and relays requests to the newest listening session. Practice code,
output, and plots appear in that session. Keep real data out of the
listening workspace. The connection check describes the columns
selected with \code{\link{add_data}}. Run \code{connect()} again after
updating R or the package.
}
\value{
Invisibly, the path to the Claude bundle or the ChatGPT installation link.
Canceling the menu returns \code{NULL} invisibly.
}
