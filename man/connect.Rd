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
or start a new Work conversation in ChatGPT. Ask the app to call
\code{describe_data} to check the connection to R.
}
\details{
The installed server starts the R version used to call \code{connect()}.
The connection check confirms the R connection and describes any dataset
already prepared with \code{\link{add_data}}. Run \code{connect()} again
after updating R or the package.
}
\value{
Invisibly, the path to the Claude bundle or the ChatGPT installation link.
Canceling the menu returns \code{NULL} invisibly.
}
