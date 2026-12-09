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
Choose Install in the app. If the ChatGPT plugin is already installed
and its tools fail, choose Uninstall in its \dQuote{...} menu, then Install.
Keep Claude Desktop open while using Cowork, or start a new Work
conversation in ChatGPT. In the interactive R
session, run \code{library(rstatmcp)} and save a dataset with
\code{\link{add_data}}. Ask the app to call its registered
\code{describe_data} tool to check the connection to that session.
}
\details{
For ChatGPT, confirm the prompt in an interactive R session before
\code{connect()} creates the installer files and updates
\file{~/.agents/plugins/marketplace.json}.

The installed MCP server lists its tools on its own. It relays tool
calls to the newest listening R session over a local socket. Practice
code, output, and plots appear in that session. Keep real data out of
the listening workspace. Saving with \code{\link{add_data}} refreshes
a previously installed ChatGPT launcher to use the current server.
Run \code{connect("Claude")} again to update the Claude installer.
On Windows, \code{connect()} checks that the server starts and reports
a startup failure with the name of the Smart App Control setting.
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
