\name{review}
\alias{review}
\title{Review waiting R requests}
\usage{
review()
}
\description{
Shows the AI's description, R code, and requested packages for local
approval. Approved analysis code runs on practice data before it runs
on the selected real data in a separate R process.
}
\details{
The real run saves its output, plots, and a rerunnable script under
\file{rstatmcp-results} in the operating system's home folder. The AI
receives the request status. You can choose whether to share an error
message. macOS runs use a sandbox. Windows and Linux show an
unsandboxed-run notice before approval.
}
\value{
Invisibly returns \code{NULL}.
}
