\name{review}
\alias{review}
\title{Review waiting R requests}
\usage{
review()
}
\description{
Shows the AI's description, R code, and requested packages for local
approval after you choose which practice analyses to apply to the real
data. Approved analysis code runs on practice data before it runs on
the selected real data in a separate R process.
}
\details{
On macOS, successful \code{try_code} calls save output files and a copy
of the code in a numbered folder under the practice subfolder of
\file{rstatmcp-results}. The reply includes up to four PNG figures.

After the first successful practice run, enter the password set by
\code{\link{add_data}} to open the encrypted copy. The selected real
data remains in memory only while reviewing requests in this call.

The real run saves its output, plots, and a rerunnable script under
\file{rstatmcp-results} in the operating system's home folder. The AI
receives the request status. You can choose whether to share an error
message. macOS runs use a sandbox. Windows and Linux show an
unsandboxed-run notice before approval.
}
\value{
Invisibly returns \code{NULL}.
}
