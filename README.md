# rstatmcp

[![R version](https://img.shields.io/badge/R-%E2%89%A5%204.2.0-276DC3.svg)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://opensource.org/license/mit)

Uploading research data to an AI app can break confidentiality and raise
ethical problems. One solution is to practice the analysis on invented data
that resembles the original, then apply the same analysis to the original
data. R alone, or ChatGPT or Claude alone, cannot do this.

`rstatmcp` connects ChatGPT Work and Claude Cowork to your open RStudio
session through a local Model Context Protocol (MCP) server. The AI practices
on invented data, and its code, output, and figures appear in RStudio as it
works. You check the analysis in `review()`, and R runs it on the original
data. The real results stay on your computer.

**`rstatmcp` is the only R package that does all of this.** `mcptools` lets an
AI run code in your R session, and `synthpop` and `dataganger` make synthetic
data. `rstatmcp` connects the AI app through a compiled C++ MCP server, builds
practice data from rounded summaries without copying any real row, and shows
the AI's work in RStudio right away.

For Korean documentation, see
[README_ko.md](https://github.com/junhewk/rstatmcp/blob/main/README_ko.md).

## Why not `mcptools` and `dataganger`?

Installing `mcptools` and `dataganger` together does not give this workflow.
Neither package links the AI's practice on invented data to a run on the real
data that you approve:

| | `mcptools` | `dataganger` | `rstatmcp` |
|---|---|---|---|
| Connection to ChatGPT or Claude | MCP server run by R | None; the AI gets files | MCP server compiled from C++ |
| Data the AI analyzes | Real objects in your R session | A synthetic file; with `synthpop`, a synthetic row can repeat a real one, which it flags | Practice data drawn from rounded summaries; no real row is copied |
| The AI's code and output | Returned to the AI only | Run inside the AI app | Shown in the RStudio console and Plots tab |
| Original data | Open to tools that run in your session | The AI names the original file to regenerate the synthetic data; a guide tells it not to read the file | An encrypted copy for the session; R removes the real data from memory, and the file's name and location never reach the AI |
| Analysis on the real data | The AI runs it and sees the results | You run it yourself | R runs it after you approve it in `review()`; results stay on your computer |

The C++ server starts without loading R. It passes the AI's calls to the
RStudio session you already have open, over a local socket with a random
token, so the AI's work appears where you work.

To compare only the connection, each package ran the same minimal tool,
which evaluates `1 + 1` in an open R session and returns the printed output.
Measured on Linux (Intel N200, R 4.6.2):

| | Server start | First call | Later calls (median of 50) |
|---|---|---|---|
| `rstatmcp` 0.5.6 | 1 ms | 2 ms | 0.9 ms |
| `mcptools` 1.0.3 | 660 ms | 370 ms | 8 ms |
| [`ClaudeR`](https://github.com/IMNMV/ClaudeR) 0.16.7 | 460 ms | 120 ms | 20 ms |

Server start is the time from launching the server to its first reply, the
median of nine starts. The first call includes finding the R session. With
their own code tools, which also print the code in the console and save it to
a file, a later call took 10 ms in `rstatmcp` and 21 ms in `ClaudeR`;
`mcptools` has no such tool.

## Installation

`rstatmcp` is not on CRAN yet. Install the development version from GitHub.
`remotes` also installs the packages `rstatmcp` needs:

```r
install.packages("remotes")
remotes::install_github("junhewk/rstatmcp", upgrade = "never")
```

The package contains C++ code. Windows needs
[Rtools](https://cran.r-project.org/bin/windows/Rtools/), and macOS needs the
Xcode command line tools (`xcode-select --install`). Quit ChatGPT and Claude
before you update the package on Windows.

## Quick start

Connect the app once:

```r
library(rstatmcp)
connect() # choose ChatGPT or Claude, then click Install in the app
```

Then start every R session with your data:

```r
library(rstatmcp)
add_data() # choose a CSV file, set a password, check the columns
```

Start a new chat in the app and ask for an analysis in your own words:

> Use rstatmcp to look at the data in R. Compare bone loss between the
> treatments, adjusted for age. Draw a figure. If it works, request the real
> run.

When the AI sends a request, review it in RStudio:

```r
review() # read the request, look at the code, run or decline it
```

Results are saved in `~/rstatmcp-results` together with `analysis.R`, which
reproduces the analysis from your original CSV file.

## Functions

| Function | Responsibility |
|---|---|
| `connect()` | Install the local connection in ChatGPT or Claude |
| `add_data()` | Read a CSV file, choose the columns the AI may know, and open the connection |
| `review()` | Show the AI's requests and run the ones you approve |
| `practice_data()` | Return the practice data as a data frame |

The AI can use five tools:

| Tool | What the AI gets |
|---|---|
| `describe_data` | Column names, types, categories, and rounded ranges |
| `try_code` | Output and figures of R code run on the practice data |
| `request_run` | A request number; the real result stays on your computer |
| `request_packages` | A request number; CRAN packages are installed after you approve them |
| `get_status` | Whether a request is waiting, done, declined, or failed |

## Column types

`add_data()` suggests a type for every column, and you can change it:

| Type | Practice data |
|---|---|
| Numeric | Numbers between rounded limits |
| Binary, ordinal, or nominal | The same categories; groups with fewer than 10 people are merged into "Other" or left out |
| Date | Invented dates; the interval between two dates is kept |
| Text | A few fixed example sentences; the AI never sees your text |
| Person number | 1, 2, 3, ...; the AI never sees the real IDs |

Columns that look like names, IDs, or notes are hidden until you choose to show
them. Use a person number when one person has several rows, such as teeth or
visits.

## Practice data

R splits the people into two halves. It saves rounded summaries, estimates the
relationships between columns from the first half, and draws invented people
from them. No row of your data is copied. The second half is kept for
confirmation.

In `review()` you choose the data for the real run:

+ **Confirmation half:** for a finding that came up during practice.
+ **All data:** for an analysis you had planned before practice.

Important semantics:

+ The AI can learn rough results from the practice data.
+ Relationships between pairs of columns are approximate. Interactions and
  curved relationships are missing.
+ Age, sex, and other values that are fixed for a person stay fixed across that
  person's rows. Other rows of the same person are roughly as alike as in the
  real data, except in nominal columns.
+ With fewer than 100 people in either half, the practice columns are unrelated
  and `review()` uses all the data.

## What is protected

+ `add_data()` keeps an encrypted copy of the CSV file for the current R
  session and removes the real data from R's memory. The copy opens only with
  your password.
+ The name and location of your file are not sent to the AI.
+ The connection works only on your own computer.

`rstatmcp` cannot stop the app from opening the original CSV file by itself.
Keep the file outside the folders you share with the app, or on an external
drive. Do not load real data into the R session the AI is using. Approved code
runs in a sandbox on macOS. Windows and Linux have no such sandbox, so read the
code before you approve it. Check the results before you paste them into a
chat.

## Windows Smart App Control

R packages are not signed, so Smart App Control in Windows 11 can block their
compiled files. Windows has no exception for a single file. Turning Smart App
Control off lowers the protection of the whole PC, so the decision is yours.
`connect()` tells you when the connection program cannot start.

## Language

Messages follow the language of your R session. English and Korean are
available:

```r
options(rstatmcp.language = "en")
options(rstatmcp.language = "ko")
```

## Development

Version 0.5 was tested in RStudio with ChatGPT Work on Windows 11 and with
Claude Cowork on macOS. Please report bugs and
feature requests in the
[GitHub issue tracker](https://github.com/junhewk/rstatmcp/issues).

## Author

Junhewk Kim (junhewk.kim@gmail.com)

## License

`rstatmcp` is licensed under the MIT License.
