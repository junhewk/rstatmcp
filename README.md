# rstatmcp

[![R version](https://img.shields.io/badge/R-%E2%89%A5%204.2.0-276DC3.svg)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://opensource.org/license/mit)

`rstatmcp` connects ChatGPT Work and Claude Cowork to your open RStudio
session through a local Model Context Protocol (MCP) server. It provides
practice data that resembles your data, runs the AI's practice code in your
console, and runs an analysis on the real data only after you approve it in
`review()`.

**The AI practices on invented people. Your R computes the real result.** You
see every line of practice code, its output, and its figures in RStudio while
the AI works.

For Korean documentation, see
[README_ko.md](https://github.com/junhewk/rstatmcp/blob/main/README_ko.md).

## Installation

`rstatmcp` is not on CRAN yet. Install the development version from GitHub:

```r
install.packages("remotes")
remotes::install_github("junhewk/rstatmcp")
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
| Number | Numbers between rounded limits |
| Ordered or unordered category | The same categories; groups with fewer than 10 people are merged into "Other" or left out |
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
  real data, except in unordered categories.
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

The current version was tested with ChatGPT Work and RStudio on Windows 11.
Claude Cowork was tested only with an earlier version. Please report bugs and
feature requests in the
[GitHub issue tracker](https://github.com/junhewk/rstatmcp/issues).

## Author

Junhewk Kim (junhewk.kim@gmail.com)

## License

`rstatmcp` is licensed under the MIT License.
