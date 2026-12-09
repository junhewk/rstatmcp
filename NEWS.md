# rstatmcp 0.6.0

- First CRAN release.
- The help pages are written with roxygen2, and `?rstatmcp` gives an overview of a session.
- On macOS, a practice plot no longer stops with "invalid font type" when the session uses Korean and the plot device is a PDF, as in R outside RStudio.

# rstatmcp 0.5.6

- In practice data, the number of rows per person follows rounded shares from the real data. Before, every person had the median number of rows, so the AI could think that each patient had exactly two teeth. A row count held by fewer than 10 people joins the nearest count.

# rstatmcp 0.5.5

- Column types are now called numeric, binary, ordinal, and nominal. `add_data()` offers binary for a column with two categories, and ordinal or nominal for the others.

# rstatmcp 0.5.4

- `add_data()` shows the type you choose for a column with two categories. The list kept showing "category" before.

# rstatmcp 0.5.3

- When person numbers are shown, practice data approximates how alike one person's rows are for numeric, ordered, and date columns.
- New package installation requests print their number and package names in RStudio.

# rstatmcp 0.5.2

- The package builds from source with Rtools on Windows, and its tests pass there. Nothing changes in use.

# rstatmcp 0.5.1

- Practice columns that are fixed per person share one value across that person's rows. A fixed date is preferred as the reference for date intervals.
- Practice plots bring the RStudio Plots tab forward. After an AI figure with several panels, your next figure has its normal size again.

# rstatmcp 0.5.0

- Practice data models approximate pairwise relationships from an exploration half. `review()` can confirm a finding on the other half or run a planned analysis on all the data. With fewer than 100 people in either half, practice uses 200 independent rows and review uses all the data.
- Column selection supports ordered and unordered categories, dates and intervals, example text, and integer person numbers for repeated rows. Real runs and saved scripts use the selected column types and rows.
- `connect()` checks that the Windows server can start and mentions Smart App Control if it is blocked. The ChatGPT instructions explain how to reinstall from the plugin menu.

# rstatmcp 0.4.0

- The compiled MCP server lists tools without starting R and uses a local socket to reach the open R session for tool calls.
- Saving a dataset starts the listener. The newest listening session receives requests, and the listener stops when the session closes or the package is detached.
- Use the registered tools in ChatGPT Work or Claude Cowork. Saving a dataset refreshes the ChatGPT launcher, and `connect("Claude")` updates the Claude bundle.

# rstatmcp 0.3.3

- The ChatGPT plugin registers its MCP server with an absolute runner path and no working-directory setting so Work can discover the tools.
- On Windows, switching to UTF-8 leaves standard input available to the MCP server and the analysis worker.
- `try_code` and `request_run` accept R code with Windows CRLF line endings.

# rstatmcp 0.3.2

- On Windows, requests from 'ChatGPT Work' now reach 'RStudio' although 'ChatGPT' gives its commands a separate temporary folder, and Korean text in those requests is kept.
- On Windows, the listener uses 'tcltk' when an application control policy blocks the compiled code of 'later' or 'Rcpp'.

# rstatmcp 0.3.1

- On Windows, requests from the 'ChatGPT' sandbox no longer depend on seeing the 'RStudio' process, which belongs to a different user there.

# rstatmcp 0.3.0

- Console messages, menus, and result pages follow the R session language, with English and Korean available. AI tool instructions and generated installer text use English.
- Saving a dataset explains how practice code runs and where results are saved. Connecting ChatGPT asks before writing to the personal plugin catalog.
- `practice_data()` recreates the session's practice data without changing R's random-number generator state. The listener shows the assignment when it initializes `data`.
- New practice runs go in `practice` and reviews are logged in `log.csv`. Existing Korean-named files and folders stay in place.
