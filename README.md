# rstatmcp

Install with the following command once the package is available on CRAN.

```r
install.packages("rstatmcp")
library(rstatmcp)
connect()
add_data()
review()
```

On Windows, quit Claude and ChatGPT before updating the package.

In RStudio, use `connect()` to install the local connection for ChatGPT Work or Claude Cowork. When connecting to ChatGPT, confirm the update to `~/.agents/plugins/marketplace.json`. Then use `add_data()` to choose a CSV and save the columns you want the AI to see. Ask the app to call `describe_data` and practice an analysis. After the app queues a request, use `review()` to decide whether to run it on the real data.

Use the registered `rstatmcp` tools in the app. Saving with `add_data()` starts a local socket listener and allows AI practice code to run and create variables in that R session. Results are saved under `~/rstatmcp-results`, with practice files in `practice` and review history in `log.csv`. Use `practice_data()` to get the simulated data yourself.

The console follows the R session language. Set `options(rstatmcp.language = "en")` for English or `options(rstatmcp.language = "ko")` for Korean. Windows is untested.

## Privacy limits

The AI receives the selected column descriptions, practice output, and request status. The session keeps a password-encrypted copy of the CSV. An app or code with file access can still open the original independently. Keep real data out of the practice workspace and check code before approving it. Real runs use a macOS sandbox. On Linux and Windows, approved code runs without that sandbox. Review saved results before sharing them.
