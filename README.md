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

In RStudio, use `connect()` to install the local connection for ChatGPT Work or Claude Cowork. When connecting to ChatGPT, confirm the update to `~/.agents/plugins/marketplace.json`. If the plugin is already installed and its tools fail, choose Uninstall from the "..." menu and then Install. Use `add_data()` to choose a CSV and save the columns and types you want to use. Ask the app to call `describe_data` and practice an analysis.

R draws invented people from rounded summaries. It estimates pairwise relationships from one half of the people. The AI can learn rough results. Use `review()` to check a practice finding on the other half or to run an analysis planned before practice on all the data. If either half has fewer than 100 people, practice draws each column independently for 200 rows and real runs use all the data.

When you show a person number for repeated rows, practice data keeps one value per person for columns marked that way in the preview.

Use the registered `rstatmcp` tools in the app. Saving with `add_data()` starts a local socket listener and allows AI practice code to run and create variables in that R session. Results are saved under `~/rstatmcp-results`, with practice files in `practice` and review history in `log.csv`. Use `practice_data()` to get the simulated data yourself.

The console follows the R session language. Set `options(rstatmcp.language = "en")` for English or `options(rstatmcp.language = "ko")` for Korean.

The 0.4.0 connection was tested on Windows with RStudio and ChatGPT Work. Windows Smart App Control can block the compiled files in unsigned R packages from CRAN. The setting has no per-file exception. Turning it off lowers protection for the whole PC. That choice is yours.

## Privacy limits

The AI receives the selected column descriptions, practice output, and request status. The session keeps a password-encrypted copy of the CSV. An app or code with file access can still open the original independently. Keep real data out of the practice workspace and check code before approving it. Real runs use a macOS sandbox. On Linux and Windows, approved code runs without that sandbox. Review saved results before sharing them.
