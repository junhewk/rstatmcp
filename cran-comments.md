## Check status

`R CMD check --as-cran` on version 0.6.0: no errors, no warnings.

- Linux (Ubuntu 26.04), R 4.6.2, with the PDF manual and with pandoc for README.md and NEWS.md
- Linux (Ubuntu 26.04), R 4.2.3
- macOS 15.8 (Apple silicon), R 4.6.2
- Windows 11, R 4.6.2, Rtools 4.5
- win-builder, R-oldrelease (R 4.5.3), with the PDF manual
- Linux (Debian), R-devel (2026-12-07 r91037), with pandoc for README.md and NEWS.md

NOTEs: new submission. From the local machines: pandoc missing on macOS and Windows, the compiler flags of the Linux R build, and on R 4.2.3 the current time could not be verified.

C++17 is specified because R 4.2 uses C++14 by default.

The main workflow was also run on macOS with R 4.6.2, and on Windows 11 with RStudio and ChatGPT.

## Interactive use

The package exists to show an AI app's practice work in the user's R session. Before saving a dataset, `add_data()` tells the user: "Saving allows AI code to run in this R session and create variables here. Practice files and real results are saved in ~/rstatmcp-results." The AI's practice code therefore runs in the global environment of that session, and its code and output are printed in the console with `cat()` so that the user sees what the AI did. The first practice run that needs to initialize `data` shows and executes `data <- rstatmcp::practice_data()` as part of the practice code. Generating practice data leaves R's random-number generator state intact.

The ChatGPT installer asks for confirmation before writing its launcher and plugin files and updating `~/.agents/plugins/marketplace.json`. The saved dataset and approval queue stay in the R session's temporary directory. The desktop server and the open R session use a loopback socket. After saving a dataset, the R session publishes the port, token, and process ID in the package's user data directory. The automated tests use temporary directories and do not open desktop apps or browsers.
