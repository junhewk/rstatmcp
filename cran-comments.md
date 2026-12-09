## Check status

`R CMD check --as-cran`: no errors, no warnings.

- Windows 11, R 4.6.2, Rtools 4.5 (without the PDF manual)
- Linux, R 4.6.2 and R 4.2.3. The PDF manual was checked on R 4.6.2.

NOTEs: new submission, and some from the test machines (no pandoc, the distribution's compiler flags; on R 4.2.3 the current time could not be verified).

The main workflow was also run on macOS with R 4.6.2, and on Windows 11 with RStudio and ChatGPT.

## Interactive use

Saving a dataset confirms that AI practice code may run in the current R session and that practice files and real results are saved under `~/rstatmcp-results`. The first practice run that needs to initialize `data` shows and executes `data <- rstatmcp::practice_data()` as part of the practice code. Generating practice data leaves R's random-number generator state intact.

The ChatGPT installer asks for confirmation before writing its launcher and plugin files and updating `~/.agents/plugins/marketplace.json`. The saved dataset and approval queue stay in the R session's temporary directory. The desktop server and the open R session use a loopback socket. After saving a dataset, the R session publishes the port, token, and process ID in the package's user data directory. The automated tests use temporary directories and do not open desktop apps or browsers.
