directories <- file.path(R_PACKAGE_DIR, paste0(c("bin", "libs"), R_ARCH))
for (directory in directories) dir.create(directory, recursive = TRUE, showWarnings = FALSE)

program <- if (WINDOWS) "rstatmcp-server.exe" else "rstatmcp-server"
library <- paste0("rstatmcp", SHLIB_EXT)
if (!file.copy(program, directories[[1L]], overwrite = TRUE) ||
    !file.copy(library, directories[[2L]], overwrite = TRUE)) {
  stop("Could not install the rstatmcp executable and listener.")
}
# R CMD check reads this file when it exists.
if (file.exists("symbols.rds")) file.copy("symbols.rds", directories[[2L]], overwrite = TRUE)
if (!WINDOWS && !Sys.chmod(file.path(directories[[1L]], program), "0755", use_umask = FALSE)) {
  stop("Could not mark rstatmcp-server executable.")
}
