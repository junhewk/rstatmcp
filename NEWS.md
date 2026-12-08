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
