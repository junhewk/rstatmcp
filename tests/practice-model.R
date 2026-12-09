library(rstatmcp)
ns <- asNamespace("rstatmcp")
text <- ns$user_text("en")
ai <- ns$ai_text()

# Many rows from two outliers still count as only two people.
values <- c(rep(-2, 40L), 1:20 + .021, rep(80000, 40L))
people <- rep(1:22, c(40L, rep(1L, 20L), 40L))
knots <- ns$number_knots(values, people)
stopifnot(length(knots) == 9L, all(diff(knots) >= 0),
          isTRUE(all.equal(range(knots), c(9.04, 12.02))))

check_order <- function() {
  labels <- rep(c("A", "B", "C", "small", "tiny"), c(40L, 40L, 40L, 5L, 5L))
  profiles <- ns$inspect_data(list(grade = labels, keep = labels), text)
  replies <- c("1", "2.0 1 3", "2 1 3", "2", "")
  prompts <- character()
  read <- function(prompt) {
    prompts <<- c(prompts, prompt)
    reply <- replies[[1L]]
    replies <<- replies[-1L]
    reply
  }
  menu <- function(choices, title) {
    if (missing(title)) return(1L)
    stopifnot(identical(choices, c(unlist(text$column_choices, use.names = FALSE), text$hide_column)))
    switch(title, grade = 2L, visit_group = 6L, 7L)
  }
  console <- utils::capture.output(dataset <- ns$choose_columns(profiles, "order-test", text, menu, read))
  stopifnot(identical(names(dataset$columns), "grade"),
            identical(dataset$columns$grade$type, "ordered"),
            identical(unlist(dataset$columns$grade$categories), c("B", "A", "C", text$other_category)),
            sum(prompts == text$order_categories) == 2L,
            text$invalid_order %in% console, text$practice_small %in% console)
  invisible(utils::capture.output(order <- ns$category_order(as.list(c("A", "B", "C")), text, function(prompt) "")))
  stopifnot(identical(order, c("A", "B", "C")))

  groups <- rep(sprintf("group-%02d", 1:40), each = 3L)
  profiles <- ns$inspect_data(list(person_id = groups, visit_group = groups), text)
  replies <- c("2", "")
  invisible(utils::capture.output(dataset <- ns$choose_columns(profiles, "person-test", text, menu, read)))
  stopifnot(identical(names(dataset$columns), "visit_group"),
            identical(dataset$person_key, "visit_group"),
            identical(dataset$columns$visit_group$type, "person"))
}
check_order()

check_dental <- function() {
  tooth <- "\uce58\uc544\ubc88\ud638"
  patient <- "\ud658\uc790\ubc88\ud638"
  people <- rep(seq_len(12L), each = 3L)
  raw <- setNames(list(rep(c("11", "21", "31"), 12L), as.character(people)), c(tooth, patient))
  profiles <- ns$inspect_data(raw, text)
  stopifnot(identical(ns$split_column(profiles), patient),
            identical(profiles[[patient]]$choice$metadata$type, "person"),
            identical(profiles[[tooth]]$choice$reason, text$hidden_name))

  for (name in c(tooth, "\ubcd1\uc6d0\ubc88\ud638", "\uc6b0\ud3b8\ubc88\ud638")) {
    single <- ns$inspect_data(setNames(list(raw[[tooth]]), name), text)
    stopifnot(!length(ns$split_column(single)),
              identical(single[[name]]$choice$reason, text$hidden_name))
  }

  select <- function(index, type) {
    answers <- c(as.character(index), "")
    read <- function(prompt) {
      answer <- answers[[1L]]
      answers <<- answers[-1L]
      answer
    }
    menu <- function(choices, title) if (missing(title)) 1L else type
    invisible(utils::capture.output(dataset <- ns$choose_columns(profiles, "dental-test", text, menu, read)))
    dataset
  }
  dataset <- select(1L, 3L)
  real <- ns$restore_dataset(raw, dataset$columns, text)
  stopifnot(identical(dataset$person_key, patient),
            identical(dataset$columns[[tooth]]$type, "unordered"),
            is.factor(real[[tooth]]), !is.ordered(real[[tooth]]),
            identical(as.character(real[[tooth]]), raw[[tooth]]),
            identical(real[[patient]], people))

  hidden <- select(2L, 7L)
  changed <- select(2L, 5L)
  stopifnot(is.null(hidden$columns[[patient]]), identical(hidden$person_key, patient),
            is.null(changed$person_key), identical(changed$columns[[patient]]$type, "text"))
}
check_dental()

set.seed(528L)
candidates <- sprintf("PRIVATE_ID_%04d", 1:1200)
hashed <- ns$exploration_rows(candidates)
ids <- c(head(candidates[hashed], 233L), head(candidates[!hashed], 237L))
person <- rep(seq_along(ids), each = 3L)
size <- length(person)
explore <- person <= 233L
observed <- rnorm(length(ids))[person] + rnorm(size, sd = .1)
# Only the exploration half has the positive relationship.
paired <- ifelse(explore, observed, -observed) + rnorm(size, sd = .15)
baseline <- as.Date("2010-01-01") + sample.int(2500L, size, replace = TRUE)
visit <- format(baseline, "%Y-%m-%d")
slash <- seq(2L, size, by = 4L)
compact <- seq(3L, size, by = 4L)
timestamp <- seq(4L, size, by = 4L)
visit[slash] <- format(baseline[slash], "%Y/%m/%d")
visit[compact] <- format(baseline[compact], "%Y%m%d")
visit[timestamp] <- paste0(visit[timestamp], "T14:35:00")
followup <- format(baseline + sample(7:20, size, replace = TRUE), "%Y.%m.%d")
visit[seq(1L, size, by = 11L)] <- NA_character_

group <- sample(rep(1:3, length.out = length(ids)))
noisy_group <- function() {
  ifelse(runif(length(ids)) < .12, sample.int(3L, length(ids), replace = TRUE), group)
}
raw <- list(person_id = ids[person], alternate_id = sprintf("PRIVATE_ALT_%04d", person),
            score = sprintf("%.4f", observed), paired = sprintf("%.4f", paired),
            independent = sprintf("%.4f", rnorm(size)),
            grade = as.character(rep(1:5, length.out = size)),
            answer = rep(c("Yes", "No"), length.out = size),
            arm = c("A", "B", "C")[group[person]],
            site = c("first", "second", "third")[noisy_group()[person]],
            device = c("red", "green", "blue")[noisy_group()[person]],
            visit = visit, followup = followup,
            sentence = paste("PRIVATE_TEXT_", seq_len(size), strrep("private", 9L)))
raw$score[seq(1L, size, by = 8L)] <- NA_character_
raw$arm[person <= 4L] <- "PRIVATE_RARE"
raw$independent[[1L]] <- "9876543212345"

keys <- ns$person_keys(raw, "person_id")
stopifnot(identical(ns$exploration_rows(keys), explore),
          !length(intersect(keys[explore], keys[!explore])))
extra <- lapply(raw, "[", 2:5)
extra$person_id[3:4] <- c("new person", "another person")
extra$grade[3:4] <- c("extra 1", "extra 2")
extended <- Map(c, raw, extra)
for (id in list("person_id", character())) {
  before <- ns$person_keys(raw, id)
  after <- ns$person_keys(extended, id)
  stopifnot(identical(before, head(after, size)),
            identical(ns$exploration_rows(before), head(ns$exploration_rows(after), size)))
}
missing_id <- raw
missing_id$person_id[[1L]] <- NA_character_
stopifnot(identical(ns$person_keys(missing_id, "person_id")[[1L]], ns$person_keys(missing_id, character())[[1L]]))

profiles <- ns$inspect_data(raw, text)
stopifnot(identical(profiles$person_id$choice$metadata$type, "person"),
          !is.null(profiles$alternate_id$choice$reason),
          identical(profiles$sentence$choice$reason, text$hidden_long_text))
profiles$sentence$type <- "text"
profiles$sentence$hidden <- NULL
profiles <- ns$refresh_choices(profiles, text)
unique_rows <- !duplicated(raw$person_id)
unique_profiles <- ns$inspect_data(lapply(raw, "[", unique_rows), text)
stopifnot(identical(ns$split_column(unique_profiles), "person_id"),
          !is.null(unique_profiles$person_id$choice$reason))
seed <- .Random.seed
dataset <- ns$prepare_dataset(profiles, "practice-model-test", text)
dataset$labels <- text[c("column_prefix", "other_category")]
stopifnot(dataset$confirmation_people == 237L, dataset$rows == 700L,
          identical(dataset$columns$person_id$rows_per_person, 3L),
          all(vapply(dataset$columns[c("arm", "site", "device")], "[[", character(1L), "type") == "unordered"),
          length(dataset$model$ties) == 3L,
          identical(dataset$columns$grade$type, "ordered"),
          identical(dataset$columns$score$type, "number"),
          identical(dataset$columns$sentence$type, "text"))

root <- tempfile("practice-model-")
queue <- file.path(root, "queue")
stopifnot(dir.create(root))
path <- file.path(root, "source.csv")
write.csv(as.data.frame(raw), path, row.names = FALSE, na = "")
password <- "practice-model test password"
vault <- ns$encrypt_vault(ns$read_file_bytes(path), basename(path), dataset$id, password, text)
ns$save_vault(queue, vault, dataset, text)
saved <- ns$read_dataset(queue, text)
practice <- ns$make_practice_data(saved)
stopifnot(identical(seed, .Random.seed), identical(practice, ns$make_practice_data(saved)),
          nrow(practice) == 700L, is.numeric(practice$score), inherits(practice$visit, "Date"),
          is.factor(practice$grade), !is.ordered(practice$grade), identical(levels(practice$grade), as.character(1:5)),
          identical(practice$person_id, rep(seq_len(234L), each = 3L, length.out = 700L)),
          identical(levels(practice$answer), c("No", "Yes")), is.character(practice$sentence),
          all(na.omit(practice$sentence) %in% unlist(text$practice_examples)),
          any(grepl("[0-9]", practice$sentence)),
          sum(is.na(practice$score)) == round(700L * max(.02, round(mean(is.na(raw$score)), 2L))),
          sum(is.na(practice$independent)) == 14L)
interval <- as.numeric(practice$followup - practice$visit)
stopifnot(any(!is.na(interval)), all(is.na(practice$followup[is.na(practice$visit)])),
          all(interval >= 7 & interval <= 20, na.rm = TRUE))
korean <- saved
korean$language <- "ko"
stopifnot(all(na.omit(ns$make_practice_data(korean)$sentence) %in% unlist(ns$user_text("ko")$practice_examples)))
spearman <- function(left, right) cor(left, right, method = "spearman", use = "complete.obs")
stopifnot(spearman(practice$score, practice$paired) > .75,
          abs(spearman(practice$score, practice$independent)) < .20,
          mean(as.integer(practice$arm) == as.integer(practice$site), na.rm = TRUE) > .6)

only_groups <- ns$prepare_dataset(profiles[c("person_id", "arm", "site", "device")], "ties-only", text)
stopifnot(nrow(ns$make_practice_data(only_groups)) == 700L)
small <- lapply(raw, function(column) column[person < 100L | person > 233L])
fallback <- ns$prepare_dataset(ns$inspect_data(small, text), "independent-test", text)
stopifnot(is.null(fallback$model), is.null(fallback$confirmation_people),
          nrow(ns$make_practice_data(fallback)) == 200L)

description <- ns$call_session_tool("describe_data", NULL, queue, root, ai, user = text)
description <- description$content[[1L]]$text
stopifnot(grepl(ai$practice_relationships, description, fixed = TRUE),
          grepl(ai$person_description, description, fixed = TRUE),
          grepl(ai$text_description, description, fixed = TRUE),
          grepl('"1" < "2" < "3" < "4" < "5"', description, fixed = TRUE))
shared <- c(ns$read_json_text(file.path(queue, "dataset.json")), description, ns$encode_json(practice))
for (secret in c("PRIVATE_ID_", "PRIVATE_ALT_", "PRIVATE_RARE", "PRIVATE_TEXT_", "9876543212345")) {
  stopifnot(!any(grepl(secret, shared, fixed = TRUE)))
}

session <- new.env(parent = emptyenv())
real <- ns$review_vault_data(queue, saved, session, text, function(prompt) password)
stopifnot(identical(real$person_id, person), identical(real$sentence, raw$sentence),
          isTRUE(all.equal(real$visit, replace(baseline, is.na(visit), NA))),
          identical(session$confirmation, !explore))
expected <- ns$select_confirmation(real, !explore, "person_id")
stopifnot(identical(expected$person_id, rep(seq_len(237L), each = 3L)))

item <- list(id = 1L, type = "run", dataset_id = saved$id, summary = "Confirm a finding",
             code = 'cat(sprintf("%.4f\\n", sum(seq_len(nrow(data)) * data$score, na.rm = TRUE)))',
             packages = list())
console <- utils::capture.output(decision <- ns$review_decision(item, saved, text, function(choices) {
  stopifnot(identical(head(choices, 2L), c(sprintf(text$run_confirmation, 237L), text$run_all)))
  1L
}))
stopifnot(identical(decision, "confirmation"), identical(console, text$review_halves))
script <- ns$analysis_script(item$code, saved$columns, text, confirmation = TRUE)
output <- sprintf("%.4f", sum(seq_len(nrow(expected)) * expected$score, na.rm = TRUE))
if (identical(Sys.info()[["sysname"]], "Linux")) {
  ns$ensure_directory(ns$request_directory(queue, item$id), text)
  result <- ns$review_item(item, decision, queue, root, "linux", text, session = session)
  stopifnot(identical(result$state, "done"))
  lines <- readLines(file.path(result$output, "output.txt"))
  audit <- read.csv(file.path(root, "rstatmcp-results", "log.csv"), fileEncoding = "UTF-8-BOM")
  stopifnot(identical(lines, c(sprintf(text$real_run_header, "711", "12", text$confirmation_rows), output)),
            identical(audit[[4L]], text$run_confirmation_log))
  script <- ns$read_json_text(file.path(result$output, "analysis.R"))
}
reloaded <- list2env(list(file.choose = function() path))
stopifnot(identical(utils::capture.output(eval(parse(text = script), reloaded)), output),
          identical(reloaded$data, expected))
hidden_profiles <- profiles
hidden_profiles$person_id$hidden <- text$hidden_user
hidden <- ns$prepare_dataset(ns$refresh_choices(hidden_profiles, text), "hidden-id-test", text)
stopifnot(is.null(hidden$columns$person_id), hidden$confirmation_people == 237L,
          identical(ns$reload_data(path, hidden$columns, text, TRUE, hidden$person_key),
                    expected[names(hidden$columns)]))
ns$clear_review_session(session)
