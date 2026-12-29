# =============================================================================
# Latent measurement of LLM-predicted task difficulty: empirical example
#
# Data
#   157 Human Sciences questions from the Brazilian national exam (ENEM), 2020-2023.
#   Official item parameters (INEP) are included in this file. The question texts are
#   downloaded from https://github.com/yunger7/enem-api.
#
# Ratings
#   5 open LLMs x 5 prompt wordings x 3 repeats for every question (11,775 ratings).
#   The models run on this computer with Ollama. No API key and no payment are needed.
#
# Measurement model (one score for each question i, model m, and prompt wording r)
#   d_imr = gamma_m + lambda_m * theta_i + delta_im + eps_imr
#     delta_im : stable error of model m on question i (the same in every wording)
#     eps_imr  : error that changes across wordings and repeats
#   Repeats are averaged within wording first. The wording is the shared occasion that
#   links the models, so r = 1, ..., 5.
#
# What the file does when it is sourced
#   1. Installs missing R packages.
#   2. Downloads and checks the questions.
#   3. Installs and starts Ollama if needed, and downloads the five models (about 20 GB).
#   4. Collects the ratings. Every question is saved, so an interrupted run continues
#      where it stopped when the file is sourced again.
#   5. Runs all analyses and saves tables and figures in OUT_DIR.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. Settings
# -----------------------------------------------------------------------------
BASE_DIR <- paste0("C:/Users/juyjung/OneDrive - University of Iowa/Research/",
                   "[2026-2] LLM-Predicted Difficulty/Analysis/V2")
OUT_DIR  <- file.path(BASE_DIR, "empirical_results")

MODELS <- c("Llama 3.1 8B" = "llama3.1:8b", "Mistral 7B"  = "mistral:7b",
            "Qwen2.5 7B"   = "qwen2.5:7b",  "Gemma 3 4B"  = "gemma3:4b",
            "Phi-4-mini"   = "phi4-mini")
N_REPEATS   <- 3L        # repeats of each prompt wording
TEMPERATURE <- 1         # sampling temperature
BASE_SEED   <- 20270116L
N_FIRST     <- 10L       # questions rated first by every model, to estimate the total time

INSTALL_OLLAMA <- TRUE   # install Ollama automatically if it is not on this computer
OLLAMA_URL     <- "http://127.0.0.1:11434"

B_SCORE  <- 500L         # bootstrap samples for the score intervals
B_ITEMS  <- 1000L        # bootstrap samples of questions for other intervals
N_FOLDS  <- 10L          # folds for checks with parameters estimated on other questions
N_LINKS  <- 500L         # random anchor sets for linking to the official difficulty

# -----------------------------------------------------------------------------
# 1. Packages and file tools
# -----------------------------------------------------------------------------
packages <- c("httr2", "jsonlite", "openxlsx", "ggplot2")
missing_packages <- packages[!vapply(packages, requireNamespace, NA, quietly = TRUE)]
if (length(missing_packages))
  install.packages(missing_packages, repos = "https://cloud.r-project.org")

# Repeat a file operation when OneDrive or Excel is holding the file
retry <- function(f, what, times = 10) {
  for (k in seq_len(times)) {
    e <- tryCatch({ f(); NULL }, error = function(e) e)
    if (is.null(e)) return(invisible(TRUE))
    Sys.sleep(min(k, 5))
  }
  stop("Could not write ", what, ". Close the file if it is open, then run again.\n",
       conditionMessage(e), call. = FALSE)
}

# -----------------------------------------------------------------------------
# 2. Questions
# -----------------------------------------------------------------------------
# Official parameters: year, position in the blue booklet, INEP item code, key, and the
# discrimination (a), difficulty (b), and guessing (c) parameters
ITEM_TABLE <- "year,position,item_id,answer,irt_a,irt_b,irt_c
2020,46,112017,D,3.53336,1.34087,0.13677
2020,47,111987,A,2.47767,1.82861,0.30933
2020,48,111788,B,2.15838,1.83008,0.13413
2020,49,43978,C,3.11394,1.33811,0.15766
2020,50,84333,B,1.33904,-0.24666,0.20167
2020,52,89808,D,2.10695,0.73908,0.14776
2020,53,112106,D,1.93888,0.76774,0.16887
2020,54,87040,A,3.86355,0.08927,0.13133
2020,55,111912,E,1.63342,3.51778,0.12276
2020,56,112103,D,1.73079,1.00147,0.27
2020,57,111968,B,2.04864,2.07959,0.11925
2020,58,112012,E,1.34049,1.03565,0.19675
2020,59,88041,C,1.30366,1.05118,0.23195
2020,60,87216,E,1.94651,1.07266,0.32936
2020,61,112065,C,1.41212,1.60777,0.2112
2020,62,42444,B,2.20063,1.67407,0.24121
2020,63,15291,B,4.43583,1.68003,0.27045
2020,64,87999,E,3.04125,1.73772,0.29717
2020,66,88307,E,1.28092,-0.03828,0.18724
2020,68,111815,D,2.05053,0.95988,0.14344
2020,69,84269,E,2.31975,1.58949,0.11892
2020,70,35686,E,1.92473,1.50185,0.12074
2020,71,111917,C,1.72233,0.22539,0.22096
2020,72,85290,B,2.14778,2.28546,0.17138
2020,73,95418,C,5.86603,1.02878,0.11527
2020,74,111930,C,2.63281,1.21099,0.28106
2020,75,111919,C,2.83963,1.08367,0.17694
2020,76,63343,B,1.6559,1.87439,0.19625
2020,77,46932,A,2.11017,1.58198,0.23073
2020,78,38675,C,3.98011,0.78922,0.18995
2020,79,111945,D,1.68186,0.1343,0.17621
2020,80,111886,C,1.63725,1.31747,0.18855
2020,81,18425,C,2.11495,1.84337,0.12869
2020,82,96883,A,2.73973,0.99387,0.26428
2020,83,95904,D,2.30836,1.49244,0.2204
2020,84,95948,E,2.20464,1.56358,0.14004
2020,85,98153,B,2.17784,1.21931,0.26503
2020,86,45217,D,3.55293,1.2341,0.18404
2020,87,85886,E,3.71752,1.25879,0.16922
2020,89,96190,D,2.78486,0.55811,0.19808
2020,90,111863,D,1.02714,0.71578,0.17357
2021,46,118049,B,1.54377,0.59033,0.19087
2021,47,86369,A,1.73639,1.33796,0.29641
2021,48,118058,D,2.2169,1.61961,0.16574
2021,49,125655,C,2.36532,0.38656,0.25854
2021,50,125707,B,3.51888,1.67763,0.13429
2021,51,98128,A,0.76584,0.78405,0.01834
2021,52,52843,D,1.80371,1.3784,0.16635
2021,54,96872,C,2.15046,1.07751,0.23671
2021,55,112084,E,3.21414,1.1317,0.10829
2021,56,118206,D,1.90077,1.56953,0.14464
2021,57,87238,D,1.08479,1.43975,0.12871
2021,58,111817,E,1.77083,0.61191,0.09361
2021,59,125885,B,3.46336,0.36928,0.17747
2021,60,111875,B,3.51856,0.89984,0.18464
2021,61,111789,A,1.9399,0.2371,0.14756
2021,62,89649,D,2.49925,1.72549,0.13091
2021,63,111936,B,1.98717,1.20976,0.16546
2021,64,96289,C,2.16518,1.84941,0.13178
2021,65,118135,A,1.60808,-0.32296,0.09046
2021,66,98208,B,2.65063,0.47062,0.1495
2021,67,125722,E,2.36414,1.17248,0.09949
2021,68,111925,E,2.88658,0.55124,0.13869
2021,69,81914,C,1.85709,0.94313,0.1916
2021,70,125732,C,3.34532,0.29978,0.23028
2021,71,96669,A,1.57179,0.86617,0.2021
2021,72,125907,E,2.28342,0.77519,0.16873
2021,73,88342,A,1.63154,1.32755,0.10703
2021,74,112114,B,2.47232,1.18879,0.1676
2021,75,111880,E,2.52898,1.12459,0.15048
2021,76,95822,B,0.86436,3.26888,0.11203
2021,77,125716,A,2.56315,0.92494,0.16284
2021,78,118129,A,3.22966,0.96248,0.14036
2021,79,118012,E,1.52448,2.04577,0.21371
2021,80,88561,C,1.78332,2.10818,0.177
2021,81,95563,B,1.50299,0.57725,0.18681
2021,82,86998,B,1.8994,0.84844,0.2609
2021,83,118059,A,3.04986,0.83936,0.23466
2021,84,111846,B,3.22135,1.15587,0.18835
2021,86,112129,A,1.22,0.04233,0.19344
2021,87,96415,E,2.49173,1.57817,0.16145
2021,88,96369,E,2.56529,1.19286,0.16157
2022,46,140506,D,0.98121,1.34897,0.06218
2022,47,83806,E,1.98269,0.65728,0.08702
2022,48,141322,A,2.8995,-0.42411,0.19356
2022,50,140682,E,1.88815,1.59325,0.13196
2022,51,87207,E,4.79392,1.19623,0.12998
2022,52,88045,D,3.62371,0.51644,0.275
2022,53,140568,A,1.48568,0.87454,0.17248
2022,54,125706,E,0.5628,2.08511,0.00958
2022,55,140631,B,1.57605,2.33974,0.25072
2022,57,141355,A,2.81233,1.85756,0.17604
2022,58,125654,E,1.49576,0.47561,0.01589
2022,59,118066,C,1.933,0.69054,0.17203
2022,60,140429,B,2.16917,0.75171,0.18087
2022,61,141030,E,3.15825,0.30776,0.14196
2022,62,140585,C,2.18434,1.60479,0.16086
2022,63,112145,B,0.47387,2.25057,0.00901
2022,66,140914,C,0.85459,2.13235,0.12367
2022,67,141148,D,3.48759,0.79822,0.18644
2022,69,82962,A,1.7267,1.34237,0.16873
2022,71,44230,A,2.73837,0.8616,0.21624
2022,72,141384,D,3.39376,1.05605,0.15958
2022,73,75825,B,2.34384,0.97017,0.12421
2022,75,140721,E,0.81842,0.92559,0.02544
2022,76,140441,D,1.76207,1.31972,0.21908
2022,77,140550,A,3.5293,0.41127,0.19018
2022,79,140378,A,2.1636,0.57483,0.15916
2022,80,95823,C,1.30094,0.82448,0.0937
2022,81,95739,D,4.24795,0.96273,0.16049
2022,83,141072,B,2.78275,0.64418,0.18557
2022,84,111893,C,0.56617,1.5801,0.03472
2022,85,125944,D,1.69059,0.29126,0.1166
2022,86,96291,C,2.9037,1.66082,0.10307
2022,87,140572,B,2.46583,0.73772,0.17053
2022,88,96516,E,1.96743,2.20588,0.08863
2022,89,140190,C,1.94428,0.27387,0.14788
2022,90,111984,A,1.90716,1.36087,0.22521
2023,47,125687,D,2.40144,0.606,0.21265
2023,48,140453,A,3.06915,0.94872,0.17725
2023,49,140581,E,2.88883,0.67105,0.18912
2023,50,141106,E,3.29734,1.19128,0.15604
2023,51,63635,C,0.71667,1.29861,0.03594
2023,52,140194,A,1.5807,1.18538,0.13863
2023,53,141131,B,2.78931,0.82081,0.25733
2023,54,141136,A,1.22125,2.63782,0.30445
2023,55,48754,A,2.43245,0.67281,0.278
2023,57,125719,E,2.53325,0.6643,0.17011
2023,58,140376,A,2.8641,0.24521,0.19053
2023,59,48747,A,1.70103,0.11476,0.11185
2023,60,141049,D,1.40431,0.08591,0.21032
2023,61,140440,E,2.59177,-0.2033,0.17587
2023,62,141118,C,2.58516,0.39346,0.17772
2023,63,141363,B,3.81637,0.70936,0.15459
2023,64,141113,D,1.20452,0.31781,0.22687
2023,66,140166,A,2.42214,-0.62019,0.09595
2023,67,140499,B,1.53812,0.12887,0.18969
2023,68,118063,C,2.59313,0.08088,0.14645
2023,69,140674,D,1.18697,0.2661,0.22138
2023,70,95744,C,2.88236,0.7685,0.1722
2023,71,140819,A,0.93259,1.90011,0.09391
2023,73,140657,A,1.46885,0.7104,0.193
2023,74,140214,D,1.22847,0.57309,0.22441
2023,75,141383,C,1.74142,-0.55783,0.01877
2023,77,140543,E,0.81816,1.56049,0.23382
2023,78,140430,A,3.07524,1.19358,0.14876
2023,79,140592,B,1.80595,1.97568,0.17809
2023,80,28657,A,1.04981,1.40616,0.22588
2023,81,141350,A,1.97882,2.37904,0.24518
2023,82,125684,B,3.5628,0.50483,0.22204
2023,83,140815,C,1.15078,0.24134,0.01092
2023,84,141123,D,0.76651,1.69321,0.09277
2023,85,140476,D,2.98259,1.04358,0.22825
2023,86,141022,E,3.83368,0.79149,0.11063
2023,87,140468,B,3.81176,0.7442,0.24129
2023,88,141051,A,1.90228,1.5999,0.16847
2023,90,140571,B,2.01758,1.4703,0.23595"

# A fixed version of the source, so that the texts cannot change later
QUESTION_URL <- paste0("https://raw.githubusercontent.com/yunger7/enem-api/",
                       "938c56fbd3b391e03d93316c920a90c3e54842e5/public/%d/questions/%d/details.json")

load_questions <- function() {
  items <- read.csv(text = ITEM_TABLE, stringsAsFactors = FALSE)
  file  <- file.path(OUT_DIR, "questions.rds")
  if (file.exists(file)) {
    q <- readRDS(file)
    if (identical(q$item_id, items$item_id)) return(q)
  }
  message("Downloading ", nrow(items), " questions ...")
  text <- function(x) if (is.null(x)) "" else trimws(gsub("\r", "", x))
  rows <- lapply(seq_len(nrow(items)), function(i) {
    r <- httr2::request(sprintf(QUESTION_URL, items$year[i], items$position[i]))
    r <- httr2::req_retry(httr2::req_timeout(r, 60), max_tries = 5)
    q <- jsonlite::fromJSON(httr2::resp_body_string(httr2::req_perform(r), "UTF-8"),
                            simplifyVector = FALSE)
    o <- vapply(q$alternatives, function(a) text(a$text), "")
    names(o) <- vapply(q$alternatives, function(a) a$letter, "")
    if (!identical(q$correctAlternative, items$answer[i]) || !setequal(names(o), LETTERS[1:5]))
      stop("Question ", items$year[i], "-", items$position[i], " does not match the official key.")
    data.frame(context = text(q$context), stem = text(q$alternativesIntroduction),
               t(o[LETTERS[1:5]]), stringsAsFactors = FALSE)
  })
  q <- cbind(items, do.call(rbind, rows))
  # one option in the source starts with its own letter
  k <- q$year == 2023 & q$position == 75
  q$A[k] <- sub("^A ", "", q$A[k])
  stopifnot(nrow(q) == 157, !anyDuplicated(q$item_id), all(nzchar(as.matrix(q[LETTERS[1:5]]))))
  retry(function() saveRDS(q, file), "questions.rds")
  q
}

# -----------------------------------------------------------------------------
# 3. Prompts
# -----------------------------------------------------------------------------
SYSTEM_PROMPT <- paste("You judge the difficulty of exam questions. The questions are in Portuguese.",
                       "Answer only with the requested JSON.")

# Five wordings of the same request. The question comes first and the wording last,
# because Ollama can then reuse its reading of the question for all 15 requests.
WORDINGS <- c(
  direct     = "How difficult is this question for a typical student who takes this exam?",
  developer  = "Act as an experienced test developer. Judge how difficult this question is for the students who take this exam.",
  teacher    = "Act as an experienced high school teacher in Brazil. Judge how difficult your students would find this question.",
  features   = "Consider the reading passage, the knowledge needed, and how attractive the wrong options are. Then judge how difficult this question is for a typical student who takes this exam.",
  comparison = "Compare this question with the other questions that usually appear on this exam. Judge how difficult it is for a typical student.")
SCALE_TEXT <- "Give a whole number from 0 (extremely easy) to 100 (extremely difficult). Answer in JSON: {\"difficulty\": number}"
STEP <- 1                                   # ratings are whole numbers

make_prompt <- function(q, wording) {
  paste0("Exam question from the Brazilian national high school exam (ENEM), Human Sciences:\n\n",
         q$context, if (nzchar(q$context)) "\n\n", q$stem, "\n\n",
         paste0(LETTERS[1:5], ") ", unlist(q[LETTERS[1:5]]), collapse = "\n"),
         "\n\nCorrect answer: ", q$answer, "\n\n", WORDINGS[[wording]], " ", SCALE_TEXT)
}

# -----------------------------------------------------------------------------
# 4. Ollama
# -----------------------------------------------------------------------------
ollama <- function(path, body = NULL, timeout = 900) {
  r <- httr2::request(paste0(OLLAMA_URL, path))
  r <- httr2::req_options(httr2::req_timeout(r, timeout), noproxy = "127.0.0.1,localhost")
  if (!is.null(body)) r <- httr2::req_body_json(r, body, auto_unbox = TRUE)
  httr2::resp_body_json(httr2::req_perform(r))
}

server_ready <- function()
  !is.null(tryCatch(ollama("/api/version", timeout = 5), error = function(e) NULL))

find_ollama <- function() {
  p <- c(Sys.which("ollama"),
         file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "Ollama", "ollama.exe"),
         file.path(Sys.getenv("ProgramFiles"), "Ollama", "ollama.exe"))
  p <- p[nzchar(p) & file.exists(p)]
  if (length(p)) unname(p[1]) else NULL
}

install_ollama <- function() {
  manual <- "Install Ollama from https://ollama.com/download, then source this file again."
  if (!INSTALL_OLLAMA || .Platform$OS.type != "windows") stop(manual, call. = FALSE)
  message("Installing Ollama (a large download, please wait) ...")
  if (nzchar(Sys.which("winget")))
    try(system2("winget", c("install", "--id", "Ollama.Ollama", "-e", "--silent",
                            "--accept-package-agreements", "--accept-source-agreements")),
        silent = TRUE)
  if (is.null(find_ollama())) {
    exe <- file.path(tempdir(), "OllamaSetup.exe")
    old <- options(timeout = 7200); on.exit(options(old))
    try({
      download.file("https://ollama.com/download/OllamaSetup.exe", exe, mode = "wb")
      system2(exe, c("/VERYSILENT", "/NORESTART"))
    }, silent = TRUE)
  }
  if (is.null(find_ollama())) stop("Automatic installation failed. ", manual, call. = FALSE)
}

start_server <- function() {
  if (server_ready()) return(invisible(TRUE))
  if (is.null(find_ollama())) install_ollama()
  if (!server_ready())
    system2(find_ollama(), "serve", wait = FALSE, stdout = FALSE, stderr = FALSE)
  for (k in 1:60) { if (server_ready()) return(invisible(TRUE)); Sys.sleep(1) }
  stop("Ollama did not start. Open the Ollama app, then source this file again.", call. = FALSE)
}

installed_models <- function() {
  x <- ollama("/api/tags", timeout = 60)$models
  data.frame(tag    = vapply(x, function(m) m$name, ""),
             digest = vapply(x, function(m) substr(m$digest %||% "", 1, 12), ""),
             size   = vapply(x, function(m) m$details$parameter_size %||% "", ""),
             quantization = vapply(x, function(m) m$details$quantization_level %||% "", ""))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
full_tag <- function(x) ifelse(grepl(":", x), x, paste0(x, ":latest"))

prepare_models <- function(tags) {
  start_server()
  for (m in tags[!full_tag(tags) %in% installed_models()$tag]) {
    message("Downloading model ", m, " (2 to 5 GB, no progress bar) ...")
    r <- ollama("/api/pull", list(model = m, stream = FALSE), timeout = 6 * 3600)
    if (!identical(r$status, "success")) stop("Could not download ", m, ": ", r$error)
  }
  x <- installed_models(); x <- x[match(full_tag(tags), x$tag), ]
  x$ollama_version <- ollama("/api/version")$version
  retry(function() write.csv(x, file.path(OUT_DIR, "model_versions.csv"), row.names = FALSE),
        "model_versions.csv")
}

# One rating. Returns NA when the answer is not a number from 0 to 100.
ask_model <- function(tag, prompt, seed) {
  body <- list(
    model = tag, stream = FALSE, keep_alive = "30m",
    messages = list(list(role = "system", content = SYSTEM_PROMPT),
                    list(role = "user", content = prompt)),
    format = list(type = "object",
                  properties = list(difficulty = list(type = "integer", minimum = 0, maximum = 100)),
                  required = I("difficulty")),
    options = list(temperature = TEMPERATURE, seed = seed, num_ctx = 4096, num_predict = 40))
  for (k in 1:5) {
    r <- tryCatch(ollama("/api/chat", body), error = function(e) e)
    if (!inherits(r, "error")) break
    message("No answer from Ollama, trying again: ", conditionMessage(r))
    Sys.sleep(5 * k); start_server()
  }
  if (inherits(r, "error"))
    stop("Ollama stopped. Source this file again to continue from the saved ratings.", call. = FALSE)
  txt <- r$message$content %||% ""
  x <- tryCatch(suppressWarnings(as.numeric(jsonlite::fromJSON(txt)$difficulty)),
                error = function(e) NA_real_)
  if (length(x) != 1 || is.na(x) || x < 0 || x > 100) x <- NA_real_
  list(rating = x, text = substr(gsub("[\r\n\"]+", " ", txt), 1, 200))
}

# -----------------------------------------------------------------------------
# 5. Collection of ratings with saved progress
# -----------------------------------------------------------------------------
rating_file <- function(tag) file.path(OUT_DIR, "ratings", paste0(gsub("[^A-Za-z0-9]+", "_", tag), ".csv"))

# Saved ratings. Damaged lines are ignored, and those questions are rated again.
read_ratings <- function(tag) {
  f <- rating_file(tag)
  if (!file.exists(f) || file.size(f) == 0) return(NULL)
  x <- suppressWarnings(read.csv(f, stringsAsFactors = FALSE, fill = TRUE))
  for (v in c("item_id", "wording", "repeat_id", "rating", "seconds"))
    x[[v]] <- suppressWarnings(as.numeric(x[[v]]))
  x <- x[!is.na(x$item_id) & !is.na(x$repeat_id) & !is.na(x$seconds) & x$model %in% tag, ]
  if (nrow(x)) x[!duplicated(x[c("item_id", "wording", "repeat_id")]), ] else NULL
}

# All 15 ratings of one question by one model
rate_question <- function(q, i, m) {
  g <- expand.grid(repeat_id = seq_len(N_REPEATS), wording = seq_along(WORDINGS))
  t0 <- Sys.time()
  x <- lapply(seq_len(nrow(g)), function(k) {
    p <- make_prompt(q, g$wording[k])
    for (attempt in 1:5) {               # a new seed when the answer is not valid
      seed <- (BASE_SEED + 1e6 * attempt + 1e5 * m + 100 * i + k) %% 2147483647
      a <- ask_model(MODELS[[m]], p, as.integer(seed))
      if (!is.na(a$rating)) break
    }
    data.frame(item_id = q$item_id, model = MODELS[[m]], wording = g$wording[k],
               repeat_id = g$repeat_id[k], rating = a$rating, attempts = attempt,
               seed = as.integer(seed), text = a$text)
  })
  x <- do.call(rbind, x)
  x$seconds <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")) / nrow(g), 3)
  x
}

save_ratings <- function(x, tag) {
  f <- rating_file(tag); old <- read_ratings(tag)
  if (!is.null(old)) x <- rbind(old[!old$item_id %in% x$item_id, ], x)
  # the file is written under a temporary name first, so a crash cannot damage it
  retry(function() {
    tmp <- paste0(f, ".tmp")
    write.csv(x, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (!file.copy(tmp, f, overwrite = TRUE)) stop("file is locked")
    unlink(tmp)
  }, "the ratings")
}

is_complete <- function(tag, items) {
  x <- read_ratings(tag); if (is.null(x)) return(rep(FALSE, length(items)))
  n <- table(factor(x$item_id, items))
  as.vector(n) == length(WORDINGS) * N_REPEATS
}

collect_ratings <- function(Q) {
  dir.create(file.path(OUT_DIR, "ratings"), showWarnings = FALSE)
  done <- sapply(MODELS, is_complete, items = Q$item_id)
  if (all(done)) { message("All ratings are already collected."); return(invisible()) }
  prepare_models(MODELS)

  set.seed(BASE_SEED); ord <- sample(nrow(Q))        # random order of questions
  clock <- function(s) if (s < 5400) sprintf("%.0f minutes", s / 60) else sprintf("%.1f hours", s / 3600)
  run <- function(rows) for (m in seq_along(MODELS)) {
    todo <- rows[!is_complete(MODELS[[m]], Q$item_id)[rows]]
    if (!length(todo)) next
    message(format(Sys.time(), "%H:%M"), "  ", names(MODELS)[m], ": ", length(todo), " questions")
    t0 <- Sys.time()
    for (k in seq_along(todo)) {
      save_ratings(rate_question(Q[todo[k], ], todo[k], m), MODELS[[m]])
      if (k %% 10 == 0 && k < length(todo)) {
        s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
        message(sprintf("%s  %s: %d of %d, about %s left for this model",
                        format(Sys.time(), "%H:%M"), names(MODELS)[m], k, length(todo),
                        clock(s / k * (length(todo) - k))))
      }
    }
    try(ollama("/api/generate", list(model = MODELS[[m]], keep_alive = 0)), silent = TRUE)
  }
  run(ord[seq_len(N_FIRST)])
  left <- vapply(MODELS, function(t) {
    x <- read_ratings(t); mean(x$seconds) * length(WORDINGS) * N_REPEATS *
      sum(!is_complete(t, Q$item_id)) }, 0)
  message("Estimated time for the remaining ratings: ", clock(sum(left)),
          ". You can stop at any time and source this file again later.")
  run(ord)
}

# -----------------------------------------------------------------------------
# 6. Estimators (identical to the simulation study)
# -----------------------------------------------------------------------------
# Statistics used by every estimator
summarize_ratings <- function(Y) {
  d <- dim(Y); N <- d[1]; M <- d[2]; R <- d[3]
  Dbar <- rowMeans(Y, dims = 2)
  C    <- Y - as.vector(Dbar)
  V    <- rowSums(C^2, dims = 2) / (R - 1) / R            # variance of each mean
  Cl   <- matrix(aperm(C, c(1, 3, 2)), N * R, M)          # centered, long format
  list(Y = Y, Dbar = Dbar, V = V, C_long = Cl,
       W = crossprod(Cl) / (N * (R - 1) * R),             # pooled covariance of means
       N = N, M = M, R = R)
}

zscore <- function(x) (x - mean(x)) / sd(x)

initial_theta <- function(Dbar) zscore(rowMeans(scale(Dbar)))

regularize_correlation <- function(R, kappa = 0.02, floor = 1e-5) {
  R <- (1 - kappa) * R + kappa * diag(nrow(R))
  e <- eigen((R + t(R)) / 2, symmetric = TRUE)
  R <- e$vectors %*% (pmax(e$values, floor) * t(e$vectors))
  s <- sqrt(diag(R)); R <- R / outer(s, s); diag(R) <- 1
  R
}

# Residual correlation from centered generations, standardized by fitted SDs
estimate_correlation <- function(dat, s2, kappa = 0.02) {
  Z <- dat$C_long / sqrt(s2)[rep(seq_len(dat$N), dat$R), , drop = FALSE]
  R <- crossprod(Z); s <- sqrt(pmax(diag(R), 1e-12))
  regularize_correlation(R / outer(s, s), kappa)
}

# Solve Sigma_i w_i = lambda for all tasks at once (vectorized Cholesky).
# Sigma_i = D_i R D_i + diag(psi)
gls_weights <- function(lambda, s2, R, psi) {
  N <- nrow(s2); M <- ncol(s2); S <- sqrt(s2)
  L <- vector("list", M * M); id <- function(i, j) (j - 1L) * M + i
  for (j in seq_len(M)) for (i in j:M) {
    a <- R[i, j] * S[, i] * S[, j]
    if (i == j) a <- a + psi[i]
    if (j > 1) for (k in seq_len(j - 1L)) a <- a - L[[id(i, k)]] * L[[id(j, k)]]
    L[[id(i, j)]] <- if (i == j) sqrt(pmax(a, 1e-12)) else a / L[[id(j, j)]]
  }
  u <- matrix(0, N, M)
  for (i in seq_len(M)) {
    a <- rep(lambda[i], N)
    if (i > 1) for (k in seq_len(i - 1L)) a <- a - L[[id(i, k)]] * u[, k]
    u[, i] <- a / L[[id(i, i)]]
  }
  w <- matrix(0, N, M)
  for (i in M:1) {
    a <- u[, i]
    if (i < M) for (k in (i + 1L):M) a <- a - L[[id(k, i)]] * w[, k]
    w[, i] <- a / L[[id(i, i)]]
  }
  info <- pmax(as.vector(w %*% lambda), 1e-10)
  list(w = w / info, se = 1 / sqrt(info))                 # w = scoring weights
}

# Put scores on the reporting scale (mean 0, SD 1) with matching standard errors
finish <- function(x, g, extra = list()) {
  k <- sd(x)
  c(list(theta = (x - mean(x)) / k, se = g$se / k, w = g$w / k), extra)
}

# -----------------------------------------------------------------------------
# 7. Comparison methods
# -----------------------------------------------------------------------------
# 7a. Average of standardized scores. The SE comes from the variation of the
#     composite across generations, with a t critical value.
fit_average <- function(dat) {
  s  <- apply(dat$Dbar, 2, sd); mu <- colMeans(dat$Dbar)
  x  <- rowMeans(sweep(sweep(dat$Dbar, 2, mu), 2, s, "/"))
  cl <- as.vector(dat$C_long %*% (1 / s)) / dat$M
  se <- sqrt(rowSums(matrix(cl^2, dat$N, dat$R)) / (dat$R - 1) / dat$R)
  k  <- sd(x)
  list(theta = (x - mean(x)) / k, se = se / k, crit = qt(.975, dat$R - 1),
       converged = TRUE, n_iter = 1)
}

# 7b. Fixed-weight GLS: one error covariance matrix for all tasks, no stable error
fit_fixed <- function(dat, max_iter = 25, tol = 1e-4) {
  th <- initial_theta(dat$Dbar); conv <- FALSE
  W  <- diag(sqrt(diag(dat$W))) %*% regularize_correlation(cov2cor(dat$W)) %*%
        diag(sqrt(diag(dat$W)))
  for (it in seq_len(max_iter)) {
    if (sum(cov(th, dat$Dbar)) < 0) th <- -th
    b    <- .lm.fit(cbind(1, th), dat$Dbar)$coefficients
    w    <- solve(W, b[2, ]); info <- sum(w * b[2, ])
    x    <- as.vector(sweep(dat$Dbar, 2, b[1, ]) %*% w) / info
    new  <- zscore(x); d <- mean(abs(new - th)); th <- new
    if (d < tol) { conv <- TRUE; break }
  }
  list(theta = th, se = rep(1 / sqrt(info) / sd(x), dat$N), crit = qnorm(.975),
       lambda = b[2, ], gamma = b[1, ], rho = mean(cov2cor(W)[upper.tri(W)]),
       converged = conv, n_iter = it)
}

# 7c. Task-specific GLS with a quadratic variance function and no stable error.
#     variance: "generation" or "residual"
#     floor   : "relative" (5% of the median) or a number (absolute floor)
fit_quadratic <- function(dat, variance = "generation", floor = "relative",
                         max_iter = 25, tol = 1e-4) {
  D <- dat$Dbar; N <- dat$N; M <- dat$M
  measure <- function(th) {
    if (sum(cov(th, D)) < 0) th <- -th
    f   <- .lm.fit(cbind(1, th), D); b <- f$coefficients
    v   <- if (variance == "generation") dat$V else f$residuals^2
    Q   <- cbind(1, th, th^2)
    fit <- Q %*% .lm.fit(Q, v)$coefficients
    fl  <- if (identical(floor, "relative")) pmax(0.05 * apply(v, 2, median), 1e-8)
           else rep(as.numeric(floor), M)
    flm <- matrix(fl, N, M, byrow = TRUE)
    low <- !is.finite(fit) | fit < flm; fit[low] <- flm[low]
    list(th = th, g = b[1, ], l = b[2, ], s2 = fit, floored = mean(low))
  }
  score <- function(p, R) {
    g <- gls_weights(p$l, p$s2, R, rep(0, M))
    list(x = rowSums(g$w * sweep(D, 2, p$g)), se = g$se)
  }
  orient <- function(x) { x <- zscore(x); if (cor(x, rowMeans(scale(D))) < 0) -x else x }

  th <- initial_theta(D); R <- diag(M); conv <- FALSE
  for (it in seq_len(max_iter)) {
    p <- measure(th); Rn <- estimate_correlation(dat, p$s2)
    new <- orient(score(p, Rn)$x)
    d <- mean(abs(new - p$th)); dr <- max(abs(Rn - R)); th <- new; R <- Rn
    if (d < tol && dr < tol) { conv <- TRUE; break }
  }
  p <- measure(th); R <- estimate_correlation(dat, p$s2); s <- score(p, R)
  list(theta = orient(s$x), se = s$se, crit = qnorm(.975), lambda = p$l, gamma = p$g,
       rho = mean(R[upper.tri(R)]), floored = p$floored, converged = conv, n_iter = it)
}

# -----------------------------------------------------------------------------
# 8. Proposed estimator
# -----------------------------------------------------------------------------
# One-factor model for the between-task covariance B = lambda lambda' + diag(psi),
# fitted by unweighted least squares. Needs at least three indicators.
fit_factor <- function(B, max_iter = 1000, tol = 1e-8) {
  M <- nrow(B); if (M < 3) stop("The stable error term needs at least three indicators.")
  off <- B; diag(off) <- 0
  l <- pmax(rowSums(off), 1e-6) / sqrt(max(sum(off), 1e-6))
  for (it in seq_len(max_iter)) {
    old <- l
    for (m in seq_len(M)) l[m] <- sum(off[m, ] * l) / max(sum(l[-m]^2), 1e-10)
    if (max(abs(l - old)) < tol) break
  }
  if (sum(l) < 0) l <- -l
  psi_raw <- diag(B) - l^2
  list(lambda = l, psi = pmax(psi_raw, 0), boundary = mean(psi_raw < 0))
}

# Log-link variance function: gamma quasi-likelihood on a natural cubic spline of
# difficulty. Fitted variances are always positive. Zero observed variances are allowed.
smooth_variance <- function(V, theta, df = 4, step = 0, R = 1, max_iter = 50) {
  N <- nrow(V); vbar <- colMeans(V)
  # minimum variance: 5% of the MEAN variance, or the rounding variance of a rating
  # scale recorded in units of `step` (step^2 / 12) divided by R, whichever is larger
  vmin <- pmax(0.05 * vbar, step^2 / 12 / R, 1e-10)
  Q <- qr.Q(qr(cbind(1, splines::ns(theta, df = df))))
  proj <- function(z) Q %*% crossprod(Q, z)
  Vb   <- matrix(pmax(vbar, vmin), N, ncol(V), byrow = TRUE)
  eta  <- proj(log(V + 0.05 * Vb))
  for (it in seq_len(max_iter)) {
    mu  <- exp(eta)
    new <- proj(eta + pmin((V - mu) / mu, 5))
    new <- pmin(pmax(new, log(Vb) - 8), log(Vb) + 8)
    d   <- max(abs(new - eta)); eta <- new
    if (d < 1e-6) break
  }
  s2 <- exp(eta); Vm <- matrix(vmin, N, ncol(V), byrow = TRUE)
  low <- s2 < Vm; s2[low] <- Vm[low]
  list(s2 = s2, floored = mean(low), eta = eta, vmin = vmin)
}

# linked        : TRUE only if generation r was a shared occasion for all indicators
#                 (for example, the same prompt wording). FALSE sets R = I.
# task_specific : FALSE gives fixed weights with the stable error term.
fit_proposed <- function(dat, linked = TRUE, task_specific = TRUE, step = 0,
                        max_iter = 50, tol = 1e-4) {
  N <- dat$N; M <- dat$M
  W   <- if (linked) dat$W else diag(diag(dat$W))
  fac <- fit_factor(cov(dat$Dbar) - W)
  X   <- sweep(dat$Dbar, 2, colMeans(dat$Dbar))
  R   <- if (linked) regularize_correlation(cov2cor(dat$W)) else diag(M)
  s2  <- matrix(pmax(diag(dat$W), step^2 / 12 / dat$R, 1e-10), N, M, byrow = TRUE)
  g   <- gls_weights(fac$lambda, s2, R, fac$psi); x <- rowSums(g$w * X)
  conv <- TRUE; it <- 1; floored <- 0
  if (task_specific) {
    conv <- FALSE
    for (it in seq_len(max_iter)) {
      sm <- smooth_variance(dat$V, zscore(x), step = step, R = dat$R)
      if (linked) R <- estimate_correlation(dat, sm$s2)
      g  <- gls_weights(fac$lambda, sm$s2, R, fac$psi); new <- rowSums(g$w * X)
      d  <- mean(abs(new - x)); x <- new; floored <- sm$floored
      if (d < tol) { conv <- TRUE; break }
    }
  }
  finish(x, g, list(crit = qnorm(.975), lambda = fac$lambda, gamma = colMeans(dat$Dbar),
                    psi = fac$psi, boundary = fac$boundary, rho = mean(R[upper.tri(R)]),
                    floored = floored, converged = conv, n_iter = it))
}

# -----------------------------------------------------------------------------
# 9. Bootstrap
# -----------------------------------------------------------------------------
# Resamples generations within tasks and refits the whole estimator.
#   linked = TRUE  : all indicators keep the same resampled generations
#   linked = FALSE : each indicator is resampled separately
bootstrap_sd <- function(dat, fitter, B, linked = TRUE) {
  N <- dat$N; M <- dat$M; R <- dat$R; ref <- fitter(dat)$theta
  s1 <- s2 <- numeric(N); ok <- 0
  base <- rep(seq_len(N * M), R)
  for (b in seq_len(B)) {
    idx <- if (linked) matrix(sample.int(R, N * R, TRUE), N, R)[rep(seq_len(N), M), ]
           else matrix(sample.int(R, N * M * R, TRUE), N * M, R)
    Yb  <- array(dat$Y[base + N * M * (as.vector(idx) - 1)], c(N, M, R))
    th  <- tryCatch(fitter(summarize_ratings(Yb))$theta, error = function(e) NULL)
    if (is.null(th) || anyNA(th)) next
    if (cor(th, ref) < 0) th <- -th
    s1 <- s1 + th; s2 <- s2 + th^2; ok <- ok + 1
  }
  if (ok < 2) stop("Too few successful bootstrap samples.")
  sqrt(pmax(s2 - s1^2 / ok, 0) / (ok - 1)) * sqrt(R / (R - 1))
}

# Proposed method: generation error from the bootstrap plus stable error from the
# model (resampling cannot show stable error), with Satterthwaite t critical values.
fit_proposed_boot <- function(dat, B, linked = TRUE, fit = fit_proposed(dat, linked = linked),
                              step = 0) {
  v_gen <- bootstrap_sd(dat, function(z) fit_proposed(z, linked = linked, step = step),
                        B, linked)^2
  v_stb <- as.vector(fit$w^2 %*% fit$psi)
  fit$se   <- sqrt(v_gen + v_stb)
  fit$crit <- qt(.975, (dat$R - 1) * (v_gen + v_stb)^2 / pmax(v_gen^2, 1e-20))
  fit
}

# -----------------------------------------------------------------------------
# 10. Data for the analyses
# -----------------------------------------------------------------------------
# Y5 : one value for each question, model, and wording (mean of the repeats)
# Y15: all 15 ratings as separate generations (used only to show what happens when
#      repeats of the same wording are counted as new information)
# For each model, the mean of each wording is removed, because a wording that raises all
# ratings equally says nothing about differences between questions. Ratings are then
# divided by the SD of the model's question means, so that all models share one unit.
prepare_data <- function(Q) {
  long <- do.call(rbind, lapply(MODELS, read_ratings))
  K <- length(WORDINGS); S <- N_REPEATS
  A <- array(NA_real_, c(nrow(Q), length(MODELS), K, S))
  A[cbind(match(long$item_id, Q$item_id), match(long$model, MODELS), long$wording,
          long$repeat_id)] <- long$rating

  cell <- rowMeans(A, dims = 3, na.rm = TRUE)              # question x model x wording
  sd_item <- apply(rowMeans(cell, dims = 2, na.rm = TRUE), 2, sd, na.rm = TRUE)
  quality <- data.frame(
    model = names(MODELS), tag = unname(MODELS),
    valid = apply(!is.na(A), 2, mean), complete_questions = colSums(rowSums(is.na(cell), dims = 2) == 0),
    mean = apply(A, 2, mean, na.rm = TRUE), sd_all = apply(A, 2, sd, na.rm = TRUE),
    sd_question_means = sd_item,
    different_values = apply(A, 2, function(x) length(unique(x[!is.na(x)]))),
    multiple_of_5 = apply(A, 2, function(x) mean(x %% 5 == 0, na.rm = TRUE)),
    no_variation_across_wordings = apply(cell, 2, function(x) mean(apply(x, 1, sd) == 0, na.rm = TRUE)),
    seconds_per_rating = tapply(long$seconds, factor(long$model, MODELS), mean)[MODELS],
    row.names = NULL)
  quality$used <- quality$complete_questions >= 0.9 * nrow(Q) & sd_item > 1e-8
  use <- which(quality$used)
  if (any(!quality$used))
    warning("Not used because of missing or constant ratings: ",
            paste(quality$model[!quality$used], collapse = ", "), call. = FALSE)
  if (length(use) < 3) stop("The stable error term needs at least three usable models.")

  keep <- rowSums(is.na(cell[, use, , drop = FALSE])) == 0
  A <- A[keep, use, , , drop = FALSE]; cell <- cell[keep, use, , drop = FALSE]
  # a missing repeat is replaced with the mean of its wording (used only in Y15)
  A <- ifelse(is.na(A), as.vector(cell), A)
  N <- dim(A)[1]; M <- dim(A)[2]

  center <- apply(cell, c(2, 3), mean)                     # model x wording means
  scale_m <- apply(rowMeans(cell, dims = 2), 2, sd)
  std <- function(x) (x - rep(as.vector(center), each = N)) / rep(scale_m, each = N)
  Y4  <- array(std(A), dim(A))
  list(Q = Q[keep, ], b = Q$irt_b[keep], names = names(MODELS)[use], quality = quality,
       raw = A, Y4 = Y4, scale = scale_m,
       d5  = summarize_ratings(array(std(cell), dim(cell))),
       d15 = summarize_ratings(array(aperm(Y4, c(1, 2, 4, 3)), c(N, M, K * S))),
       step5 = STEP / scale_m / sqrt(S), step15 = STEP / scale_m)
}

# -----------------------------------------------------------------------------
# 11. Scores and variance components
# -----------------------------------------------------------------------------
METHOD_LABELS <- c(average = "Average", fixed = "Fixed-weight GLS",
                   fixed_stable = "Fixed-weight GLS + stable error",
                   quadratic = "Quadratic GLS", quadratic_15 = "Quadratic GLS, 15 ratings",
                   proposed = "Proposed", proposed_boot = "Proposed, bootstrap interval")

fit_all <- function(D) {
  p <- fit_proposed(D$d5, step = D$step5)
  f <- list(average = fit_average(D$d5), fixed = fit_fixed(D$d5),
            fixed_stable = fit_proposed(D$d5, task_specific = FALSE, step = D$step5),
            quadratic = fit_quadratic(D$d5), quadratic_15 = fit_quadratic(D$d15), proposed = p,
            proposed_boot = fit_proposed_boot(D$d5, B_SCORE, TRUE, p, step = D$step5))
  # the same direction for all methods: higher = more difficult
  lapply(f, function(x) { if (cor(x$theta, f$average$theta) < 0) x$theta <- -x$theta; x })
}

subset_data <- function(d, i) summarize_ratings(d$Y[i, , , drop = FALSE])
interval <- function(x) quantile(x, c(.025, .975), na.rm = TRUE, names = FALSE)

variance_components <- function(D, fit) {
  M <- D$d5$M; S <- N_REPEATS; K <- D$d5$R
  cell_mean <- rowMeans(D$Y4, dims = 3)
  v_rep  <- apply((D$Y4 - as.vector(cell_mean))^2, 2, sum) / (D$d5$N * K * (S - 1))
  v_gen  <- diag(D$d5$W) * K                         # one wording, mean of its repeats
  v_word <- pmax(v_gen - v_rep / S, 0)
  B <- replicate(B_ITEMS, {
    f <- tryCatch(fit_proposed(subset_data(D$d5, sample.int(D$d5$N, replace = TRUE)),
                               step = D$step5), error = function(e) NULL)
    if (is.null(f)) rep(NA_real_, 2 * M + 1) else c(f$lambda, sqrt(f$psi), f$rho) })
  ci <- apply(B, 1, interval)
  p <- fit$proposed
  list(models = data.frame(
         model = D$names, loading = p$lambda, loading_low = ci[1, 1:M], loading_high = ci[2, 1:M],
         stable_sd = sqrt(p$psi), stable_low = ci[1, M + 1:M], stable_high = ci[2, M + 1:M],
         wording_sd = sqrt(v_word), repeat_sd = sqrt(v_rep),
         share_difficulty = p$lambda^2 / (p$lambda^2 + p$psi + v_word + v_rep),
         share_stable     = p$psi      / (p$lambda^2 + p$psi + v_word + v_rep),
         share_wording    = v_word     / (p$lambda^2 + p$psi + v_word + v_rep),
         share_repeat     = v_rep      / (p$lambda^2 + p$psi + v_word + v_rep),
         sd_in_rating_points = D$scale),
       rho = c(estimate = p$rho, low = ci[1, 2 * M + 1], high = ci[2, 2 * M + 1]))
}

# -----------------------------------------------------------------------------
# 12. Does the model describe the uncertainty? Split-model check
# -----------------------------------------------------------------------------
# The models are divided into two groups in every possible way, and each group scores
# every question. If the intervals are honest, 95% of the differences between the two
# scores lie within 1.96 standard errors of zero. All parameters are estimated on other
# questions. The check does not use the official difficulty.
predict_log <- function(V, th, th_new, step, R) {
  s <- smooth_variance(V, th, step = step, R = R)
  B <- splines::ns(th, df = 4)
  z <- pmin(pmax(th_new, min(th)), max(th))
  p <- exp(cbind(1, predict(B, z)) %*% qr.coef(qr(cbind(1, B)), s$eta))
  matrix(pmax(p, rep(s$vmin, each = length(z))), length(z))
}
predict_quadratic <- function(V, th, th_new) {
  p <- cbind(1, th_new, th_new^2) %*% qr.coef(qr(cbind(1, th, th^2)), V)
  matrix(pmax(p, rep(pmax(0.05 * apply(V, 2, median), 1e-8), each = length(th_new))), length(th_new))
}

# Loadings, centered data, and error covariances for test questions
parameters <- function(method, tr, te, step) {
  M <- tr$M; n <- te$N; X <- sweep(te$Dbar, 2, colMeans(tr$Dbar)); same <- function(v) matrix(v, n, M, byrow = TRUE)
  if (method == "fixed") {
    f <- fit_fixed(tr); W <- tr$W
    return(list(X = sweep(te$Dbar, 2, f$gamma), l = f$lambda, s2 = same(diag(W)),
                R = regularize_correlation(cov2cor(W)), psi = rep(0, M)))
  }
  if (method == "fixed_stable") {
    f <- fit_proposed(tr, task_specific = FALSE, step = step)
    return(list(X = X, l = f$lambda, s2 = same(pmax(diag(tr$W), step^2 / 12 / tr$R)),
                R = regularize_correlation(cov2cor(tr$W)), psi = f$psi))
  }
  quad <- method != "proposed"
  f <- if (quad) fit_quadratic(tr) else fit_proposed(tr, step = step)
  if (sum(cov(f$theta, tr$Dbar)) < 0) f$theta <- -f$theta
  s2_at <- function(z) if (quad) predict_quadratic(tr$V, f$theta, z)
                       else predict_log(tr$V, f$theta, z, step, tr$R)
  R <- estimate_correlation(tr, s2_at(f$theta))
  psi <- if (quad) rep(0, M) else f$psi
  if (quad) X <- sweep(te$Dbar, 2, f$gamma)
  # scale of the raw scores in the training questions
  raw <- function(g, X) rowSums(g$w * X)
  Xtr <- sweep(tr$Dbar, 2, if (quad) f$gamma else colMeans(tr$Dbar))
  x0  <- raw(gls_weights(f$lambda, s2_at(f$theta), R, psi), Xtr); m0 <- mean(x0); s0 <- sd(x0)
  z <- (raw(gls_weights(f$lambda, same(colMeans(tr$V)), R, psi), X) - m0) / s0
  for (k in 1:10) z <- (raw(gls_weights(f$lambda, s2_at(z), R, psi), X) - m0) / s0
  list(X = X, l = f$lambda, s2 = s2_at(z), R = R, psi = psi)
}

split_check <- function(D) {
  N <- D$d5$N; M <- D$d5$M
  set.seed(BASE_SEED + 1); fold <- sample(rep_len(seq_len(N_FOLDS), N))
  groups <- combn(M, M %/% 2, simplify = FALSE)
  if (M %% 2 == 0) groups <- Filter(function(g) 1 %in% g, groups)
  methods <- setdiff(names(METHOD_LABELS), "proposed_boot")
  out <- lapply(methods, function(me) {
    d <- if (me == "quadratic_15") D$d15 else D$d5
    Z <- matrix(NA_real_, N, length(groups)); L <- Z
    for (k in seq_len(N_FOLDS)) {
      i <- which(fold == k); tr <- subset_data(d, -i); te <- subset_data(d, i)
      if (me == "average") {
        s <- apply(tr$Dbar, 2, sd); mu <- colMeans(tr$Dbar)
        half <- function(g, x) rowMeans(sweep(sweep(x$Dbar[, g, drop = FALSE], 2, mu[g]), 2, s[g], "/"))
        gen  <- function(g, x, k) as.vector(x$C_long[, g, drop = FALSE] %*% (1 / s[g])) / length(g) / k
      } else p <- parameters(me, tr, te, D$step5)
      for (j in seq_along(groups)) {
        a <- groups[[j]]; b <- setdiff(seq_len(M), a)
        if (me == "average") {
          ka <- sd(half(a, tr)); kb <- sd(half(b, tr))
          diff <- half(a, te) / ka - half(b, te) / kb
          e  <- gen(a, te, ka) - gen(b, te, kb)
          se <- sqrt(rowSums(matrix(e^2, te$N, te$R)) / (te$R - 1) / te$R)
          crit <- qt(.975, te$R - 1)
        } else {
          w <- function(g) {
            W <- matrix(0, te$N, M)
            W[, g] <- gls_weights(p$l[g], p$s2[, g, drop = FALSE], p$R[g, g, drop = FALSE], p$psi[g])$w
            W
          }
          u <- w(a) - w(b); us <- u * sqrt(p$s2)
          diff <- rowSums(u * p$X)
          se   <- sqrt(rowSums((us %*% p$R) * us) + as.vector(u^2 %*% p$psi)); crit <- qnorm(.975)
        }
        Z[i, j] <- diff / se; L[i, j] <- abs(diff) <= crit * se
      }
    }
    h <- rowMeans(L)
    data.frame(method = me, coverage = mean(h), low = max(0, mean(h) - 1.96 * sd(h) / sqrt(N)),
               high = min(1, mean(h) + 1.96 * sd(h) / sqrt(N)), sd_of_z = sqrt(mean(Z^2)))
  })
  do.call(rbind, out)
}

# -----------------------------------------------------------------------------
# 13. Comparison with the official difficulty
# -----------------------------------------------------------------------------
official_comparison <- function(D, fit) {
  b <- D$b; N <- length(b)
  set.seed(BASE_SEED + 2)
  boot <- replicate(B_ITEMS, sample.int(N, replace = TRUE))
  anchors <- replicate(N_LINKS, sample.int(N, round(N / 5)))
  rb <- sapply(fit, function(f) apply(boot, 2, function(i) cor(f$theta[i], b[i])))
  rows <- lapply(names(fit), function(m) {
    th <- fit[[m]]$theta; se <- fit[[m]]$se; crit <- rep_len(fit[[m]]$crit, N)
    link <- apply(anchors, 2, function(a) {           # mean-sigma linking, as in the simulation
      A <- sd(b[a]) / sd(th[a]); B <- mean(b[a]) - A * mean(th[a]); n <- length(a)
      z <- (th - mean(th[a])) / sd(th[a]); r <- cor(th[a], b[a])
      lv <- var(b[a]) * (1 - r) / n * (2 + (1 + r) * z^2)
      e <- (A * th + B - b)[-a]
      c(sqrt(mean(e^2)), mean(abs(e) <= (crit * sqrt((A * se)^2 + lv))[-a])) })
    d <- interval(rb[, m] - rb[, "average"]); ci <- interval(rb[, m])
    data.frame(method = m, r = cor(th, b), r_low = ci[1], r_high = ci[2],
               spearman = cor(th, b, method = "spearman"),
               r_minus_average = cor(th, b) - cor(fit$average$theta, b), diff_low = d[1], diff_high = d[2],
               rmse_after_linking = mean(link[1, ]), coverage_of_official = mean(link[2, ]),
               mean_se = mean(se), median_width = median(2 * crit * se),
               reliability = 1 - mean(se^2), r_with_proposed = cor(th, fit$proposed$theta))
  })
  do.call(rbind, rows)
}

model_summary <- function(D) {
  x <- rowMeans(D$raw, dims = 2); b <- D$b; yr <- D$Q$year
  set.seed(BASE_SEED + 3); boot <- replicate(B_ITEMS, sample.int(length(b), replace = TRUE))
  do.call(rbind, lapply(seq_along(D$names), function(m) {
    ci <- interval(apply(boot, 2, function(i) suppressWarnings(cor(x[i, m], b[i]))))
    data.frame(model = D$names[m], mean_rating = mean(x[, m]), sd_rating = sd(x[, m]),
               r_official = cor(x[, m], b), r_low = ci[1], r_high = ci[2],
               spearman = cor(x[, m], b, method = "spearman"),
               t(vapply(split(seq_along(b), paste0("r_", yr)), function(i) cor(x[i, m], b[i]), 0)))
  }))
}

# -----------------------------------------------------------------------------
# 14. Error along the difficulty scale, pairing, and comparison with the simulation
# -----------------------------------------------------------------------------
# slope     : change in the log error variance for one SD of difficulty. Slopes with
#             different signs mean that the models are precise in different ranges.
# gain_*    : reduction in gamma deviance on other questions, compared with a constant
#             variance. Values above 0 mean that the function describes the errors better.
variance_functions <- function(D, fit) {
  V <- D$d5$V; th <- fit$proposed$theta; N <- D$d5$N; M <- D$d5$M; R <- D$d5$R
  slope <- function(i) {
    e <- smooth_variance(V[i, , drop = FALSE], th[i], df = 1, step = D$step5, R = R)$eta
    k <- c(which.min(th[i]), which.max(th[i])); (e[k[2], ] - e[k[1], ]) / diff(th[i][k]) }
  set.seed(BASE_SEED + 4)
  ci <- apply(replicate(B_ITEMS, slope(sample.int(N, replace = TRUE))), 1, interval)
  set.seed(BASE_SEED + 5); fold <- sample(rep_len(seq_len(N_FOLDS), N))
  P <- list(constant = V, quadratic = V, log = V)
  for (k in seq_len(N_FOLDS)) {
    i <- which(fold == k)
    P$constant[i, ]  <- rep(colMeans(V[-i, ]), each = length(i))
    P$quadratic[i, ] <- predict_quadratic(V[-i, ], th[-i], th[i])
    P$log[i, ]       <- predict_log(V[-i, ], th[-i], th[i], D$step5, R)
  }
  dev <- lapply(P, function(m) 2 * colMeans(V / m + log(m)))
  s2 <- smooth_variance(V, th, step = D$step5, R = R)$s2 * R
  list(table = data.frame(model = D$names, slope = slope(seq_len(N)), slope_low = ci[1, ], slope_high = ci[2, ],
                          smallest_sd = sqrt(apply(s2, 2, min)), largest_sd = sqrt(apply(s2, 2, max)),
                          gain_quadratic = dev$constant - dev$quadratic, gain_log = dev$constant - dev$log),
       curves = data.frame(theta = rep(th, M), sd = sqrt(as.vector(s2)), model = rep(D$names, each = N)))
}

pairing_check <- function(D) {
  up <- function(C) mean(cov2cor(crossprod(C))[upper.tri(diag(ncol(C)))])
  rho <- function(d) up(d$C_long)
  set.seed(BASE_SEED + 6)
  shuffled <- replicate(200, {
    Y <- D$d5$Y; for (m in seq_len(D$d5$M)) for (i in seq_len(D$d5$N)) Y[i, m, ] <- Y[i, m, sample.int(D$d5$R)]
    rho(summarize_ratings(Y)) })
  E <- D$Y4 - as.vector(rowMeans(D$Y4, dims = 3))
  E <- matrix(aperm(E, c(1, 3, 4, 2)), ncol = D$d5$M)
  data.frame(pairing = c("Same prompt wording (shared occasion)", "Wordings in random order",
                         "Repeats of the same wording (no shared occasion)"),
             mean_error_correlation = c(rho(D$d5), mean(shuffled), up(E)))
}

simulation_comparison <- function(D, vc) {
  x <- vc$models; r <- function(v) sprintf("%.2f to %.2f", min(v), max(v))
  gen <- sqrt(diag(D$d5$W) * D$d5$R)
  data.frame(
    quantity = c("Questions (N)", "Indicators (M)", "Generations (R)", "Loading",
                 "Generation error SD divided by loading", "Stable error SD divided by loading",
                 "Error correlation between indicators"),
    simulation = c("100, 500, 1000", "3, 4, 6", "5 to 100", "0.60 to 1.20", "0.83 to 1.67 (average difficulty)",
                   "0, or 0.25 to 0.50", "0, .50"),
    empirical = c(D$d5$N, D$d5$M, D$d5$R, r(x$loading), r(gen / x$loading), r(x$stable_sd / x$loading),
                  sprintf("%.2f", vc$rho["estimate"])))
}

# -----------------------------------------------------------------------------
# 15. Figures
# -----------------------------------------------------------------------------
make_figures <- function(D, fit, split, acc, ms, vf) {
  library(ggplot2)
  look <- theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(), legend.position = "bottom",
          plot.background = element_rect(fill = "white", colour = NA))
  save <- function(p, name, h = 4.6) for (ext in c("png", "pdf"))
    retry(function() suppressMessages(ggsave(file.path(OUT_DIR, paste0(name, ".", ext)), p + look,
                                             width = 7.5, height = h, dpi = 300)), name)
  blue <- "#257de0"; grey <- "#666666"
  lab  <- function(m) factor(METHOD_LABELS[m], rev(METHOD_LABELS))

  save(ggplot(split, aes(coverage, lab(method))) +
         geom_vline(xintercept = .95, linetype = 2, colour = grey) +
         geom_errorbar(aes(xmin = low, xmax = high), width = .2, colour = blue, orientation = "y") +
         geom_point(size = 2.8, colour = blue) +
         labs(x = "Share of split-model differences inside the 95% interval", y = NULL),
       "Figure_1_split_model_check", 3.6)

  save(ggplot(vf$curves, aes(theta, sd, colour = model, linetype = model)) + geom_line(linewidth = .8) +
         scale_colour_manual(values = c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac"), name = NULL) +
         scale_linetype_discrete(name = NULL) + guides(colour = guide_legend(nrow = 2)) +
         expand_limits(y = 0) +
         labs(x = "Estimated difficulty", y = "Error SD of one wording"), "Figure_2_error_by_difficulty")

  p <- fit$proposed_boot; crit <- rep_len(p$crit, length(D$b))
  save(ggplot(data.frame(b = D$b, th = p$theta, lo = p$theta - crit * p$se, hi = p$theta + crit * p$se),
              aes(b, th)) + geom_linerange(aes(ymin = lo, ymax = hi), colour = "#a9c9ee") +
         geom_point(size = 1.6, colour = blue) +
         labs(x = "Official difficulty (IRT b)", y = "LLM-based difficulty with 95% interval"),
       "Figure_3_official_difficulty")

  k <- acc$method %in% c("average", "fixed", "fixed_stable", "quadratic", "proposed")
  d <- rbind(data.frame(name = ms$model, ms[c("r_official", "r_low", "r_high")], type = "One model"),
             data.frame(name = METHOD_LABELS[acc$method[k]], r_official = acc$r[k], r_low = acc$r_low[k],
                        r_high = acc$r_high[k], type = "Combined score"))
  d$name <- factor(d$name, rev(d$name))
  save(ggplot(d, aes(r_official, name, colour = type, shape = type)) +
         geom_vline(xintercept = 0, colour = grey) +
         geom_errorbar(aes(xmin = r_low, xmax = r_high), width = .2, orientation = "y") + geom_point(size = 2.8) +
         scale_colour_manual(values = c("One model" = "#f47230", "Combined score" = blue), name = NULL) +
         scale_shape_discrete(name = NULL) +
         labs(x = "Correlation with official difficulty (95% interval)", y = NULL),
       "Figure_4_correlations")
}

# -----------------------------------------------------------------------------
# 16. Run
# -----------------------------------------------------------------------------
analyze <- function(Q) {
  message("Running the analyses ...")
  set.seed(BASE_SEED)
  D   <- prepare_data(Q)
  fit <- fit_all(D)
  vc  <- variance_components(D, fit)
  sp  <- split_check(D)
  acc <- official_comparison(D, fit)
  ms  <- model_summary(D)
  vf  <- variance_functions(D, fit)

  R <- cor(D$d5$Dbar); dimnames(R) <- list(D$names, D$names)
  if (min(R) < 0 || min(vc$models$loading) < .2)
    warning("At least one model agrees weakly with the others. Look at Model_correlations ",
            "and the loadings before you interpret the scores.", call. = FALSE)
  if (!all(vapply(fit[c("fixed", "quadratic", "quadratic_15", "proposed")], `[[`, NA, "converged")))
    message("Note: a method did not converge. See the Convergence sheet.")

  scores <- data.frame(D$Q[c("item_id", "year", "position", "irt_a", "irt_b", "irt_c")],
                       setNames(as.data.frame(rowMeans(D$raw, dims = 2)), paste("Mean rating", D$names)),
                       sapply(fit, `[[`, "theta"), setNames(as.data.frame(sapply(fit, `[[`, "se")),
                                                            paste0("se_", names(fit))),
                       check.names = FALSE)
  tabs <- list(
    Notes = data.frame(sheet = c("Data_quality", "Model_summary", "Model_correlations", "Variance_components",
        "Error_correlation", "Split_model_check", "Official_difficulty", "Variance_functions",
        "Simulation_vs_data", "Convergence", "Scores"),
      content = c("Valid answers, spread, and rounding of the ratings of each model",
        "Mean rating of each model and its correlation with the official difficulty, overall and by year",
        "Correlations between the question means of the models",
        "Loadings, stable error, wording error, and repeat error (in SDs of the question means)",
        "Correlation of errors between models for different ways of pairing the ratings",
        "Share of split-model differences inside the 95% interval (target .95); parameters from other questions",
        "Accuracy of each method. Coverage of the official difficulty is expected to be low, because the intervals do not include errors that all LLMs share",
        "Change in error along the difficulty scale; gain above 0 = better than a constant variance on other questions",
        "Simulation settings next to the values estimated here",
        "Convergence of the iterative methods", "Scores and standard errors of all questions")),
    Data_quality = D$quality, Model_summary = ms,
    Model_correlations = data.frame(model = D$names, R, check.names = FALSE, row.names = NULL),
    Variance_components = vc$models,
    Error_correlation = rbind(pairing_check(D), data.frame(
      pairing = sprintf("Proposed method, estimate (95%% interval %.2f to %.2f)", vc$rho["low"], vc$rho["high"]),
      mean_error_correlation = unname(vc$rho["estimate"]))),
    Split_model_check = sp, Official_difficulty = acc, Variance_functions = vf$table,
    Simulation_vs_data = simulation_comparison(D, vc),
    Convergence = data.frame(method = names(fit), converged = vapply(fit, `[[`, NA, "converged"),
                             iterations = vapply(fit, `[[`, 0, "n_iter")),
    Scores = scores)
  tabs <- lapply(tabs, function(x) { row.names(x) <- NULL
    k <- vapply(x, is.double, NA); x[k] <- lapply(x[k], round, 4); x })

  retry(function() openxlsx::write.xlsx(tabs, file.path(OUT_DIR, "empirical_tables.xlsx"), overwrite = TRUE),
        "empirical_tables.xlsx")
  retry(function() write.csv(do.call(rbind, lapply(unname(MODELS), read_ratings)),
                             file.path(OUT_DIR, "all_ratings.csv"), row.names = FALSE), "all_ratings.csv")
  retry(function() saveRDS(list(data = D, fit = fit, tables = tabs), file.path(OUT_DIR, "empirical_results.rds")),
        "empirical_results.rds")
  tryCatch(make_figures(D, fit, sp, acc, ms, vf), error = function(e) message("Figures failed: ", conditionMessage(e)))
  retry(function() writeLines(c(paste("Finished:", format(Sys.time())),
      sprintf("Questions: %d  Models: %d  Wordings: %d  Repeats: %d  Temperature: %s  Seed: %d",
              D$d5$N, D$d5$M, D$d5$R, N_REPEATS, TEMPERATURE, BASE_SEED), "", "System prompt:", SYSTEM_PROMPT,
      "", "Prompt for the first question with the first wording:", make_prompt(D$Q[1, ], 1), "",
      "Wordings:", paste0(names(WORDINGS), ": ", WORDINGS), "", capture.output(sessionInfo())),
    file.path(OUT_DIR, "run_information.txt"), useBytes = TRUE), "run_information.txt")

  message("\nSplit-model check (target .95)"); print(tabs$Split_model_check, row.names = FALSE)
  message("\nCorrelation with the official difficulty")
  print(tabs$Official_difficulty[c("method", "r", "r_low", "r_high", "rmse_after_linking")], row.names = FALSE)
  message("\nFinished. Results are in:\n", OUT_DIR)
  invisible(tabs)
}

main <- function() {
  if (!dir.exists(BASE_DIR)) stop("Folder not found: ", BASE_DIR, call. = FALSE)
  dir.create(OUT_DIR, showWarnings = FALSE)
  Q <- load_questions()
  collect_ratings(Q)
  analyze(Q)
}

results <- main()
