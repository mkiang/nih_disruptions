## 25_classify_flagged.R ----
## 
## READ THIS BEFORE RUNNING!!
##
## Deploy the validated Sonnet classifier over all remaining grants (via the
## data/classify_batchlist.parquet file). This results in one topic assignment
## per grant. Sonnet is fairly inexpensive (token-wise) so this is made to
## be submitted out to multiple workers using one worker per batch_id. The
## MAX_BATCHES caps the number of batches per worker so you can throttle
## according to your API usage. Workers will automatically resume job but
## again I HAVE NOT TESTED WHAT HAPPENS IF YOU ADD MORE GRANTS (!!). In theory,
## it should be fine. 
## 
## In rare instances, we will trigger a biosecurity protocol and Sonnet will
## refuse to classify a grant. In that case, the grant goes to a 3 model 
## panel and majority wins.
##
## Privacy: Similar to the other file, I try to make it so only public 
## information is transmitted in the actual content request. To remove
## your PII/email/etc from outgoing requests, set your search strings in 
## ./code/secrets.R. 
## 
## ## AI Use: Claude Opus 4.8 was used to help me sort out all the API requests
## and to write the coder function. 
##
## Usage:  N_WORKERS=<n> WORKER_ID=<k> MAX_BATCHES=<m>
##         Rscript code/25_classify_flagged.R
##         final consolidation: N_WORKERS=1 Rscript code/25_classify_flagged.R
##
## Input:  data/classify_batchlist.parquet
##         data/quarantine_unparseable.csv
##         data/cohort_flagged.parquet
##         data_raw/llm_coding_full/partial_*.csv
## Output: data_raw/llm_coding_full/partial_w<k>.csv
##         data_raw/llm_coding_full/<date>/w<k>/{batch_*.txt, manifest.json}
##         data/topic_labels.parquet

## Imports ----
library(dplyr)
library(stringr)
library(jsonlite)
library(readr)
library(here)
library(arrow)
library(purrr)
library(fs)
source(here::here("code", "utils.R"))

## Options ----
NW <- max(1L, as.integer(Sys.getenv("N_WORKERS", "1")))
WID <- as.integer(Sys.getenv("WORKER_ID", "0"))
MB <- as.integer(Sys.getenv("MAX_BATCHES", "0"))
THROTTLE <- as.numeric(Sys.getenv("THROTTLE_SEC", "0"))
DATE <- format(Sys.Date(), "%Y%m%d")

## Constants ----
MODEL <- "sonnet"
VALID <- c("not_on_topic", "borderline", "on_topic")
SEVERITY <- c(not_on_topic = 0L, borderline = 1L, on_topic = 2L)
FALLBACK <- list(
    list(id = "claude_haiku", backend = "claude", model = "haiku"),
    list(id = "codex_gpt55", backend = "codex", model = "gpt-5.5"),
    list(id = "codex_gpt54", backend = "codex", model = "gpt-5.4")
)
BASE <- here::here("data_raw", "llm_coding_full")
RAW_DIR <- fs::path(BASE, DATE, sprintf("w%d", WID))
PARTIAL <- fs::path(BASE, sprintf("partial_w%d.csv", WID))
OUT_FINAL <- here::here("data", "topic_labels.parquet")
QFILE <- here::here("data", "quarantine_unparseable.csv")
SCR <- fs::file_temp(pattern = "clsf_")
CT_CHR <- readr::cols(.default = readr::col_character())

## Infrastructure ----
fs::dir_create(BASE)
fs::dir_create(RAW_DIR)
fs::dir_create(SCR)

## PII check
PII <- character(0)
if (fs::file_exists(here::here("code", "secrets.R"))) {
    source(here::here("code", "secrets.R"))
}
if (!exists("PII") || is.null(PII)) {
    PII <- character(0)
}
PII <- as.character(PII)
PII <- PII[nzchar(PII)]

## codex output schema (object with a labels array) + system prompt file.
schema_file <- fs::path(SCR, "schema.json")
readr::write_lines(r"({"type":"object","additionalProperties":false,
 "properties":{"labels":{"type":"array","items":{"type":"object","additionalProperties":false,
   "properties":{"row_id":{"type":"string"},
     "label":{"type":"string","enum":["on_topic","borderline","not_on_topic"]},
     "rationale":{"type":"string"}},
   "required":["row_id","label","rationale"]}}},
 "required":["labels"]})", schema_file)
sys_file <- fs::path(SCR, "sysprompt.txt")
readr::write_lines(CLASSIFY_SYS, sys_file)

## Data ----
BL <- arrow::read_parquet(here::here("data", "classify_batchlist.parquet"))
view <- BL |>
    dplyr::select(row_id, category, matched_terms, n_matched, title, abstract)

SKIP_SONNET <- if (fs::file_exists(QFILE)) {
    q <- readr::read_csv(QFILE, show_col_types = FALSE)
    raw <- q$row_id[q$coder == "claude_sonnet"]
    a2c <- arrow::read_parquet(
        here::here("data", "cohort_flagged.parquet"),
        col_select = c("appl_id", "core")
    )
    mapped <- a2c$core[
        as.character(a2c$appl_id) %in% stringr::str_remove(raw, "^g")
    ]
    union(raw, mapped)
} else {
    character(0)
}

## Callers ----
iso_now <- function() {
    format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3%z")
}

call_claude <- function(model, prompt, rawfile) {
    assert_clean(prompt, PII)
    assert_clean(CLASSIFY_SYS, PII)
    out <- suppressWarnings(system2(
        "claude",
        c(
            "-p",
            "--model",
            model,
            "--output-format",
            "json",
            "--system-prompt-file",
            sys_file,
            "--setting-sources=",
            "--exclude-dynamic-system-prompt-sections"
        ),
        input = prompt,
        stdout = TRUE,
        stderr = FALSE
    ))
    raw <- paste(out, collapse = "\n")
    readr::write_lines(raw, rawfile)
    env <- tryCatch(
        jsonlite::fromJSON(raw, simplifyVector = TRUE),
        error = \(e) NULL
    )
    if (is.null(env) || isTRUE(env$is_error) || is.null(env$result)) {
        return(list(text = NULL, meta = list()))
    }
    mver <- tryCatch(
        {
            mu <- env$modelUsage
            if (is.null(mu) || !length(mu)) {
                NA_character_
            } else {
                out_tok <- purrr::map_dbl(mu, \(x) x$outputTokens %||% 0)
                names(mu)[which.max(out_tok)]
            }
        },
        error = \(e) NA_character_
    )
    list(text = env$result, meta = list(model_version = mver))
}

call_codex <- function(model, prompt, rawfile) {
    assert_clean(prompt, PII)
    of <- fs::file_temp(pattern = "cx_", tmp_dir = SCR, ext = "json")
    con <- suppressWarnings(system2(
        "codex",
        c(
            "exec",
            "-m",
            model,
            "-s",
            "read-only",
            "--skip-git-repo-check",
            "--ephemeral",
            "--ignore-user-config",
            "--ignore-rules",
            "-C",
            SCR,
            "--output-schema",
            schema_file,
            "-o",
            of,
            "-c",
            'model_reasoning_effort="low"'
        ),
        input = prompt,
        stdout = TRUE,
        stderr = TRUE
    ))
    readr::write_lines(
        con,
        stringr::str_replace(rawfile, "\\.txt$", "_console.txt")
    )
    if (!fs::file_exists(of)) {
        readr::write_lines("", rawfile)
        return(list(text = NULL, meta = list()))
    }
    raw <- paste(readr::read_lines(of), collapse = "\n")
    readr::write_lines(raw, rawfile)
    grab <- function(lab) {
        m <- stringr::str_subset(con, paste0("^", lab, ":"))
        if (length(m)) {
            trimws(stringr::str_replace(m[1], paste0("^", lab, ":\\s*"), ""))
        } else {
            NA_character_
        }
    }
    list(text = raw, meta = list(model_version = grab("model")))
}

call_backend <- function(coder, prompt, rawfile) {
    if (coder$backend == "claude") {
        call_claude(coder$model, prompt, rawfile)
    } else {
        call_codex(coder$model, prompt, rawfile)
    }
}

## Fallback ----
decide_fallback <- function(votes) {
    if (!length(votes)) {
        return(list(label = "unparsed", method = "unparsed"))
    }
    tb <- sort(table(votes), decreasing = TRUE)
    maj <- length(votes) >= 2 && tb[[1]] > length(votes) / 2 &&
        (length(tb) == 1 || tb[[1]] > tb[[2]])
    if (maj) {
        list(label = names(tb)[1], method = "fallback_majority")
    } else {
        present <- unique(votes)
        list(
            label = present[which.min(SEVERITY[present])],
            method = "fallback_min_severity"
        )
    }
}

fallback_one <- function(row, tag) {
    votes <- character(0)
    for (fb in FALLBACK) {
        rf <- call_backend(
            fb,
            build_classify_prompt(row, CLASSIFY_RUBRIC),
            fs::path(
                RAW_DIR,
                paste0(tag, "_", row$row_id, "_", fb$id, ".txt")
            )
        )
        lab <- parse_labels(rf$text, row$row_id, VALID)
        if (!is.null(lab) && nrow(lab)) {
            votes[fb$id] <- lab$label[1]
        }
        if (THROTTLE > 0) {
            Sys.sleep(min(THROTTLE, 20))
        }
    }
    dec <- decide_fallback(votes)
    tibble::tibble(
        row_id = row$row_id,
        label = dec$label,
        rationale = "",
        method = dec$method,
        votes_json = as.character(
            jsonlite::toJSON(as.list(votes), auto_unbox = TRUE)
        ),
        model_version = NA_character_
    )
}

## Code one batch
code_chunk <- function(rows, tag) {
    son_rows <- rows[!rows$row_id %in% SKIP_SONNET, ]
    quar_rows <- rows[rows$row_id %in% SKIP_SONNET, ]
    got <- NULL
    mver <- NA_character_
    miss <- character(0)
    if (nrow(son_rows)) {
        r <- call_claude(
            MODEL,
            build_classify_prompt(son_rows, CLASSIFY_RUBRIC),
            fs::path(RAW_DIR, paste0(tag, ".txt"))
        )
        mver <- r$meta$model_version %||% NA_character_
        got <- parse_labels(r$text, son_rows$row_id, VALID)
        have <- if (is.null(got)) character(0) else got$row_id
        miss <- setdiff(son_rows$row_id, have)
        if (length(miss) && nrow(son_rows) > 1) {
            for (rid in miss) {
                if (THROTTLE > 0) {
                    Sys.sleep(min(THROTTLE, 20))
                }
                sr <- call_claude(
                    MODEL,
                    build_classify_prompt(
                        son_rows[son_rows$row_id == rid, ],
                        CLASSIFY_RUBRIC
                    ),
                    fs::path(RAW_DIR, paste0(tag, "_", rid, ".txt"))
                )
                got <- dplyr::bind_rows(
                    got,
                    parse_labels(sr$text, rid, VALID)
                )
            }
            miss <- setdiff(son_rows$row_id, got$row_id)
        }
    }
    if (!is.null(got) && nrow(got)) {
        got <- got |>
            dplyr::mutate(
                method = "sonnet",
                votes_json = NA_character_,
                model_version = mver
            )
    }
    escalate <- union(miss, quar_rows$row_id)
    fb <- if (length(escalate)) {
        purrr::map(escalate, \(rid) {
            fallback_one(rows[rows$row_id == rid, ], tag)
        }) |>
            purrr::list_rbind()
    } else {
        NULL
    }
    out <- dplyr::bind_rows(got, fb)
    gap <- setdiff(rows$row_id, out$row_id)
    if (length(gap)) {
        out <- dplyr::bind_rows(
            out,
            tibble::tibble(
                row_id = gap,
                label = "unparsed",
                rationale = "",
                method = "unparsed",
                votes_json = NA_character_,
                model_version = NA_character_
            )
        )
    }
    out |>
        dplyr::mutate(coded_at = iso_now()) |>
        dplyr::distinct(row_id, .keep_all = TRUE)
}

read_done <- function() {
    ids <- character(0)
    parts <- list.files(
        BASE,
        pattern = "^partial_.*\\.csv$",
        full.names = TRUE
    )
    if (length(parts)) {
        d <- purrr::map(parts, \(f) {
            readr::read_csv(f, col_types = CT_CHR) |>
                dplyr::select(dplyr::any_of(c("row_id", "label")))
        }) |>
            purrr::list_rbind() |>
            dplyr::filter(label != "unparsed")
        ids <- unique(d$row_id)
    }
    if (fs::file_exists(OUT_FINAL)) {
        fin <- arrow::read_parquet(OUT_FINAL) |>
            dplyr::filter(label != "unparsed")
        ids <- union(ids, fin$row_id)
    }
    ids
}

## This worker's batch shard, capped by MAX_BATCHES ----
done_ids <- read_done()
todo <- sort(unique(BL$batch_id[!BL$row_id %in% done_ids]))
my <- todo[todo %% NW == WID]
if (MB > 0) {
    my <- utils::head(my, MB)
}

## Process batches with per-worker checkpoint after each ----
wdone <- if (fs::file_exists(PARTIAL)) {
    readr::read_csv(PARTIAL, col_types = CT_CHR)
} else {
    NULL
}
t_start <- iso_now()
for (b in my) {
    rows <- view[BL$batch_id == b, ]
    skip <- c(
        done_ids,
        if (is.null(wdone)) {
            character(0)
        } else {
            wdone$row_id[wdone$label != "unparsed"]
        }
    )
    rows <- rows[!rows$row_id %in% skip, ]
    if (!nrow(rows)) {
        next
    }
    res <- code_chunk(rows, sprintf("batch_%03d", b))
    wdone <- dplyr::bind_rows(wdone, res) |>
        dplyr::distinct(row_id, .keep_all = TRUE)
    readr::write_csv(wdone, PARTIAL)
    if (THROTTLE > 0) {
        Sys.sleep(THROTTLE)
    }
}

manifest <- list(
    worker_id = WID,
    n_workers = NW,
    date = DATE,
    model = MODEL,
    run_started_at = t_start,
    run_finished_at = iso_now(),
    cli_version = tryCatch(
        paste(
            system2("claude", "--version", stdout = TRUE, stderr = FALSE),
            collapse = " "
        ),
        error = \(e) NA_character_
    ),
    sys_hash = substr(digest::digest(CLASSIFY_SYS, algo = "sha1"), 1, 12),
    rubric_hash = substr(
        digest::digest(CLASSIFY_RUBRIC, algo = "sha1"),
        1,
        12
    ),
    n_labelled = if (is.null(wdone)) 0L else sum(wdone$label != "unparsed"),
    n_unparsed = if (is.null(wdone)) 0L else sum(wdone$label == "unparsed"),
    n_escalated = if (is.null(wdone)) {
        0L
    } else {
        sum(wdone$method %in% c("fallback_majority", "fallback_min_severity"))
    }
)
readr::write_lines(
    jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE),
    fs::path(RAW_DIR, "manifest.json")
)

## Consolidation ----
if (NW == 1L) {
    keep <- c(
        "row_id",
        "label",
        "rationale",
        "method",
        "votes_json",
        "model_version",
        "coded_at"
    )
    parts <- list.files(
        BASE,
        pattern = "^partial_.*\\.csv$",
        full.names = TRUE
    )
    done_all <- purrr::map(parts, \(f) {
        readr::read_csv(f, col_types = CT_CHR) |>
            dplyr::select(dplyr::any_of(keep))
    }) |>
        purrr::list_rbind() |>
        dplyr::filter(label != "unparsed") |>
        dplyr::distinct(row_id, .keep_all = TRUE)
    remaining <- setdiff(BL$row_id, done_all$row_id)
    if (!length(remaining)) {
        final <- BL |>
            dplyr::select(row_id) |>
            dplyr::left_join(done_all, by = "row_id") |>
            dplyr::mutate(
                label = dplyr::coalesce(label, "unparsed"),
                rationale = dplyr::coalesce(rationale, ""),
                method = dplyr::coalesce(method, "unparsed")
            )
        tmp <- fs::file_temp(tmp_dir = here::here("data"), ext = "parquet")
        arrow::write_parquet(final, tmp)
        fs::file_move(tmp, OUT_FINAL)
    }
}
