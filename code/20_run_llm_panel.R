## 20_run_llm_panel.R ----
## 
## READ THIS BEFORE RUNNING!!
## 
## Comparing entire LLM panel. 
##
## We want to test different LLMs compared to human coding. We have CLI 
## access to six of them: 
##      - Anthropic Opus (claude-opus-4-8)
##      - Anthropic Haiku (claude-haiku-4-5-20251001)
##      - Anthropic Sonnet (claude-sonnet-5)
##      - OpenAI GPT-5.5 (gpt-5.5)
##      - OpenAI GPT-5.4 (gpt-5.4)
##      - OpenAI GPT-5.4-mini (gpt-5.4-mini)
##
## The respective CLIs are:
##      - claude (2.1.202-2.1.204, Claude Code)
##      - codex (codex-cli 0.142.5)
## with the note that anthropic frequently does CLI updates that are 
## automatically updated every new CLI instance so we used three minor 
## versions. 
##
## WARNING: This works for our CLIs and LLMs but you'll need to adjust to
## your own depending on your account type (personal, enterprise, API) and
## preferred LLMs.
## 
## Sample and setup: The samples are the 400 grants used for human verification
## and the 1000 additional grants only used for LLM vs LLM comparison for
## a total of 1400 grants. These grants are sent out to the LLMs in batches
## where the order of grants within a batch are randomized so we don't get
## order effects. In addition, because I'm using the CLI, I do'nt have control
## over temperature (to set stochastic effects). Therefore, we run each grant
## 10 (LLM_REP) times so we can do some test-retest statistics.
## 
## UNTESTED: In theory, you could keep adding batches of grants and it will
## re-run without repeating old grants but note that I have absolutely not
## tested this in any way. Always back up your stuff.
## 
## Resumability: Every {coder, repetition} tuple is a checkpoint so if you
## hit the API limit or get disconnected, it should automatically resume the 
## next time you run the code. I have tested this many times accidentally and
## it seems to work fine. 
## 
## Safety guards: A small fraction of grants (~3/1400) could not be properly
## categorized with Opus or Sonnet (all other models were fine). This is due
## to the biosecurity safeguards that Anthropic has in place. These grants
## were basic science grants about viral mutations or contained other words
## that set off the safety protocols. Notably, this is stochastic. Sometimes
## if you just keep pushing the same exact prompt, one will sneak through but
## as far as I can tell there's no other override. If a grant is snet out at
## least five times and each time it gets rejected, then we "quarantine" it. 
## The next script checks for "quarantined" files and removes them from the 
## queue. 
##
## Privacy: only public information is transmitted in the actual content
## request but some CLIs will try to attach an email or other identifier. To
## avoid this, you can set your PII in ./code/secrets.R and this script will
## check for it, remove it, and then send out the request. 
## 
## AI Use: Claude Opus 4.8 was used to help me sort out all the API requests
## and to write the coder function. 
##
## Usage:  LLM_REP=<k> Rscript code/20_run_llm_panel.R [coder_id ...]
##         no coder args = all 6, one rep per call, run k = 1..10 for 10 reps.
##
## Input:  data/validation_sample_llm.parquet
##         data/quarantine_unparseable.csv
## Output: topic_validation/labels/llm_<id>_r<NN>.csv,
##         data_raw/llm_coding/<id>/{r<NN>_<date>/*, partial_r<NN>.csv,
##         timing_r<NN>.csv, batch_order_r<NN>.csv}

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

## Options and config ----
BATCH <- as.integer(Sys.getenv("LLM_BATCH", "20"))
LLM_N <- as.integer(Sys.getenv("LLM_N", "1400"))
REP <- as.integer(Sys.getenv("LLM_REP", "1"))
LIM <- as.integer(Sys.getenv("LLM_LIMIT", "0"))
PROJECT_SEED <- config::get("project_seed", file = here::here("config.yml"))
SHUFFLE_SEED <- PROJECT_SEED + REP
DATE <- format(Sys.Date(), "%Y%m%d")
SCR <- fs::file_temp(pattern = "llmcode_")
LBL_DIR <- here::here("topic_validation", "labels")
RAW_DIR <- here::here("data_raw", "llm_coding")

## Infrastructure ----
fs::dir_create(SCR)
fs::dir_create(LBL_DIR)
fs::dir_create(RAW_DIR)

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

## Constants ----
VALID <- c("on_topic", "borderline", "not_on_topic")
ROSTER <- list(
    list(id = "claude_opus", backend = "claude", model = "opus"),
    list(id = "claude_sonnet", backend = "claude", model = "sonnet"),
    list(id = "claude_haiku", backend = "claude", model = "haiku"),
    list(id = "codex_gpt55", backend = "codex", model = "gpt-5.5"),
    list(id = "codex_gpt54", backend = "codex", model = "gpt-5.4"),
    list(id = "codex_gpt54mini", backend = "codex", model = "gpt-5.4-mini")
)
sel <- commandArgs(trailingOnly = TRUE)
if (length(sel)) {
    ROSTER <- purrr::keep(ROSTER, \(c) c$id %in% sel)
}

## Codex output schema ----
schema_file <- fs::path(SCR, "schema.json")
readr::write_lines(r"({"type":"object","additionalProperties":false,
 "properties":{"labels":{"type":"array","items":{"type":"object","additionalProperties":false,
   "properties":{"row_id":{"type":"string"},
     "label":{"type":"string","enum":["on_topic","borderline","not_on_topic"]},
     "rationale":{"type":"string"}},
   "required":["row_id","label","rationale"]}}},
 "required":["labels"]})", schema_file)

## Coder view: outcome-blind, first LLM_N by master_rank ----
samp <- arrow::read_parquet(
    here::here("data", "validation_sample_llm.parquet")
)
view <- samp |>
    dplyr::filter(master_rank <= LLM_N) |>
    dplyr::arrange(master_rank) |>
    dplyr::transmute(
        row_id,
        master_rank,
        category = dplyr::coalesce(dplyr::na_if(matched_cats, ""), "(none)"),
        matched_terms,
        n_matched,
        title,
        abstract
    )
if (LIM > 0) {
    view <- dplyr::slice_head(view, n = LIM)
}

## Randomize order of batch
view <- view |> dplyr::mutate(batch_id = (master_rank - 1L) %/% BATCH)
set.seed(SHUFFLE_SEED)
view <- view |>
    dplyr::group_by(batch_id) |>
    dplyr::slice_sample(prop = 1) |>
    dplyr::mutate(within_batch = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::arrange(batch_id, within_batch)

## Quarantine skip-list
QFILE <- here::here("data", "quarantine_unparseable.csv")
SKIP <- if (fs::file_exists(QFILE)) {
    readr::read_csv(
        QFILE,
        col_types = readr::cols(
            coder = readr::col_character(),
            row_id = readr::col_character()
        )
    )
} else {
    tibble::tibble(coder = character(), row_id = character())
}

## Prompts ----
SYS <- CLASSIFY_SYS
RUBRIC <- CLASSIFY_RUBRIC
sys_file <- fs::path(SCR, "sysprompt.txt")
readr::write_lines(SYS, sys_file)

## Helper functions ----
build_prompt <- function(rows) {
    paste0(
        RUBRIC,
        "\n\nGrants (JSON):\n",
        jsonlite::toJSON(
            rows,
            dataframe = "rows",
            auto_unbox = TRUE,
            na = "string"
        )
    )
}

## the constructed payload must never carry the user's specified PII
assert_clean <- function(txt) {
    hit <- PII[purrr::map_lgl(
        PII,
        \(p) stringr::str_detect(txt, stringr::fixed(p))
    )]
    if (length(hit)) {
        stop(
            "PRIVACY ABORT: user identifier in outbound prompt: ",
            paste(hit, collapse = ", ")
        )
    }
    invisible(TRUE)
}

## parse an LLM response into a labels tibble, or NULL on failure
parse_labels <- function(txt) {
    if (is.null(txt) || !nzchar(trimws(txt))) {
        return(NULL)
    }

    obj <- tryCatch(
        jsonlite::fromJSON(strip_fences(txt), simplifyVector = TRUE),
        error = \(e) NULL
    )

    if (is.null(obj)) {
        return(NULL)
    }

    df <- if (is.data.frame(obj)) {
        obj
    } else if (!is.null(obj$labels)) {
        obj$labels
    } else {
        NULL
    }

    if (is.null(df) || !all(c("row_id", "label") %in% names(df)) ||
        !nrow(df)) {
        return(NULL)
    }

    tibble::tibble(
        row_id = as.character(df$row_id),
        label = tolower(as.character(df$label)),
        rationale = if ("rationale" %in% names(df)) {
            as.character(df$rationale)
        } else {
            ""
        }
    ) |>
        dplyr::filter(row_id %in% view$row_id, label %in% VALID) |>
        dplyr::distinct(row_id, .keep_all = TRUE)
}

## NOTE: the prompt is passed via STDIN or else it hangs
`%||%` <- function(a, b) {
    if (is.null(a) || length(a) == 0 ||
        (is.atomic(a) && length(a) == 1 && is.na(a))) {
        b
    } else {
        a
    }
}

iso_now <- function() { 
    format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3%z")
}

digest_sha <- function(s) {
    tryCatch(
        digest::digest(s, algo = "sha1"),
        error = \(e) as.character(stringr::str_length(s))
    )
}

## Callers ----
call_claude <- function(model, prompt, rawfile) {
    assert_clean(prompt)
    assert_clean(SYS)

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

    u <- env$usage
    tok <- tryCatch(
        sum(
            c(
                u$input_tokens,
                u$output_tokens,
                u$cache_creation_input_tokens,
                u$cache_read_input_tokens
            ),
            na.rm = TRUE
        ),
        error = \(e) NA_real_
    )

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
    ) %||% NA

    list(
        text = env$result,
        meta = list(
            tokens = tok,
            cost_usd = env$total_cost_usd %||% NA,
            duration_ms = env$duration_ms %||% NA,
            session_id = env$session_id %||% NA,
            model_version = mver
        )
    )
}

call_codex <- function(model, prompt, rawfile) {
    assert_clean(prompt)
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
    ix <- stringr::str_which(con, "^tokens used")
    tok <- if (length(ix) && ix[1] < length(con)) {
        suppressWarnings(as.numeric(stringr::str_replace_all(
            con[ix[1] + 1],
            "[^0-9]",
            ""
        )))
    } else {
        NA_real_
    }

    grab <- function(lab) {
        m <- stringr::str_subset(con, paste0("^", lab, ":"))
        if (length(m)) {
            trimws(stringr::str_replace(m[1], paste0("^", lab, ":\\s*"), ""))
        } else {
            NA_character_
        }
    }

    list(
        text = raw,
        meta = list(
            tokens = tok,
            cost_usd = NA,
            duration_ms = NA,
            session_id = grab("session id"),
            model_version = grab("model")
        )
    )
}

call_backend <- function(coder, prompt, rawfile) {
    if (coder$backend == "claude") {
        call_claude(coder$model, prompt, rawfile)
    } else {
        call_codex(coder$model, prompt, rawfile)
    }
}

## Code one chunk with retry ----
code_chunk <- function(coder, rows, rawdir, tag) {
    r <- call_backend(
        coder,
        build_prompt(rows),
        fs::path(rawdir, paste0(tag, ".txt"))
    )
    got <- parse_labels(r$text)
    metas <- list(r$meta)
    miss <- setdiff(
        rows$row_id,
        if (is.null(got)) character(0) else got$row_id
    )
    if (length(miss) && nrow(rows) > 1) { # retry misses singly
        for (rid in miss) {
            rr <- dplyr::filter(rows, row_id == rid)
            sr <- call_backend(
                coder,
                build_prompt(rr),
                fs::path(rawdir, paste0(tag, "_", rid, ".txt"))
            )
            metas[[length(metas) + 1]] <- sr$meta
            got <- dplyr::bind_rows(got, parse_labels(sr$text))
        }
        miss <- setdiff(rows$row_id, got$row_id)
    }
    if (length(miss)) { # mark, never drop
        got <- dplyr::bind_rows(
            got,
            tibble::tibble(row_id = miss, label = "unparsed", rationale = "")
        )
    }
    got <- got |> dplyr::distinct(row_id, .keep_all = TRUE)
    numsum <- function(f) {
        sum(purrr::map_dbl(metas, \(m) {
            v <- m[[f]]
            if (is.null(v) || is.na(v)) {
                0
            } else {
                as.numeric(v)
            }
        }))
    }
    list(
        labels = got,
        meta = list(
            tokens = numsum("tokens"),
            cost_usd = numsum("cost_usd"),
            session_id = metas[[1]]$session_id %||% NA,
            model_version = metas[[1]]$model_version %||% NA
        )
    )
}

## Actual coder ----
run_coder <- function(coder) {
    t_start <- iso_now()
    
    cview <- dplyr::filter(
        view,
        !row_id %in% SKIP$row_id[SKIP$coder == coder$id]
    )
    final <- fs::path(LBL_DIR, sprintf("llm_%s_r%02d.csv", coder$id, REP))
    rawdir <- fs::path(RAW_DIR, coder$id, sprintf("r%02d_%s", REP, DATE))
    fs::dir_create(rawdir)

    ## per-coder (not shared) so models/reps run in parallel without
    ## contention.
    readr::write_csv(
        dplyr::transmute(
            view,
            rep = REP,
            shuffle_seed = SHUFFLE_SEED,
            row_id,
            master_rank,
            batch_id,
            within_batch
        ),
        fs::path(RAW_DIR, coder$id, sprintf("batch_order_r%02d.csv", REP))
    )

    ## Checkpoint
    partial <- fs::path(RAW_DIR, coder$id, sprintf("partial_r%02d.csv", REP))
    timing <- fs::path(RAW_DIR, coder$id, sprintf("timing_r%02d.csv", REP))

    PROV <- c(
        "batch_id",
        "within_batch",
        "coded_at",
        "model_version",
        "session_id"
    )
    
    CT <- readr::cols(
        coded_at = readr::col_character(),
        model_version = readr::col_character(),
        session_id = readr::col_character()
    )
    done <- if (fs::file_exists(partial)) {
        readr::read_csv(partial, col_types = CT) |>
            dplyr::filter(label != "unparsed")
    } else {
        tibble::tibble(
            row_id = character(),
            label = character(),
            rationale = character()
        )
    }
    if (fs::file_exists(final)) {
        pf <- readr::read_csv(final, col_types = CT) |>
            dplyr::select(
                dplyr::any_of(c("row_id", "label", "rationale", PROV))
            ) |>
            dplyr::filter(label != "unparsed")
        done <- dplyr::bind_rows(done, pf) |>
            dplyr::distinct(row_id, .keep_all = TRUE)
    }
    for (cc in PROV) { # guarantee TYPED cols for binds
        if (!cc %in% names(done)) {
            done[[cc]] <- if (cc %in% c("batch_id", "within_batch")) {
                NA_integer_
            } else {
                NA_character_
            }
        }
    }
    todo <- sort(unique(cview$batch_id[!cview$row_id %in% done$row_id]))
    if (!length(todo) && fs::file_exists(final)) {
        return(invisible())
    }
    for (b in todo) {
        ## the FULL batch -- fixed composition preserved across resume
        rows <- dplyr::filter(cview, batch_id == b)
        ts <- iso_now()
        t0 <- Sys.time()
        res <- code_chunk(coder, rows, rawdir, sprintf("batch_%02d", b))
        el <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
        lab <- res$labels |>
            dplyr::left_join(
                dplyr::select(rows, row_id, batch_id, within_batch),
                by = "row_id"
            ) |>
            dplyr::mutate(
                coded_at = ts,
                model_version = res$meta$model_version %||% NA_character_,
                session_id = res$meta$session_id %||% NA_character_
            )
        done <- dplyr::bind_rows(done, lab) |>
            dplyr::distinct(row_id, .keep_all = TRUE)
        readr::write_csv(done, partial)
        trow <- tibble::tibble(
            coder_id = coder$id,
            rep = REP,
            batch_id = b,
            started_at = ts,
            elapsed_s = el,
            n_rows = nrow(rows),
            n_unparsed = sum(res$labels$label == "unparsed"),
            tokens = res$meta$tokens %||% NA,
            cost_usd = res$meta$cost_usd %||% NA,
            session_id = res$meta$session_id %||% NA,
            model_version = res$meta$model_version %||% NA
        )
        readr::write_csv(trow, timing, append = fs::file_exists(timing))
    }
    out <- view |>
        dplyr::select(row_id, batch_id, within_batch) |>
        dplyr::left_join(
            dplyr::select(
                done,
                dplyr::any_of(c(
                    "row_id",
                    "label",
                    "rationale",
                    "coded_at",
                    "model_version",
                    "session_id"
                ))
            ),
            by = "row_id"
        ) |>
        dplyr::mutate(
            coder_id = coder$id,
            rep = REP,
            label = dplyr::if_else(is.na(label), "unparsed", label),
            rationale = dplyr::if_else(is.na(rationale), "", rationale)
        ) |>
        dplyr::select(
            coder_id,
            rep,
            row_id,
            batch_id,
            within_batch,
            label,
            rationale,
            coded_at,
            model_version,
            session_id
        )
    n_ok <- sum(out$label != "unparsed")
    if (n_ok == 0) {
        stop(sprintf(
            "[%s r%02d] all rows unparsed; backend failed, no final written.",
            coder$id,
            REP
        ))
    }
    readr::write_csv(out, final)
    cli_ver <- tryCatch(
        paste(
            system2(
                coder$backend,
                "--version",
                stdout = TRUE,
                stderr = FALSE
            ),
            collapse = " "
        ),
        error = \(e) NA_character_
    )
    settings <- if (coder$backend == "claude") {
        list(
            temperature = "cli-default (--temperature not exposed by claude CLI)",
            effort = "default (--effort UNSET, matches the deployed classifier)",
            fallback_model = "none (per-model panel must not silently substitute)",
            flags = "-p --output-format json --system-prompt-file --setting-sources= --exclude-dynamic-system-prompt-sections"
        )
    } else {
        list(
            temperature = "n/a (gpt-5.x reasoning model; -c model_temperature verified REJECTED by CLI)",
            reasoning_effort = "low",
            sandbox = "read-only",
            flags = "exec --ignore-user-config --ignore-rules --ephemeral --output-schema -c model_reasoning_effort=low"
        )
    }
    tot <- readr::read_csv(timing, show_col_types = FALSE)
    manifest <- list(
        coder = coder$id,
        backend = coder$backend,
        model = coder$model,
        rep = REP,
        date = DATE,
        run_started_at = t_start,
        run_finished_at = iso_now(),
        shuffle_seed = SHUFFLE_SEED,
        cli_version = cli_ver,
        batch = BATCH,
        llm_n = LLM_N,
        settings = settings,
        n = nrow(out),
        n_unparsed = sum(out$label == "unparsed"),
        total_tokens = sum(tot$tokens, na.rm = TRUE),
        total_cost_usd = round(sum(tot$cost_usd, na.rm = TRUE), 4),
        total_elapsed_s = round(sum(tot$elapsed_s, na.rm = TRUE), 1),
        model_versions = paste(
            unique(stats::na.omit(tot$model_version)),
            collapse = "; "
        ),
        sys_hash = stringr::str_sub(digest_sha(SYS), 1, 12),
        rubric_hash = stringr::str_sub(digest_sha(RUBRIC), 1, 12)
    )
    readr::write_lines(
        jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE),
        fs::path(rawdir, "manifest.json")
    )
}

## Run ----
for (coder in ROSTER) {
    run_coder(coder)
}
