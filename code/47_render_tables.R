## 47_render_tables.R ----
##
## Render each numbered table QMD in qmd/ to a standalone HTML file. Each QMD
## also rewrites its output/tbl*.csv as it renders.
##
## Input:  qmd/NN_*.qmd
## Output: qmd/NN_*.html
##         output/tbl*.csv

## Imports ----
library(here)
library(fs)
library(purrr)

## Render ----
qmds <- fs::dir_ls(here::here("qmd"), regexp = "/[0-9]+_[^/]*\\.qmd$")

render_status <- purrr::map_int(qmds, \(f) {
    system2("quarto", c("render", shQuote(f), "--to", "html"))
})

failed_qmds <- qmds[render_status != 0]

if (length(failed_qmds)) {
    stop(
        sprintf(
            "quarto failed to render: %s",
            paste(fs::path_file(failed_qmds), collapse = ", ")
        )
    )
}
