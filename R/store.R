# ============================================================
# 回答の保存と読み出し(1人1ファイル・送信のたびに追記)
# ============================================================

# ---- 参加者の通し番号と ID ------------------------------------
next_person_index <- function(exp_id) {
  metas <- list.files(response_dir(exp_id), pattern = "_meta\\.csv$")
  return(length(metas) + 1L)
}

new_pid <- function() {
  return(paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "_",
                paste(sample(c(letters, 0:9), 6, replace = TRUE), collapse = "")))
}

# ---- 追記 ----------------------------------------------------
append_rows <- function(exp_id, pid, kind, df) {
  f <- file.path(response_dir(exp_id), paste0(pid, "_", kind, ".csv"))
  first <- !file.exists(f)
  utils::write.table(df, f, sep = ",", row.names = FALSE, col.names = first,
                     append = !first, fileEncoding = "UTF-8", qmethod = "double")
  return(invisible(f))
}

# ---- 読み出し ------------------------------------------------
# kind = "pairs"・"ratings"・"known"・"meta" を全員分つなげる
read_responses <- function(exp_id, kind) {
  fs <- list.files(response_dir(exp_id), pattern = paste0("_", kind, "\\.csv$"),
                   full.names = TRUE)
  if (length(fs) == 0) return(NULL)
  dfs <- lapply(fs, function(f) {
    utils::read.csv(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                    colClasses = c(pid = "character"))
  })
  return(do.call(rbind, dfs))
}
