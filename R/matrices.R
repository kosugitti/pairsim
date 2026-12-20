# ============================================================
# 縦長の回答から行列を作る
# ============================================================
# 値は「大きいほど似ている」にそろえる:
#   slider = 0〜100，likert = 1〜k，rt = 「似ている」を選んだら 1
# 反応時間の行列は別に返す(rt のときの分析の材料)

# ---- 本番の試行だけにする ---------------------------------
main_trials <- function(pairs, use_repeats = TRUE) {
  d <- pairs[pairs$repeated >= 0, ]
  if (!use_repeats) d <- d[d$repeated == 0, ]
  return(d)
}

# ---- 知らない刺激を含む組を外す ------------------------------
drop_unknown <- function(pairs, known) {
  if (is.null(known) || nrow(known) == 0) return(pairs)
  unk <- known[known$known == 0, c("pid", "stim")]
  key <- paste(unk$pid, unk$stim)
  bad <- paste(pairs$pid, pairs$left) %in% key | paste(pairs$pid, pairs$right) %in% key
  return(pairs[!bad, ])
}

# ---- 1つの行列(組ごとの平均) -------------------------------
# directed = FALSE なら (i,j) と (j,i) を同じセルとして平均し対称にする
pair_matrix <- function(d, ids, directed, value = "value", fun = mean) {
  n <- length(ids)
  M <- matrix(NA_real_, n, n, dimnames = list(ids, ids))
  if (nrow(d) == 0) return(M)
  r <- match(d$left, ids)
  c <- match(d$right, ids)
  if (!directed) {
    lo <- pmin(r, c)
    hi <- pmax(r, c)
    r <- lo
    c <- hi
  }
  key <- paste(r, c)
  agg <- tapply(d[[value]], key, fun)
  rc <- do.call(rbind, strsplit(names(agg), " "))
  rr <- as.integer(rc[, 1])
  cc <- as.integer(rc[, 2])
  M[cbind(rr, cc)] <- agg
  if (!directed) M[cbind(cc, rr)] <- agg
  return(M)
}

# ---- 全部の行列をまとめて作る -----------------------------
# 返り値: individual(人ごとの類似度行列のリスト)・mean・n・rt_mean・array
build_matrices <- function(cfg, pairs, known = NULL, use_repeats = TRUE,
                           exclude_unknown = TRUE) {
  ids <- cfg$stimuli$id
  directed <- cfg$pairs == "directed"
  d <- main_trials(pairs, use_repeats)
  if (exclude_unknown) d <- drop_unknown(d, known)
  d$rt <- d$rt_submit

  pids <- unique(d$pid)
  indiv <- lapply(pids, function(p) pair_matrix(d[d$pid == p, ], ids, directed))
  names(indiv) <- pids

  out <- list(
    ids = ids,
    directed = directed,
    individual = indiv,
    mean = pair_matrix(d, ids, directed),
    n = pair_matrix(d, ids, directed, fun = length),
    rt_mean = pair_matrix(d, ids, directed, value = "rt"),
    array = simplify2array(indiv),
    max_value = switch(cfg$response, slider = 100, likert = cfg$likert_k, rt = 1),
    min_value = switch(cfg$response, slider = 0, likert = 1, rt = 0)
  )
  out$n[is.na(out$n)] <- 0
  return(out)
}

# ---- 類似度 → 非類似度 ---------------------------------------
to_dissim <- function(S, mats) {
  D <- mats$max_value - S
  diag(D) <- 0
  return(D)
}

# ---- 繰り返しの組の安定性 ----------------------------------
# 1回目と2回目の値の相関(人ごと・全体)
repeat_reliability <- function(pairs, directed) {
  d <- pairs[pairs$repeated >= 0, ]
  key_of <- function(x) {
    if (directed) paste(x$left, x$right) else
      paste(pmin(x$left, x$right), pmax(x$left, x$right))
  }
  d$key <- key_of(d)
  r2 <- d[d$repeated == 1, c("pid", "key", "value")]
  r1 <- d[d$repeated == 0, c("pid", "key", "value")]
  m <- merge(r1, r2, by = c("pid", "key"), suffixes = c("_1", "_2"))
  if (nrow(m) < 3) return(list(overall = NA_real_, data = m))
  return(list(overall = stats::cor(m$value_1, m$value_2), data = m))
}

# ---- 評定の行列(人 × 刺激) ---------------------------------
rating_matrix <- function(ratings, cfg, item) {
  d <- ratings[ratings$item == item, ]
  ids <- cfg$stimuli$id
  pids <- unique(d$pid)
  M <- matrix(NA_real_, length(pids), length(ids), dimnames = list(pids, ids))
  M[cbind(match(d$pid, pids), match(d$stim, ids))] <- d$value
  return(M)
}
