# ============================================================
# 実験の設定を読む・組を作る・参加者に割り当てる
# ============================================================

# ---- 置き場所 ------------------------------------------------
# 実験と回答の置き場は環境変数 PAIRSIM_HOME で変えられる(既定はアプリの根)
pairsim_home <- function() {
  home <- Sys.getenv("PAIRSIM_HOME", unset = "")
  if (nzchar(home)) {
    return(normalizePath(home, mustWork = FALSE))
  }
  return(getOption("pairsim.root", normalizePath(".", mustWork = FALSE)))
}

experiment_dir <- function(exp_id) {
  # 見本は examples/ から，本番は experiments/ から探す
  cand <- c(file.path(pairsim_home(), "experiments", exp_id),
            file.path(getOption("pairsim.root", "."), "examples", exp_id))
  hit <- cand[dir.exists(cand)]
  if (length(hit) == 0) {
    stop(sprintf("実験 '%s' が見つかりません。", exp_id))
  }
  return(hit[1])
}

response_dir <- function(exp_id) {
  d <- file.path(pairsim_home(), "responses", exp_id)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  return(d)
}

list_experiments <- function() {
  dirs <- c(list.dirs(file.path(pairsim_home(), "experiments"), recursive = FALSE),
            list.dirs(file.path(getOption("pairsim.root", "."), "examples"), recursive = FALSE))
  dirs <- dirs[file.exists(file.path(dirs, "config.yaml"))]
  return(unique(basename(dirs)))
}

# ---- 設定の既定値 --------------------------------------------
config_defaults <- list(
  title = "似ている度合いの判断",
  instructions = "2つの対象がどのくらい似ているかを答えてください。",
  pairs = "undirected",          # undirected(無向)か directed(有向)
  response = "slider",           # slider・likert・rt
  likert_k = 7,
  labels = c("まったく似ていない", "とても似ている"),
  question_undirected = "この2つはどのくらい似ていますか",
  question_directed = "「{left}」は「{right}」にどのくらい似ていますか",
  rt_labels = c("似ていない", "似ている"),  # rt のときの2択のボタン
  rt_keys = c("f", "j"),         # rt のとき 似ていない・似ている のキー
  n_per_person = "all",          # all か整数
  n_repeat = 5,
  n_practice = 2,
  known_check = TRUE,
  ratings = TRUE,
  rating_response = "slider",    # slider か likert
  rating_k = 7,
  passcode = "",
  seed = 1
)

# ---- 実験を読む ----------------------------------------------
read_experiment <- function(exp_id) {
  dir <- experiment_dir(exp_id)
  cfg <- yaml::read_yaml(file.path(dir, "config.yaml"))
  cfg <- utils::modifyList(config_defaults, cfg)
  cfg$id <- exp_id
  cfg$dir <- dir

  # 刺激: id・label・image(空なら文字だけ)
  stim <- utils::read.csv(file.path(dir, "stimuli.csv"), stringsAsFactors = FALSE,
                          fileEncoding = "UTF-8", colClasses = "character")
  if (!"image" %in% names(stim)) stim$image <- ""
  stim$image[is.na(stim$image)] <- ""
  if (anyDuplicated(stim$id)) stop("stimuli.csv の id が重複しています。")
  cfg$stimuli <- stim

  # 評定項目: item・left・right
  item_file <- file.path(dir, "items.csv")
  if (isTRUE(cfg$ratings) && file.exists(item_file)) {
    cfg$items <- utils::read.csv(item_file, stringsAsFactors = FALSE,
                                 fileEncoding = "UTF-8", colClasses = "character")
  } else {
    cfg$ratings <- FALSE
    cfg$items <- data.frame(item = character(0), left = character(0), right = character(0))
  }

  # 値の確かめ
  cfg$pairs <- match.arg(cfg$pairs, c("undirected", "directed"))
  cfg$response <- match.arg(cfg$response, c("slider", "likert", "rt"))
  cfg$rating_response <- match.arg(cfg$rating_response, c("slider", "likert"))
  return(cfg)
}

# ---- 組の一覧 ------------------------------------------------
# 無向は i < j の n(n-1)/2 組，有向は i != j の n(n-1) 組
all_pairs <- function(cfg) {
  ids <- cfg$stimuli$id
  g <- expand.grid(a = seq_along(ids), b = seq_along(ids))
  g <- if (cfg$pairs == "undirected") g[g$a < g$b, ] else g[g$a != g$b, ]
  out <- data.frame(pair = seq_len(nrow(g)), a = ids[g$a], b = ids[g$b],
                    stringsAsFactors = FALSE)
  return(out)
}

# ---- 割り当て ------------------------------------------------
# 組の一覧を実験ごとに決まった順に並べ，参加者の通し番号 k から
# 順番に切り出していく(全組の出現回数がそろう)
assign_trials <- function(cfg, person_index) {
  pairs <- all_pairs(cfg)
  N <- nrow(pairs)
  set.seed(cfg$seed)
  base_order <- sample.int(N)
  m <- if (identical(cfg$n_per_person, "all")) N else min(as.integer(cfg$n_per_person), N)
  start <- ((person_index - 1) * m) %% N
  idx <- base_order[((start + seq_len(m)) - 1) %% N + 1]

  # 一人ひとりの順番と左右は無作為(種は時刻から)
  set.seed(NULL)
  tr <- pairs[idx[sample.int(length(idx))], ]
  if (cfg$pairs == "undirected") {
    swap <- stats::runif(nrow(tr)) < 0.5
    tr$left <- ifelse(swap, tr$b, tr$a)
    tr$right <- ifelse(swap, tr$a, tr$b)
  } else {
    # 有向は「左は右にどのくらい似ているか」＝左が主語(行)・右が参照(列)
    tr$left <- tr$a
    tr$right <- tr$b
  }
  tr$repeated <- 0L

  # 繰り返しの組: 最後にもう一度(無向は左右を入れ替える)
  nr <- min(as.integer(cfg$n_repeat), nrow(tr))
  if (nr > 0) {
    rep_tr <- tr[sample.int(nrow(tr), nr), ]
    if (cfg$pairs == "undirected") {
      tmp <- rep_tr$left
      rep_tr$left <- rep_tr$right
      rep_tr$right <- tmp
    }
    rep_tr$repeated <- 1L
    tr <- rbind(tr, rep_tr)
  }

  # 練習: 本番に出ない組があればそこから，なければ本番の組から
  np <- as.integer(cfg$n_practice)
  if (np > 0) {
    pool <- pairs[!pairs$pair %in% tr$pair, ]
    if (nrow(pool) < np) pool <- pairs
    pr <- pool[sample.int(nrow(pool), np), ]
    pr$left <- pr$a
    pr$right <- pr$b
    pr$repeated <- -1L
    tr <- rbind(pr, tr)
  }
  tr$trial <- seq_len(nrow(tr))
  rownames(tr) <- NULL
  return(tr[, c("trial", "pair", "left", "right", "repeated")])
}
