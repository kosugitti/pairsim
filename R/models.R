# ============================================================
# 分析モデルの一覧と実行
# ============================================================
# 方針: 分析は mdspace の関数を使う。mdspace にまだない対称のモデル
# (古典的 MDS・非計量 MDS・INDSCAL)は stats・MASS・smacof で代える。
# mdspace に入ったらここの一覧を差し替える。
# 各モデルは list(id, label, group, needs, run) で，
#   group = "sym"(類似度だけ・対称) / "asym"(類似度だけ・非対称)
#         / "rating"(布置＋評定) / "joint"(類似度＋評定を同時に)
#   run(mats, opt) は list(fit, conf, note) を返す

# ---- 前処理 --------------------------------------------------
# 対称のモデルに有向のデータを渡すときは (S + t(S)) / 2 にする
symmetrize <- function(M) {
  out <- (M + t(M)) / 2
  one <- is.na(M) & !is.na(t(M))
  out[one] <- t(M)[one]
  return(out)
}

sym_dissim <- function(mats, S = mats$mean) {
  return(to_dissim(symmetrize(S), mats))
}

# 欠測(NA)を重み 0 にする smacof 用の組
smacof_input <- function(D) {
  W <- ifelse(is.na(D), 0, 1)
  D[is.na(D)] <- 0
  diag(W) <- 0
  return(list(delta = D, weightmat = W))
}

stop_if_na <- function(D, model) {
  off <- D[row(D) != col(D)]
  if (anyNA(off)) {
    stop(sprintf("%s は欠測のある行列を扱えません(欠測 %d セル)。smacof を選ぶか，欠測を補完できる mdspace のモデルを使ってください。",
                 model, sum(is.na(off))))
  }
}

has_mdspace <- function(fun = NULL) {
  ok <- requireNamespace("mdspace", quietly = TRUE)
  if (ok && !is.null(fun)) ok <- exists(fun, envir = asNamespace("mdspace"), inherits = FALSE)
  return(ok)
}

# ---- 対称のモデル(暫定: mdspace に入るまで) -------------------
model_cmdscale <- list(
  id = "cmdscale", label = "古典的 MDS (stats::cmdscale・暫定)", group = "sym",
  run = function(mats, opt) {
    D <- sym_dissim(mats)
    stop_if_na(D, "cmdscale")
    conf <- stats::cmdscale(D, k = opt$ndim, eig = TRUE)
    return(list(fit = conf, conf = conf$points, note = NULL))
  }
)

model_isomds <- list(
  id = "isomds", label = "非計量 MDS (MASS::isoMDS・暫定)", group = "sym",
  run = function(mats, opt) {
    D <- sym_dissim(mats)
    # 欠測があると cmdscale の初期値が作れないので，smacof の解を初期値にする
    si <- smacof_input(D)
    init <- smacof::mds(si$delta, ndim = opt$ndim, type = "ordinal",
                        weightmat = si$weightmat)$conf
    D0 <- D
    diag(D0) <- 0
    fit <- MASS::isoMDS(D0, y = init, k = opt$ndim, trace = FALSE)
    return(list(fit = fit, conf = fit$points,
                note = sprintf("stress = %.2f (%%)", fit$stress)))
  }
)

model_smacof <- list(
  id = "smacof", label = "SMACOF (smacof::mds・欠測は重み 0・暫定)", group = "sym",
  run = function(mats, opt) {
    si <- smacof_input(sym_dissim(mats))
    fit <- smacof::mds(si$delta, ndim = opt$ndim, type = opt$smacof_type,
                       weightmat = si$weightmat)
    return(list(fit = fit, conf = fit$conf,
                note = sprintf("stress-1 = %.4f", fit$stress)))
  }
)

model_indscal <- list(
  id = "indscal", label = "INDSCAL (smacof::smacofIndDiff・暫定)", group = "sym",
  run = function(mats, opt) {
    Ds <- lapply(mats$individual, function(S) sym_dissim(mats, S))
    # 個人ごとの観測が少ないと解けないので，観測の多い人に絞る
    # smacof の INDSCAL は，どの刺激にも1つは観測がある人でないと解けない
    nobs <- vapply(Ds, function(D) sum(!is.na(D[upper.tri(D)])), numeric(1))
    every <- vapply(Ds, function(D) {
      O <- !is.na(D)
      diag(O) <- FALSE
      all(rowSums(O) > 0)
    }, logical(1))
    keep <- nobs >= opt$min_obs & every
    if (sum(keep) < 2) {
      stop(sprintf("INDSCAL に入れられる参加者が2人未満です(全刺激に回答がある人 %d 人・組数が min_obs 以上の人 %d 人)。1人に割り当てる組を増やしてください。",
                   sum(every), sum(nobs >= opt$min_obs)))
    }
    ins <- lapply(Ds[keep], smacof_input)
    # 一人ひとりの行列は欠測が多く Torgerson の初期値が作れないので，
    # 平均の行列の SMACOF 解を初期値にする
    gi <- smacof_input(sym_dissim(mats))
    init <- smacof::mds(gi$delta, ndim = opt$ndim, type = opt$smacof_type,
                        weightmat = gi$weightmat)$conf
    fit <- smacof::smacofIndDiff(lapply(ins, `[[`, "delta"), ndim = opt$ndim,
                                 type = opt$smacof_type, constraint = "indscal",
                                 weightmat = lapply(ins, `[[`, "weightmat"), init = init)
    note <- sprintf("stress = %.4f・%d 人", fit$stress, sum(keep))
    return(list(fit = fit, conf = fit$gspace, note = note))
  }
)

# ---- 非対称のモデル(mdspace) ----------------------------------
asym_note <- function(mats) {
  if (!mats$directed) {
    return("無向のデータなので行列は対称です。非対称の成分(半径・虚部など)は出ません。")
  }
  return(NULL)
}

model_hfm <- list(
  id = "hfm", label = "HFM (mdspace::hfm_mds)", group = "asym",
  run = function(mats, opt) {
    S <- mats$mean
    diag(S) <- NA
    fit <- mdspace::hfm_mds(S, ndim = opt$ndim, missing = "impute")
    return(list(fit = fit, conf = fit$conf, note = asym_note(mats)))
  }
)

model_circle <- list(
  id = "circle", label = "円モデル (mdspace::circle_mds)", group = "asym",
  run = function(mats, opt) {
    fit <- mdspace::circle_mds(mats$mean, ndim = opt$ndim, type = "similarity")
    return(list(fit = fit, conf = fit$conf, note = asym_note(mats)))
  }
)

model_circle3 <- list(
  id = "circle3", label = "二相三元の円モデル (mdspace::circle_mds に人ごとの行列)", group = "asym",
  run = function(mats, opt) {
    fit <- mdspace::circle_mds(unname(mats$individual), ndim = opt$ndim, type = "similarity")
    return(list(fit = fit, conf = fit$conf, note = asym_note(mats)))
  }
)

model_ellipse <- list(
  id = "ellipse", label = "楕円モデル II (mdspace::ellipse_mds)", group = "asym",
  run = function(mats, opt) {
    fit <- mdspace::ellipse_mds(mats$mean, ndim = opt$ndim, model = "II", type = "similarity")
    return(list(fit = fit, conf = fit$conf, note = asym_note(mats)))
  }
)

model_vonmises <- list(
  id = "vonmises", label = "フォンミーゼスモデル (mdspace::vonmises_mds・2次元)", group = "asym",
  run = function(mats, opt) {
    fit <- mdspace::vonmises_mds(mats$mean, type = "similarity")
    return(list(fit = fit, conf = fit$conf, note = asym_note(mats)))
  }
)

model_gstatis <- list(
  id = "gstatis", label = "GSTATIS (mdspace::gstatis_mds に人ごとの行列)", group = "asym",
  run = function(mats, opt) {
    Ss <- lapply(mats$individual, function(S) {
      diag(S) <- NA
      return(S)
    })
    fit <- mdspace::gstatis_mds(Ss, ndim = opt$ndim, missing = "impute")
    return(list(fit = fit, conf = fit$conf, note = asym_note(mats)))
  }
)

# ---- 類似度＋評定 ---------------------------------------------
model_contour_joint <- list(
  id = "contour_joint", label = "等高線マップの同時推定 (mdspace::contour_joint_mds)",
  group = "joint",
  run = function(mats, opt) {
    d <- opt$pairs_long
    dis <- data.frame(person = d$pid, object1 = d$left, object2 = d$right,
                      value = d$value)
    fit <- mdspace::contour_joint_mds(dis, opt$ratings, ndim = max(2, opt$ndim),
                                      type = "similarity", center = opt$center)
    return(list(fit = fit, conf = fit$conf, note = NULL))
  }
)

# ---- 一覧 ----------------------------------------------------
model_registry <- function() {
  ms <- list(model_cmdscale, model_isomds, model_smacof, model_indscal)
  if (has_mdspace()) {
    ms <- c(ms, list(model_hfm, model_circle, model_circle3, model_ellipse,
                     model_vonmises, model_gstatis, model_contour_joint))
  }
  names(ms) <- vapply(ms, `[[`, "", "id")
  return(ms)
}

model_choices <- function(group) {
  ms <- model_registry()
  ms <- ms[vapply(ms, function(m) m$group %in% group, logical(1))]
  return(stats::setNames(names(ms), vapply(ms, `[[`, "", "label")))
}

run_model <- function(id, mats, opt) {
  return(model_registry()[[id]]$run(mats, opt))
}

# ---- 布置に評定を重ねる ---------------------------------------
# 属性ベクトル: mdspace::prefmap_mds(model = "vector")。
# ratings_mean は 刺激 × 項目 の平均。prefmap_mds は 尺度 × 刺激 で受ける
vector_fit <- function(conf, ratings_mean) {
  if (!has_mdspace("prefmap_mds")) {
    stop("mdspace に prefmap_mds() がありません。mdspace を入れ直してください。")
  }
  fit <- mdspace::prefmap_mds(conf, t(ratings_mean), model = "vector")
  v <- fit$vector
  colnames(v) <- paste0("cos_", colnames(v))
  tab <- data.frame(item = rownames(v), v, R = fit$multiple_r[rownames(v)],
                    R2 = fit$r2[rownames(v)], check.names = FALSE, row.names = NULL)
  return(list(fit = fit, table = tab, source = "mdspace::prefmap_mds(model = \"vector\")"))
}

# 等高線マップ: mdspace::contour_mds
contour_fit <- function(conf, ratings, center) {
  return(mdspace::contour_mds(conf, ratings, center = center))
}
