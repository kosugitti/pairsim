# ============================================================
# M-1 グランプリ 好みの地図(2001〜2026)
#   年度を選び，演者どうしの距離から非計量 MDS(isoMDS)で演者の布置を作り，
#   その上に一人ひとりの採点を PREFMAP(ベクトル・理想点)と電位マップ(等高線)で重ねる。
#   距離は「採点の相関」か「自分でつけた似ている度合い(一対比較)」から作る。
#   採点表を特異値分解する MDPREF(内部分析)もオプションで選べる。
#   shinylive でブラウザの中だけで動く(採点はどこにも送らない)。
#   ※ shinylive は library() から必要なパッケージを見つけるので，
#     このアプリだけは pacman::p_load を使わない
# ============================================================

# ---- パッケージと関数 ------------------------------------------
library(shiny)
library(svglite)
library(MASS)

# mdspace の prefmap_mds()・contour_mds() を同梱(MIT・mdspace/VERSION のコミット)
for (f in c("mdspace-class.R", "prefmap_mds.R", "contour_mds.R")) {
  source(file.path("mdspace", f), encoding = "UTF-8")
}

# ---- データ ----------------------------------------------------
# 過去の大会(縦長: year, order, act, judge, score)
hist0 <- utils::read.csv("data/history.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
# 今年(2026): 演者と審査員の点(放送後に入れる)
this_year <- 2026
acts26 <- utils::read.csv("data/acts.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")$act
judges26 <- utils::read.csv("data/judges.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                            check.names = FALSE)
years <- c(this_year, sort(unique(hist0$year), decreasing = TRUE))

# 年度ごとの 演者・審査員・審査員の点(審査員 × 演者)
year_data <- function(y) {
  if (y == this_year) {
    S <- t(as.matrix(judges26[, -1, drop = FALSE]))
    dimnames(S) <- list(names(judges26)[-1], acts26)
    return(list(acts = acts26, judges = names(judges26)[-1], S = S))
  }
  x <- hist0[hist0$year == y, ]
  acts <- unique(x$act[order(x$order)])
  judges <- unique(x$judge)
  S <- matrix(NA_real_, length(judges), length(acts), dimnames = list(judges, acts))
  S[cbind(match(x$judge, judges), match(x$act, acts))] <- x$score
  return(list(acts = acts, judges = judges, S = S))
}

group_col <- c(自分 = "#d62728", 審査員 = "grey45")
input_id <- function(y, r, a) paste0("s_", y, "_", r, "_", a)

# ---- 布置(MDPREF・オプション) ---------------------------------------------
# 人ごとに平均を引いた(標準化するなら SD でも割った)採点を，演者 × 人 の行列にして
# 特異値分解する。演者の座標は左特異ベクトル × 特異値
mdpref_conf <- function(S, standardize) {
  Z <- S - rowMeans(S)
  if (standardize) {
    sds <- apply(S, 1, stats::sd)
    Z <- Z / ifelse(sds > 0, sds, 1)
  }
  sv <- svd(t(Z))
  k <- min(2, length(sv$d))
  conf <- sv$u[, 1:k, drop = FALSE] %*% diag(sv$d[1:k], k)
  # 第1次元は「みんなの平均点が高い向き」を正にする
  if (stats::cor(conf[, 1], colMeans(Z)) < 0) conf[, 1] <- -conf[, 1]
  dimnames(conf) <- list(colnames(S), paste0("D", 1:k))
  return(list(conf = conf, prop = sv$d^2 / sum(sv$d^2)))
}

# ---- 好みの当てはめ(1人ずつ) -----------------------------------
# prefmap_mds() は1人でも当てられない人がいると全体が止まるので，1人ずつ呼ぶ。
# 当てられなかった人は型を「当てはめ不可」にして，ほかの人は描く
type_ja <- c(ideal = "理想点", "anti-ideal" = "反理想点", saddle = "鞍点", degenerate = "退化")
fit_each <- function(conf, S, model) {
  fits <- lapply(rownames(S), function(nm) {
    tryCatch(prefmap_mds(conf, S[nm, , drop = FALSE], model = model), error = function(e) NULL)
  })
  names(fits) <- rownames(S)
  p <- ncol(conf)
  pick <- function(el) {
    t(vapply(fits, function(f) if (is.null(f) || is.null(f[[el]])) rep(NA_real_, p) else
      as.numeric(f[[el]][1, 1:p]), numeric(p)))
  }
  vec <- if (model == "vector") pick("vector") else NULL
  ideal <- if (model != "vector") pick("ideal") else NULL
  type <- vapply(fits, function(f) {
    if (is.null(f)) return("当てはめ不可")
    if (model == "vector") return("ベクトル")
    unname(type_ja[f$type[1]])
  }, character(1))
  r <- vapply(fits, function(f) if (is.null(f)) NA_real_ else unname(f$multiple_r[1]), numeric(1))
  return(list(fits = fits, model = model, vector = vec, ideal = ideal, type = type, multiple_r = r))
}

# ---- 布置(非計量 MDS) -------------------------------------------
# 人ごとに平均を引いた(標準化するなら SD でも割った)採点
center_scores <- function(S, standardize) {
  Z <- S - rowMeans(S)
  if (standardize) {
    sds <- apply(S, 1, stats::sd)
    Z <- Z / ifelse(sds > 0, sds, 1)
  }
  return(Z)
}

# 採点の相関からの距離: 演者どうしの点の相関 r(採点した人を通して)を 1 - r にする
corr_dist <- function(S, standardize) {
  Z <- center_scores(S, standardize)
  R <- suppressWarnings(stats::cor(Z))
  R[is.na(R)] <- 0
  D <- 1 - R
  diag(D) <- 0
  return(D)
}

# 非計量 MDS(MASS::isoMDS・古典的 MDS を初期値に)。向きは主成分の向きにそろえ，
# 第1次元は「みんなの平均点が高い向き」(pref)を正にする
nmds_conf <- function(D, pref) {
  D <- as.matrix(D)
  # 距離 0 の組があると isoMDS が止まるので，ごく小さい値にする
  D[D <= 0 & row(D) != col(D)] <- 1e-6
  init <- stats::cmdscale(D, k = 2)
  fit <- MASS::isoMDS(D, y = init, k = 2, trace = FALSE)
  conf <- fit$points
  conf <- scale(conf, scale = FALSE) %*% stats::prcomp(conf)$rotation
  if (!is.null(pref) && stats::cor(conf[, 1], pref) < 0) conf[, 1] <- -conf[, 1]
  conf <- as.matrix(conf)
  dimnames(conf) <- list(rownames(D), c("D1", "D2"))
  return(list(conf = conf, stress = fit$stress / 100))
}

# 一対比較の入力欄の名前(演者 i と j・i < j)
pair_id <- function(y, i, j) paste0("p_", y, "_", i, "_", j)

# ---- 図は SVG で出す ---------------------------------------------
# ブラウザの中の R には日本語のフォントがないので，SVG の文字として書き出し，
# 文字はブラウザのフォントで描かせる
svg_html <- function(draw, size = 7) {
  s <- svglite::svgstring(width = size, height = size, standalone = FALSE)
  tryCatch(draw(), finally = grDevices::dev.off())
  return(shiny::div(style = "max-width: 600px;", shiny::HTML(as.character(s()))))
}

# ---- 図: 布置と好み ---------------------------------------------
plot_map <- function(conf, pf, model, groups, names_show, person = "みんな") {
  xy <- conf[, 1:2]
  rad <- max(sqrt(rowSums(xy^2)))
  one <- person != "みんな" && person %in% names_show
  # 理想点が地図の外へ飛ぶことがあるので，地図の3倍までは表示を広げる
  # (1人の等高線の図は演者の周りが読めるよう広げない)
  ipts <- if (model == "vector") NULL else pf$ideal[if (one) person else TRUE, 1:2, drop = FALSE]
  far <- if (is.null(ipts) || one) 0 else max(c(0, abs(ipts)), na.rm = TRUE)
  lim <- c(-1, 1) * min(max(1.3 * rad, 1.1 * far), 3 * rad)
  n_out <- if (is.null(ipts)) 0 else sum(stats::complete.cases(ipts) & apply(abs(ipts), 1, max) > lim[2])
  graphics::par(mar = c(4, 4, 2, 1), family = "sans")
  graphics::plot(xy, type = "n", asp = 1, xlim = lim, ylim = lim, xlab = "D1", ylab = "D2",
                 main = if (one) paste0(person, " の好みの等高線(", pf$type[person], ")") else
                   if (model == "vector") "好みの向き(矢印の長さ＝当てはまり R)" else
                   "理想点(●)・反理想点(×)・鞍点(＋)")
  graphics::abline(h = 0, v = 0, col = "grey90")
  if (n_out > 0) graphics::mtext(sprintf("図の外の点: %d 人(座標は下の表)", n_out), side = 1, line = -1.2, cex = 0.8)
  # 1人を選んだときは，その人の当てはめた点を等高線で描く(数字＝予測される点)
  if (one && !is.null(pf$fits[[person]])) {
    gx <- seq(lim[1], lim[2], length.out = 81)
    grid <- as.matrix(expand.grid(gx, gx))
    z <- matrix(stats::predict(pf$fits[[person]], newdata = grid)[, 1], length(gx))
    graphics::contour(gx, gx, z, add = TRUE, col = "#6baed6", nlevels = 12, labcex = 0.75)
  }
  if (one) {
    keep <- names_show == person
    groups <- groups[keep]
    names_show <- names_show[keep]
    sub <- function(m) if (is.null(m)) NULL else m[keep, , drop = FALSE]
    pf <- list(vector = sub(pf$vector), ideal = sub(pf$ideal),
               type = pf$type[keep], multiple_r = pf$multiple_r[keep])
  }
  cols <- group_col[groups]
  if (model == "vector") {
    ends <- rad * ifelse(is.na(pf$multiple_r), 0, pf$multiple_r) * pf$vector[, 1:2, drop = FALSE]
    graphics::arrows(0, 0, ends[, 1], ends[, 2], col = cols, length = 0.08,
                     lwd = ifelse(groups == "自分", 2.5, 1.2))
    graphics::text(1.1 * ends[, 1], 1.1 * ends[, 2], names_show, col = cols, cex = 0.85)
  } else {
    ip <- pf$ideal[, 1:2, drop = FALSE]
    ok <- stats::complete.cases(ip)
    pch <- c(理想点 = 16, 反理想点 = 4, 鞍点 = 3)[pf$type[ok]]
    graphics::points(ip[ok, , drop = FALSE], col = cols[ok], pch = ifelse(is.na(pch), 1, pch),
                     cex = 1.3, lwd = 2)
    graphics::text(ip[ok, , drop = FALSE], names_show[ok], col = cols[ok], pos = 3, cex = 0.85)
  }
  graphics::points(xy, pch = 15, col = "black")
  graphics::text(xy, rownames(xy), pos = 1, font = 2)
}

# ---- 図: 電位マップ(カラー) ---------------------------------------
# 山(平均より上)を赤，谷(平均より下)を青で塗り分け(平均の近くは淡い色)，等高線を重ねる。
# 地形の計算は mdspace の plot.mdspace_contour() と同じ(格子・表示範囲・.contour_valence())
plot_contour_color <- function(ct, title, grid = 181, nlevels = 12) {
  conf <- ct$conf
  r <- range(conf[, 1:2])
  lim <- r + c(-1, 1) * 0.3 * diff(r)
  gx <- seq(lim[1], lim[2], length.out = grid)
  P <- matrix(colMeans(conf), nrow = grid * grid, ncol = ncol(conf), byrow = TRUE)
  P[, 1] <- rep(gx, times = grid)
  P[, 2] <- rep(gx, each = grid)
  z <- matrix(.contour_valence(P, conf, ct$ratings[1, , drop = FALSE]), grid, grid)
  # 0 をはさんで上下対称の目盛りにして，淡い色が「平均」にくるようにする
  zmax <- max(abs(z))
  lev <- pretty(c(-zmax, zmax), nlevels)
  cols <- grDevices::hcl.colors(length(lev) - 1, "Blue-Red 2")
  graphics::par(mar = c(4, 4, 3, 1), family = "sans")
  graphics::plot.new()
  graphics::plot.window(lim, lim, asp = 1)
  # 塗りは画像(ラスタ)で埋め込む(多角形で塗ると SVG が 0.5MB を超えて重くなる)
  graphics::image(gx, gx, z, breaks = lev, col = cols, useRaster = TRUE, add = TRUE)
  graphics::contour(gx, gx, z, levels = setdiff(lev, 0), add = TRUE, col = "grey35",
                    lwd = 0.6, labcex = 0.7)
  if (min(z) < 0 && max(z) > 0) {
    graphics::contour(gx, gx, z, levels = 0, add = TRUE, lwd = 1.8, col = "grey15",
                      drawlabels = FALSE)
  }
  graphics::axis(1)
  graphics::axis(2)
  graphics::box()
  graphics::title(main = title, xlab = "D1", ylab = "D2")
  graphics::mtext("赤＝平均より上(山)・青＝平均より下(谷)・太線＝平均", side = 3, line = 0.2, cex = 0.8)
  xy <- conf[, 1:2]
  graphics::points(xy, pch = 21, bg = "white", col = "black", cex = 1.2)
  graphics::text(xy, labels = ct$labels, pos = 3, cex = 0.85, font = 2)
}

# ---- 画面 ------------------------------------------------------
score_table_ui <- function(y) {
  yd <- year_data(y)
  n_act <- length(yd$acts)
  hdr <- shiny::tags$tr(shiny::tags$th("演者"), shiny::tags$th("自分"),
                        lapply(yd$judges, shiny::tags$th))
  rows <- lapply(seq_len(n_act), function(a) {
    # 今年の最後の組(敗者復活)だけは名前を書き換えられる
    name_cell <- if (y == this_year && a == n_act) {
      shiny::textInput("act_last", NULL, yd$acts[a], width = "9rem")
    } else {
      yd$acts[a]
    }
    cells <- c(list(shiny::tags$td(shiny::numericInput(input_id(y, "me", a), NULL, NA,
                                                       min = 0, max = 100, step = 1, width = "5rem"))),
               # 審査員の点は公式の値で決まっているので，入力欄にせず文字で出す
               lapply(seq_along(yd$judges), function(j) {
                 v <- yd$S[j, a]
                 shiny::tags$td(class = "judge", if (is.na(v)) "–" else format(v))
               }))
    shiny::tags$tr(shiny::tags$td(name_cell), cells)
  })
  shiny::div(style = "overflow-x: auto;",
             shiny::tags$table(class = "table table-sm score", hdr, rows))
}

ui <- shiny::fluidPage(
  shiny::tags$head(shiny::tags$style(shiny::HTML(
    ".score td, .score th { padding: 2px 4px; vertical-align: middle; white-space: nowrap; }
     .score .form-group { margin-bottom: 0; }
     .score input { padding: 2px 4px; }
     .score td.judge { text-align: center; color: #555; }"))),
  shiny::titlePanel("M-1 グランプリ 好みの地図"),
  shiny::p("年度を選んで決勝の演者に点をつけると，演者の地図の上にあなたと審査員の好みが描かれます。",
           "採点はこのブラウザの中だけで計算し，どこにも送りません。"),
  shiny::selectInput("year", "年度", years, this_year, width = "10rem"),
  shiny::tabsetPanel(
    shiny::tabPanel(
      "採点",
      shiny::br(),
      shiny::uiOutput("year_note"),
      shiny::uiOutput("table"),
      shiny::downloadButton("save", "採点表を保存(CSV)"),
      shiny::fileInput("load", "保存した採点表を読み込む(同じ年度を選んでから)", accept = ".csv")
    ),
    shiny::tabPanel(
      "似ている度合い",
      shiny::br(),
      shiny::p("地図の作り方で「自分でつけた似ている度合い」を選ぶときに使います。",
               "好き嫌いではなく，芸風やネタの作りがどれくらい似ているかを 1(似ていない)〜 7(よく似ている)でつけてください。",
               "全部の組がそろうと地図を作れます。"),
      shiny::textOutput("pair_count"),
      shiny::uiOutput("pair_table"),
      shiny::downloadButton("save_pairs", "似ている度合いを保存(CSV)"),
      shiny::fileInput("load_pairs", "保存した似ている度合いを読み込む(同じ年度を選んでから)", accept = ".csv")
    ),
    shiny::tabPanel(
      "地図",
      shiny::br(),
      shiny::fluidRow(
        shiny::column(
          4,
          shiny::radioButtons("mapsrc", "地図の作り方",
                              c("非計量 MDS: 採点の相関から" = "corr",
                                "非計量 MDS: 自分でつけた似ている度合いから" = "pairs",
                                "MDPREF: 採点表を特異値分解(内部分析)" = "mdpref")),
          shiny::conditionalPanel(
            "input.mapsrc != 'pairs'",
            shiny::checkboxGroupInput("use", "地図(演者の並び)を作る人",
                                      c("自分", "審査員"), c("自分", "審査員"))
          ),
          shiny::radioButtons("figure", "描く図",
                              c("PREFMAP(みんなの好みを重ねる)" = "prefmap",
                                "電位マップ(1人の好みを等高線で)" = "contour")),
          shiny::conditionalPanel(
            "input.figure == 'prefmap'",
            shiny::radioButtons("model", "好みの表し方",
                                c("ベクトル(この向きほど好き)" = "vector",
                                  "理想点・円(この点に近いほど好き)" = "circle",
                                  "理想点・楕円(軸ごとに重みが違う)" = "ellipse",
                                  "理想点・一般(楕円が傾いてよい)" = "general")),
            shiny::selectInput("person", "描く人(1人を選ぶと等高線も)", "みんな")
          ),
          shiny::conditionalPanel(
            "input.figure == 'contour'",
            shiny::selectInput("target", "電位マップに描く人", NULL)
          ),
          shiny::conditionalPanel(
            "input.mapsrc != 'pairs'",
            shiny::checkboxInput("standardize", "人ごとに点の散らばりをそろえる", FALSE)
          )
        ),
        shiny::column(8, shiny::textOutput("msg"), shiny::uiOutput("figure_out"))
      ),
      shiny::h4("あなたに近い審査員"),
      shiny::tableOutput("near"),
      shiny::h4("一人ひとりの当てはまり"),
      shiny::tableOutput("fit_tab"),
      shiny::p(shiny::tags$small("図の読み方は「モデルの説明」のタブにあります。"))
    ),
    shiny::tabPanel(
      "モデルの説明",
      shiny::div(
        class = "help", style = "max-width: 760px;",
        shiny::br(),
        shiny::p("このサイトでは，まず採点表から演者の「地図」を作り，その上に一人ひとりの好みを重ねます。",
                 "好みの重ね方(モデル)によって，同じ採点でも見え方が変わります。それぞれのモデルが何を仮定しているかを短くまとめます。"),

        shiny::h4("1. 演者の地図(非計量 MDS)"),
        shiny::p("まず演者どうしの「遠さ(距離)」を決め，その遠さの順序ができるだけ保たれるように演者を2次元に並べます",
                 "(非計量 MDS・Kruskal の方法・MASS::isoMDS)。そのあとで，できた地図の上に一人ひとりの好みを重ねます(2〜4)。",
                 "地図を作る材料と，重ねる好みを分けて考えるのが PREFMAP(外部分析)の考え方です。"),
        shiny::p("距離は次の2つから選べます(「地図の作り方」)。"),
        shiny::tags$ul(
          shiny::tags$li(shiny::strong("採点の相関から(既定): "),
                         "採点した人ごとに平均点を引き，演者どうしで「同じ人から高い点・低い点をもらう傾向」の相関 r を求め，1 − r を距離にします。",
                         "同じ人たちに好かれ，同じ人たちに好かれない演者ほど近くに並びます。",
                         "「地図(演者の並び)を作る人」で，自分だけ・審査員だけの採点から作ることもできます(3人分以上要ります)。"),
          shiny::tags$li(shiny::strong("自分でつけた似ている度合いから: "),
                         "「似ている度合い」のタブで，演者の組ごとに芸風の似かたを 1〜7 でつけ，8 − 似ている度合い を距離にします。",
                         "好き嫌いとは別の材料から地図を作るので，PREFMAP 本来の「地図に好みを重ねる」形になります。全部の組(10 組なら 45 組)をつける必要があります。")
        ),
        shiny::tags$ul(
          shiny::tags$li("地図の上に出るストレスは，2次元の地図が距離の順序をどれくらい保てていないかを表します。0 に近いほどよく，0.1 を超えると2次元では無理が出ています。"),
          shiny::tags$li("軸の向きに決まった意味はありません。読みやすいように，演者の散らばりが一番大きい向きを D1 にし，D1 は「みんなの平均点が高い向き」が右になるようにそろえています。演者の並びから読んでください。"),
          shiny::tags$li("「人ごとに点の散らばりをそろえる」を選ぶと，採点した人ごとに点を標準偏差でも割ってから相関を求めます(点を大きく散らす人の影響が強くなりすぎないように)。")
        ),
        shiny::p(shiny::strong("オプション: MDPREF(内部分析)。"),
                 "採点表(人ごとに平均を引いたもの)を特異値分解して，演者の地図と好みの向きを同時に求める方法です。",
                 "このときは地図の上に「採点の違いの何%を表しているか」が出ます。",
                 "地図そのものが好みから作られているので，好みを重ねるとよく合って見えやすい点に注意してください。",
                 "(採点表からふつうのユークリッド距離を作って古典的 MDS をかけると，MDPREF と同じ地図になります。)"),

        shiny::h4("2. ベクトルモデル(この向きほど好き)"),
        shiny::p("点数 ＝ 切片 ＋ (地図の上のある向きへの演者の位置) と考えます。",
                 "その人の好みは地図の上の1本の矢印で，矢印の先のほうにいる演者ほど点が高く，反対側ほど低くなります。",
                 "「どこまで行っても多いほどよい」好みです。"),
        shiny::tags$ul(
          shiny::tags$li("矢印の長さは当てはまり(重相関 R・0〜1)です。短い矢印の人は，この地図の2次元では採点がよく説明できていません。"),
          shiny::tags$li("表の cos_D1・cos_D2 は矢印の向き(各軸との角度の余弦)です。"),
          shiny::tags$li("「あなたに近い審査員」の「地図の上の向きの近さ」は，あなたの矢印と審査員の矢印の角度の余弦(1 で同じ向き・−1 で逆向き)です。")
        ),

        shiny::h4("3. 理想点モデル(この点に近いほど好き)"),
        shiny::p("その人にとって一番よい「理想の演者」の位置が地図の上にあり，演者がそこから遠いほど点が下がる，と考えます。",
                 "ベクトルモデルと違い，「ほどほどが一番よい」好みを表せます。距離の測り方で3つの型があり，後のものほど自由度が大きくなります。"),
        shiny::tags$ul(
          shiny::tags$li(shiny::strong("円: "), "どの向きでも同じ距離なら同じだけ点が下がります。好みの等高線は理想点を中心とする円です。"),
          shiny::tags$li(shiny::strong("楕円: "), "D1 と D2 で距離の効き方(重み)が違ってよい型です。等高線は軸に沿った楕円になります。"),
          shiny::tags$li(shiny::strong("一般: "), "楕円が傾いてもよい型です。その人が地図の軸とは別の向きで演者を見分けていることを表せます。")
        ),
        shiny::p("当てはめた結果は，次の3つのどれかになります(表の「型」・図の記号)。"),
        shiny::tags$ul(
          shiny::tags$li(shiny::strong("● 理想点: "), "近いほど点が高い位置。"),
          shiny::tags$li(shiny::strong("× 反理想点: "), "遠いほど点が高い位置(一番苦手な位置)。"),
          shiny::tags$li(shiny::strong("＋ 鞍点: "), "ある向きには近いほど，別の向きには遠いほど点が高くなる位置(楕円・一般の型でだけ出ます)。")
        ),
        shiny::p("注意: 決勝は 9〜10 組しかないので，型を複雑にするほど一人ひとりの点にはよく合う(R が上がる)一方で，",
                 "理想点が地図の外へ大きく飛んだり鞍点になったりしやすくなります。地図の外に飛んだ点は図の端に人数を書き，座標は下の表に出します。",
                 "まずはベクトルか円で読み，楕円・一般は「もっと細かく見るとこう」という参考にするのがおすすめです。"),
        shiny::p("「描く人」で1人を選ぶと，その人の当てはめから予測される点数を等高線で描きます(数字は予測される点)。",
                 "円なら同心円，ベクトルなら平行な直線，鞍点なら双曲線の形になります。"),

        shiny::h4("4. 電位マップ(等高線マップモデル)"),
        shiny::p("PREFMAP のように決まった形(矢印や理想点)を当てはめるのではなく，採点そのものから地形を作ります。",
                 "各演者の位置に，その人の点(その人の平均点からの差)の大きさの「山」(平均より低ければ「谷」)を置き，",
                 "近くほど強く効く形 1 / (1 + 距離²) で足し合わせて等高線にします。",
                 "図では山を赤，谷を青で塗り，色が濃いほど平均から離れています。色の淡いところと太線が平均の高さです。"),
        shiny::tags$ul(
          shiny::tags$li("山や谷がいくつあってもよいので，「このあたりの芸風は好き，でもその隣は苦手」といった好みもそのまま見えます。"),
          shiny::tags$li("1人ずつ(または審査員の平均)を描きます。地図の距離は，演者の平均二乗距離が 1 になるようにそろえています。"),
          shiny::tags$li("当てはめではないので R のような当てはまりの指標はありません。演者のいないところの地形は，周りの演者から補ったものです。")
        ),

        shiny::h4("どれを使えばよいか"),
        shiny::tags$ul(
          shiny::tags$li("地図はまず「採点の相関から」。芸風の似かたで並べた地図に好みを重ねたいときは「似ている度合いから」"),
          shiny::tags$li("みんなの好みの向きをざっと比べたい → ベクトル"),
          shiny::tags$li("「この辺りが一番好き」を探したい → 理想点(円)"),
          shiny::tags$li("一人の好みの細かい凸凹を見たい → 電位マップ")
        ),

        shiny::h4("参考"),
        shiny::tags$ul(
          shiny::tags$li("Kruskal, J. B. (1964). Nonmetric multidimensional scaling: A numerical method. Psychometrika, 29, 115-129.(非計量 MDS)"),
          shiny::tags$li("Carroll, J. D. (1972). Individual differences and multidimensional scaling. In R. N. Shepard et al. (Eds.), Multidimensional scaling, Vol. 1. Seminar Press.(MDPREF・PREFMAP)"),
          shiny::tags$li("計算は R の MASS::isoMDS() と，R パッケージ mdspace の prefmap_mds()・contour_mds() を使っています。")
        ),
        shiny::br()
      )
    )
  ),
  shiny::hr(),
  shiny::p(shiny::tags$small("分析: MASS の isoMDS()，mdspace の prefmap_mds()・contour_mds()(MIT)。",
                             "過去の審査員の点は Wikipedia の各大会の記事による(ファーストラウンド・決勝1回戦)。",
                             "演者の名前の表記は公式の発表に従います。"))
)

# ---- サーバ ----------------------------------------------------
server <- function(input, output, session) {

  yr <- shiny::reactive(as.integer(shiny::req(input$year)))
  yd <- shiny::reactive(year_data(yr()))
  n_act <- shiny::reactive(length(yd()$acts))

  output$table <- shiny::renderUI(score_table_ui(yr()))
  output$year_note <- shiny::renderUI({
    if (yr() == this_year) {
      shiny::p("審査員と同じく 100 点満点で，「自分」の列に点を入れてください。",
               "審査員の点は放送後に公式の値を入れます(それまでは地図を作れません)。")
    } else {
      shiny::p(sprintf("%d 年の決勝の審査員の点(公式の値)が入っています。「自分」の列に，あなたの点を入れてください。", yr()))
    }
  })

  # 採点した人: 自分・その年の審査員
  raters <- shiny::reactive({
    data.frame(id = c("me", paste0("j", seq_along(yd()$judges))),
               group = c("自分", rep("審査員", length(yd()$judges))),
               name = c("自分", yd()$judges), stringsAsFactors = FALSE)
  })

  act_names <- shiny::reactive({
    a <- yd()$acts
    if (yr() == this_year && !is.null(input$act_last) && nzchar(input$act_last)) a[n_act()] <- input$act_last
    a
  })

  # 採点表(人 × 演者)。入力できるのは「自分」だけで，審査員は公式の値をそのまま使う
  scores <- shiny::reactive({
    y <- yr()
    me <- vapply(seq_len(n_act()), function(a) {
      v <- input[[input_id(y, "me", a)]]
      if (is.null(v) || is.na(v)) NA_real_ else as.numeric(v)
    }, numeric(1))
    S <- rbind(me, yd()$S)
    dimnames(S) <- list(raters()$name, act_names())
    S
  })

  complete <- shiny::reactive(stats::complete.cases(scores()))

  # ---- 一対比較(似ている度合い) ----------------------------------
  pair_list <- shiny::reactive({
    n <- n_act()
    if (n < 2) return(matrix(integer(0), 0, 2))
    which(upper.tri(diag(n)), arr.ind = TRUE)[, c("row", "col"), drop = FALSE]
  })
  output$pair_table <- shiny::renderUI({
    y <- yr()
    pl <- pair_list()
    a <- shiny::isolate(act_names())
    rows <- lapply(seq_len(nrow(pl)), function(k) {
      i <- pl[k, 1]
      j <- pl[k, 2]
      shiny::tags$tr(
        shiny::tags$td(a[i]), shiny::tags$td("と"), shiny::tags$td(a[j]),
        shiny::tags$td(shiny::radioButtons(pair_id(y, i, j), NULL, 1:7, selected = character(0),
                                           inline = TRUE))
      )
    })
    shiny::div(style = "overflow-x: auto;",
               shiny::tags$table(class = "table table-sm score",
                                 shiny::tags$tr(shiny::tags$th("演者"), shiny::tags$th(""),
                                                shiny::tags$th("演者"),
                                                shiny::tags$th("1 似ていない 〜 7 よく似ている")),
                                 rows))
  })
  # 似ている度合いの行列(演者 × 演者・未入力は NA)
  pair_sim <- shiny::reactive({
    y <- yr()
    n <- n_act()
    pl <- pair_list()
    M <- matrix(NA_real_, n, n, dimnames = list(act_names(), act_names()))
    for (k in seq_len(nrow(pl))) {
      v <- input[[pair_id(y, pl[k, 1], pl[k, 2])]]
      if (!is.null(v) && nzchar(v)) M[pl[k, 1], pl[k, 2]] <- M[pl[k, 2], pl[k, 1]] <- as.numeric(v)
    }
    M
  })
  output$pair_count <- shiny::renderText({
    M <- pair_sim()
    sprintf("入力済み: %d / %d 組", sum(!is.na(M[upper.tri(M)])), nrow(pair_list()))
  })

  shiny::observe({
    ok <- complete()
    g <- raters()$group
    ch <- raters()$name[ok]
    if (sum(ok & g == "審査員") > 0) ch <- c(ch, "審査員の平均")
    sel <- if ("自分" %in% ch) "自分" else if (length(ch)) ch[1] else NULL
    shiny::updateSelectInput(session, "target", choices = ch, selected = sel)
    cur <- shiny::isolate(input$person)
    shiny::updateSelectInput(session, "person", choices = c("みんな", raters()$name[ok]),
                             selected = if (!is.null(cur) && cur %in% raters()$name[ok]) cur else "みんな")
  })

  # 地図と好みの当てはめ
  result <- shiny::reactive({
    S <- scores()
    g <- raters()$group
    ok <- complete()
    varies <- apply(S, 1, function(x) isTRUE(stats::sd(x, na.rm = TRUE) > 0))
    keep <- ok & varies
    src <- if (is.null(input$mapsrc)) "corr" else input$mapsrc
    if (sum(keep) < 1) {
      return(list(error = "好みを重ねるには，空欄のない採点が1人分以上要ります。"))
    }
    # 「みんなの平均点が高い向き」(第1次元の向きをそろえるのに使う)
    pref <- colMeans(center_scores(S[keep, , drop = FALSE], FALSE))
    if (src == "pairs") {
      M <- pair_sim()
      if (anyNA(M[upper.tri(M)])) {
        return(list(error = sprintf("「似ている度合い」のタブで全部の組をつけると地図ができます(いま %d / %d 組)。",
                                    sum(!is.na(M[upper.tri(M)])), nrow(pair_list()))))
      }
      if (length(unique(M[upper.tri(M)])) < 2) {
        return(list(error = "似ている度合いが全部同じだと地図を作れません。"))
      }
      # 似ている度合い 1〜7 を距離 7〜1 に読みかえる
      D <- 8 - M
      diag(D) <- 0
      mp <- nmds_conf(D, pref)
    } else {
      base <- keep & g %in% input$use
      if (sum(base) < 3) {
        return(list(error = "地図を作るには，空欄のない採点が3人分以上要ります(審査員の点を入れてください)。"))
      }
      mp <- if (src == "mdpref") {
        mdpref_conf(S[base, , drop = FALSE], input$standardize)
      } else {
        nmds_conf(corr_dist(S[base, , drop = FALSE], input$standardize), pref)
      }
    }
    Sk <- S[keep, , drop = FALSE]
    pf <- fit_each(mp$conf, Sk, input$model)
    # 「あなたに近い審査員」の向きはいつもベクトルモデルで比べる
    pv <- if (input$model == "vector") pf else fit_each(mp$conf, Sk, "vector")
    list(conf = mp$conf, prop = mp$prop, stress = mp$stress, src = src,
         pf = pf, pv = pv, keep = keep, S = S, groups = g)
  })

  output$msg <- shiny::renderText({
    r <- result()
    if (!is.null(r$error)) return(r$error)
    if (r$src == "mdpref") {
      return(sprintf("MDPREF: 地図の2次元で採点の違いの %.0f%% を表しています(D1 %.0f%%・D2 %.0f%%)。",
                     100 * sum(r$prop[1:2]), 100 * r$prop[1], 100 * r$prop[2]))
    }
    sprintf("非計量 MDS(%s): ストレス %.3f(0 に近いほど距離の順序をよく表しています)。",
            if (r$src == "pairs") "自分でつけた似ている度合い" else "採点の相関", r$stress)
  })

  # 図は選んだほう1つだけを描く
  output$figure_out <- shiny::renderUI({
    r <- result()
    shiny::req(is.null(r$error))
    if (identical(input$figure, "contour")) {
      shiny::req(input$target)
      if (input$target == "審査員の平均") {
        y <- colMeans(r$S[complete() & r$groups == "審査員", , drop = FALSE])
      } else {
        shiny::req(input$target %in% rownames(r$S))
        y <- r$S[input$target, ]
      }
      shiny::req(!anyNA(y))
      # 布置は点数の単位なので，距離の目盛りを平均二乗距離 1 にそろえる
      ct <- contour_mds(r$conf, y, center = mean(y), normalize = TRUE)
      svg_html(function() {
        plot_contour_color(ct, paste("電位マップ:", input$target))
      })
    } else {
      svg_html(function() plot_map(r$conf, r$pf, input$model, r$groups[r$keep], rownames(r$S)[r$keep],
                                   if (is.null(input$person)) "みんな" else input$person))
    }
  })

  output$near <- shiny::renderTable({
    r <- result()
    shiny::req(is.null(r$error))
    S <- r$S
    if (!complete()[1]) return(data.frame(メモ = "自分の採点がそろうと出ます。"))
    js <- which(complete() & r$groups == "審査員")
    if (length(js) == 0) return(data.frame(メモ = "審査員の採点が入ると出ます。"))
    v <- r$pv$vector
    tab <- data.frame(
      審査員 = rownames(S)[js],
      点の付け方の相関 = vapply(js, function(j) stats::cor(S[1, ], S[j, ]), numeric(1)),
      地図の上の向きの近さ = vapply(rownames(S)[js], function(j) {
        if (!j %in% rownames(v) || !"自分" %in% rownames(v)) return(NA_real_)
        sum(v["自分", 1:2] * v[j, 1:2]) / sqrt(sum(v["自分", 1:2]^2) * sum(v[j, 1:2]^2))
      }, numeric(1)),
      check.names = FALSE
    )
    tab[order(-tab$点の付け方の相関), ]
  }, digits = 2)

  output$fit_tab <- shiny::renderTable({
    r <- result()
    shiny::req(is.null(r$error))
    pf <- r$pf
    nm <- rownames(r$S)[r$keep]
    if (pf$model == "vector") {
      data.frame(人 = nm, グループ = r$groups[r$keep],
                 cos_D1 = pf$vector[, 1], cos_D2 = pf$vector[, 2], 重相関R = pf$multiple_r,
                 check.names = FALSE)
    } else {
      data.frame(人 = nm, グループ = r$groups[r$keep], 型 = pf$type,
                 D1 = pf$ideal[, 1], D2 = pf$ideal[, 2], 重相関R = pf$multiple_r,
                 check.names = FALSE)
    }
  }, digits = 2)

  # ---- 保存と読み込み ---------------------------------------------
  output$save <- shiny::downloadHandler(
    filename = function() sprintf("m1_%d_scores.csv", yr()),
    content = function(file) {
      S <- scores()
      utils::write.csv(data.frame(act = colnames(S), t(S), check.names = FALSE), file,
                       row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  output$save_pairs <- shiny::downloadHandler(
    filename = function() sprintf("m1_%d_pairs.csv", yr()),
    content = function(file) {
      pl <- pair_list()
      M <- pair_sim()
      a <- act_names()
      utils::write.csv(data.frame(act1 = a[pl[, 1]], act2 = a[pl[, 2]], similarity = M[pl]),
                       file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  shiny::observeEvent(input$load_pairs, {
    d <- utils::read.csv(input$load_pairs$datapath, fileEncoding = "UTF-8")
    pl <- pair_list()
    if (nrow(d) != nrow(pl) || !all(c("act1", "act2", "similarity") %in% names(d))) {
      shiny::showNotification("この年度の画面で保存した CSV を選んでください。", type = "error")
      return()
    }
    for (k in seq_len(nrow(pl))) {
      v <- d$similarity[k]
      if (!is.na(v)) shiny::updateRadioButtons(session, pair_id(yr(), pl[k, 1], pl[k, 2]), selected = v)
    }
  })
  shiny::observeEvent(input$load, {
    d <- utils::read.csv(input$load$datapath, check.names = FALSE, fileEncoding = "UTF-8")
    rt <- raters()
    if (nrow(d) != n_act() || ncol(d) != nrow(rt) + 1) {
      shiny::showNotification("この年度の画面で保存した CSV を選んでください。", type = "error")
      return()
    }
    if (yr() == this_year) shiny::updateTextInput(session, "act_last", value = d[n_act(), 1])
    # 読み込むのは「自分」の列だけ(審査員は公式の値のまま)
    for (a in seq_len(n_act())) {
      shiny::updateNumericInput(session, input_id(yr(), "me", a), value = d[a, 2])
    }
  })
}

shiny::shinyApp(ui, server)
