# ============================================================
# M-1 グランプリ 好みの地図(2001〜2026)
#   年度を選び，採点表(採点した人 × 演者)から演者の布置を作り(MDPREF)，
#   一人ひとりの採点を PREFMAP(ベクトル・理想点)と電位マップ(等高線)で重ねる。
#   shinylive でブラウザの中だけで動く(採点はどこにも送らない)。
#   ※ shinylive は library() から必要なパッケージを見つけるので，
#     このアプリだけは pacman::p_load を使わない
# ============================================================

# ---- パッケージと関数 ------------------------------------------
library(shiny)
library(svglite)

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

# ---- 布置(MDPREF) ---------------------------------------------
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

# ---- 図は SVG で出す ---------------------------------------------
# ブラウザの中の R には日本語のフォントがないので，SVG の文字として書き出し，
# 文字はブラウザのフォントで描かせる
svg_html <- function(draw, size = 7) {
  s <- svglite::svgstring(width = size, height = size, standalone = FALSE)
  tryCatch(draw(), finally = grDevices::dev.off())
  return(shiny::div(style = "max-width: 600px;", shiny::HTML(as.character(s()))))
}

# ---- 図: 布置と好み ---------------------------------------------
plot_map <- function(conf, pf, model, groups, names_show) {
  xy <- conf[, 1:2]
  rad <- max(sqrt(rowSums(xy^2)))
  lim <- c(-1.3, 1.3) * rad
  graphics::par(mar = c(4, 4, 2, 1), family = "sans")
  graphics::plot(xy, type = "n", asp = 1, xlim = lim, ylim = lim, xlab = "D1", ylab = "D2",
                 main = if (model == "vector") "好みの向き(矢印の長さ＝当てはまり R)" else
                   "理想点(●)と反理想点(×)")
  graphics::abline(h = 0, v = 0, col = "grey90")
  cols <- group_col[groups]
  if (model == "vector") {
    ends <- rad * pf$multiple_r * pf$vector[, 1:2, drop = FALSE]
    graphics::arrows(0, 0, ends[, 1], ends[, 2], col = cols, length = 0.08,
                     lwd = ifelse(groups == "自分", 2.5, 1.2))
    graphics::text(1.1 * ends[, 1], 1.1 * ends[, 2], names_show, col = cols, cex = 0.85)
  } else {
    ip <- pf$ideal[, 1:2, drop = FALSE]
    ok <- stats::complete.cases(ip)
    graphics::points(ip[ok, , drop = FALSE], col = cols[ok],
                     pch = ifelse(pf$type[ok] == "ideal", 16, 4), cex = 1.3)
    graphics::text(ip[ok, , drop = FALSE], names_show[ok], col = cols[ok], pos = 3, cex = 0.85)
  }
  graphics::points(xy, pch = 15, col = "black")
  graphics::text(xy, rownames(xy), pos = 1, font = 2)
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
               lapply(seq_along(yd$judges), function(j) {
                 shiny::tags$td(shiny::numericInput(input_id(y, paste0("j", j), a), NULL, yd$S[j, a],
                                                    min = 0, max = 100, step = 1, width = "5rem"))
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
     .score input { padding: 2px 4px; }"))),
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
      "地図",
      shiny::br(),
      shiny::fluidRow(
        shiny::column(
          4,
          shiny::checkboxGroupInput("use", "地図(演者の並び)を作る人",
                                    c("自分", "審査員"), c("自分", "審査員")),
          shiny::radioButtons("figure", "描く図",
                              c("PREFMAP(みんなの好みを重ねる)" = "prefmap",
                                "電位マップ(1人の好みを等高線で)" = "contour")),
          shiny::conditionalPanel(
            "input.figure == 'prefmap'",
            shiny::radioButtons("model", "好みの表し方",
                                c("ベクトル(この向きほど好き)" = "vector",
                                  "理想点(この点に近いほど好き)" = "circle"))
          ),
          shiny::conditionalPanel(
            "input.figure == 'contour'",
            shiny::selectInput("target", "電位マップに描く人", NULL)
          ),
          shiny::checkboxInput("standardize", "人ごとに点の散らばりをそろえる", FALSE)
        ),
        shiny::column(8, shiny::textOutput("msg"), shiny::uiOutput("figure_out"))
      ),
      shiny::h4("あなたに近い審査員"),
      shiny::tableOutput("near"),
      shiny::h4("一人ひとりの当てはまり"),
      shiny::tableOutput("fit_tab"),
      shiny::tags$details(
        shiny::tags$summary("この地図の読み方"),
        shiny::p("演者の地図は，採点の付け方の違いから作っています(MDPREF)。",
                 "同じ人たちから似た点をもらった演者ほど近くに並びます。軸に名前はないので，演者の並びから読んでください。"),
        shiny::p("ベクトルは，その人の点が最もよく伸びる向きです(PREFMAP のベクトルモデル)。",
                 "矢印の長さは当てはまり(重相関 R)です。理想点は，近いほど点が高くなる位置です。",
                 "×は反理想点で，遠いほど点が高くなります。"),
        shiny::p("電位マップは，各演者の点(その人の平均からの差)を地図に置き，",
                 "近くの演者ほど強く効く形(1 / (1 + 距離²))で足し合わせた等高線です(Abelson の等高線マップモデル)。")
      )
    )
  ),
  shiny::hr(),
  shiny::p(shiny::tags$small("分析: mdspace の prefmap_mds()・contour_mds()(MIT)。",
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
      shiny::p("審査員と同じく 100 点満点で。空欄のある人は地図に入りません。",
               "審査員の点は放送後にこちらで入れます(自分で入れても構いません)。")
    } else {
      shiny::p(sprintf("%d 年の決勝の審査員の点が入っています。「自分」の列に，あなたの点を入れてください。", yr()),
               "審査員の点も書き換えられます(年度を切り替えると元に戻ります)。")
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

  # 採点表(人 × 演者)。表がまだ描かれていないときは初めの値を使う
  scores <- shiny::reactive({
    y <- yr()
    rt <- raters()
    S <- t(vapply(seq_len(nrow(rt)), function(r) {
      vapply(seq_len(n_act()), function(a) {
        v <- input[[input_id(y, rt$id[r], a)]]
        if (is.null(v)) {
          if (r == 1) NA_real_ else yd()$S[r - 1, a]
        } else if (is.na(v)) NA_real_ else as.numeric(v)
      }, numeric(1))
    }, numeric(n_act())))
    dimnames(S) <- list(rt$name, act_names())
    S
  })

  complete <- shiny::reactive(stats::complete.cases(scores()))

  shiny::observe({
    ok <- complete()
    g <- raters()$group
    ch <- raters()$name[ok]
    if (sum(ok & g == "審査員") > 0) ch <- c(ch, "審査員の平均")
    sel <- if ("自分" %in% ch) "自分" else if (length(ch)) ch[1] else NULL
    shiny::updateSelectInput(session, "target", choices = ch, selected = sel)
  })

  # 地図と好みの当てはめ
  result <- shiny::reactive({
    S <- scores()
    g <- raters()$group
    ok <- complete()
    varies <- apply(S, 1, function(x) isTRUE(stats::sd(x, na.rm = TRUE) > 0))
    base <- ok & varies & g %in% input$use
    if (sum(base) < 3) {
      return(list(error = "地図を作るには，空欄のない採点が3人分以上要ります(審査員の点を入れてください)。"))
    }
    mp <- mdpref_conf(S[base, , drop = FALSE], input$standardize)
    keep <- ok & varies
    pf <- prefmap_mds(mp$conf, S[keep, , drop = FALSE], model = input$model)
    list(conf = mp$conf, prop = mp$prop, pf = pf, keep = keep, S = S, groups = g)
  })

  output$msg <- shiny::renderText({
    r <- result()
    if (!is.null(r$error)) return(r$error)
    sprintf("地図の2次元で採点の違いの %.0f%% を表しています(D1 %.0f%%・D2 %.0f%%)。",
            100 * sum(r$prop[1:2]), 100 * r$prop[1], 100 * r$prop[2])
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
        plot(ct, labels = TRUE)
        graphics::mtext(paste("電位マップ:", input$target, "(平均より上が山)"), side = 3, line = 0.2)
      })
    } else {
      svg_html(function() plot_map(r$conf, r$pf, input$model, r$groups[r$keep], rownames(r$S)[r$keep]))
    }
  })

  output$near <- shiny::renderTable({
    r <- result()
    shiny::req(is.null(r$error))
    S <- r$S
    if (!complete()[1]) return(data.frame(メモ = "自分の採点がそろうと出ます。"))
    js <- which(complete() & r$groups == "審査員")
    if (length(js) == 0) return(data.frame(メモ = "審査員の採点が入ると出ます。"))
    v <- r$pf$vector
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
    v <- r$pf$vector
    data.frame(人 = rownames(v), グループ = r$groups[r$keep],
               cos_D1 = v[, 1], cos_D2 = v[, 2], 重相関R = r$pf$multiple_r,
               check.names = FALSE)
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
  shiny::observeEvent(input$load, {
    d <- utils::read.csv(input$load$datapath, check.names = FALSE, fileEncoding = "UTF-8")
    rt <- raters()
    if (nrow(d) != n_act() || ncol(d) != nrow(rt) + 1) {
      shiny::showNotification("この年度の画面で保存した CSV を選んでください。", type = "error")
      return()
    }
    if (yr() == this_year) shiny::updateTextInput(session, "act_last", value = d[n_act(), 1])
    for (r in seq_len(nrow(rt))) {
      for (a in seq_len(n_act())) {
        shiny::updateNumericInput(session, input_id(yr(), rt$id[r], a), value = d[a, r + 1])
      }
    }
  })
}

shiny::shinyApp(ui, server)
