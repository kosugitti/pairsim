# ============================================================
# M-1 グランプリ 2026 の好みの地図
#   採点表(採点した人 × 演者)から演者の布置を作り(MDPREF)，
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
acts0 <- utils::read.csv("data/acts.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")$act
judges0 <- utils::read.csv("data/judges.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                           check.names = FALSE)
judge_names <- names(judges0)[-1]
n_friends <- 3
n_act <- length(acts0)

# 採点した人: 自分・審査員・仲間
raters <- data.frame(
  id = c("me", paste0("j", seq_along(judge_names)), paste0("f", seq_len(n_friends))),
  group = c("自分", rep("審査員", length(judge_names)), rep("仲間", n_friends)),
  stringsAsFactors = FALSE
)
group_col <- c(自分 = "#d62728", 審査員 = "grey45", 仲間 = "#1f77b4")

input_id <- function(r, a) paste0("s_", r, "_", a)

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
score_table_ui <- function() {
  hdr <- shiny::tags$tr(
    shiny::tags$th("演者"),
    shiny::tags$th("自分"),
    lapply(judge_names, shiny::tags$th),
    lapply(seq_len(n_friends), function(k) {
      shiny::tags$th(shiny::textInput(paste0("fname", k), NULL, paste0("仲間", k), width = "6rem"))
    })
  )
  rows <- lapply(seq_len(n_act), function(a) {
    name_cell <- if (a == n_act) {
      shiny::textInput("act_last", NULL, acts0[a], width = "9rem")
    } else {
      acts0[a]
    }
    shiny::tags$tr(
      shiny::tags$td(name_cell),
      lapply(seq_len(nrow(raters)), function(r) {
        v <- if (raters$group[r] == "審査員") judges0[a, judge_names[r - 1]] else NA
        shiny::tags$td(shiny::numericInput(input_id(raters$id[r], a), NULL, v,
                                           min = 0, max = 100, step = 1, width = "5rem"))
      })
    )
  })
  shiny::div(style = "overflow-x: auto;",
             shiny::tags$table(class = "table table-sm score", hdr, rows))
}

ui <- shiny::fluidPage(
  shiny::tags$head(shiny::tags$style(shiny::HTML(
    ".score td, .score th { padding: 2px 4px; vertical-align: middle; white-space: nowrap; }
     .score .form-group { margin-bottom: 0; }
     .score input { padding: 2px 4px; }"))),
  shiny::titlePanel("M-1 グランプリ 2026 好みの地図"),
  shiny::p("10組に点をつけると，演者の地図の上にあなたと審査員の好みが描かれます。",
           "採点はこのブラウザの中だけで計算し，どこにも送りません。"),
  shiny::tabsetPanel(
    shiny::tabPanel(
      "採点",
      shiny::br(),
      shiny::p("審査員と同じく 100 点満点で。空欄のある人は地図に入りません。",
               "審査員の点は放送後にこちらで入れます(自分で入れても構いません)。"),
      score_table_ui(),
      shiny::downloadButton("save", "採点表を保存(CSV)"),
      shiny::fileInput("load", "保存した採点表を読み込む", accept = ".csv")
    ),
    shiny::tabPanel(
      "地図",
      shiny::br(),
      shiny::fluidRow(
        shiny::column(
          4,
          shiny::checkboxGroupInput("use", "地図(演者の並び)を作る人",
                                    c("自分", "審査員", "仲間"), c("自分", "審査員", "仲間")),
          shiny::radioButtons("model", "好みの表し方",
                              c("ベクトル(この向きほど好き)" = "vector",
                                "理想点(この点に近いほど好き)" = "circle")),
          shiny::checkboxInput("standardize", "人ごとに点の散らばりをそろえる", FALSE),
          shiny::selectInput("target", "電位マップに描く人", NULL)
        ),
        shiny::column(8, shiny::textOutput("msg"), shiny::uiOutput("map"))
      ),
      shiny::uiOutput("contour"),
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
                             "演者の名前の表記は公式の発表に従います。"))
)

# ---- サーバ ----------------------------------------------------
server <- function(input, output, session) {

  act_names <- shiny::reactive({
    last <- if (is.null(input$act_last) || !nzchar(input$act_last)) acts0[n_act] else input$act_last
    c(acts0[-n_act], last)
  })

  rater_names <- shiny::reactive({
    fr <- vapply(seq_len(n_friends), function(k) {
      v <- input[[paste0("fname", k)]]
      if (is.null(v) || !nzchar(v)) paste0("仲間", k) else v
    }, "")
    c("自分", judge_names, fr)
  })

  # 採点表(人 × 演者)
  scores <- shiny::reactive({
    S <- t(vapply(raters$id, function(r) {
      vapply(seq_len(n_act), function(a) {
        v <- input[[input_id(r, a)]]
        if (is.null(v) || is.na(v)) NA_real_ else as.numeric(v)
      }, numeric(1))
    }, numeric(n_act)))
    dimnames(S) <- list(rater_names(), act_names())
    S
  })

  complete <- shiny::reactive(stats::complete.cases(scores()))

  shiny::observe({
    ok <- complete()
    ch <- rater_names()[ok]
    if (sum(ok & raters$group == "審査員") > 0) ch <- c(ch, "審査員の平均")
    sel <- if ("自分" %in% ch) "自分" else if (length(ch)) ch[1] else NULL
    shiny::updateSelectInput(session, "target", choices = ch, selected = sel)
  })

  # 地図と好みの当てはめ
  result <- shiny::reactive({
    S <- scores()
    ok <- complete()
    base <- ok & raters$group %in% input$use
    if (sum(base) < 3) {
      return(list(error = "地図を作るには，空欄のない採点が3人分以上要ります(家族や友人の採点を足すか，審査員の点を入れてください)。"))
    }
    # 点に差のない人は使えない
    base <- base & apply(S, 1, function(x) stats::sd(x, na.rm = TRUE) > 0)
    mp <- mdpref_conf(S[base, , drop = FALSE], input$standardize)
    keep <- ok & apply(S, 1, function(x) stats::sd(x, na.rm = TRUE) > 0)
    pf <- prefmap_mds(mp$conf, S[keep, , drop = FALSE], model = input$model)
    list(conf = mp$conf, prop = mp$prop, pf = pf, keep = keep, S = S)
  })

  output$msg <- shiny::renderText({
    r <- result()
    if (!is.null(r$error)) return(r$error)
    sprintf("地図の2次元で採点の違いの %.0f%% を表しています(D1 %.0f%%・D2 %.0f%%)。",
            100 * sum(r$prop[1:2]), 100 * r$prop[1], 100 * r$prop[2])
  })

  output$map <- shiny::renderUI({
    r <- result()
    shiny::req(is.null(r$error))
    svg_html(function() plot_map(r$conf, r$pf, input$model, raters$group[r$keep], rater_names()[r$keep]))
  })

  output$contour <- shiny::renderUI({
    r <- result()
    shiny::req(is.null(r$error), input$target)
    y <- if (input$target == "審査員の平均") {
      colMeans(r$S[complete() & raters$group == "審査員", , drop = FALSE])
    } else {
      r$S[input$target, ]
    }
    # 布置は点数の単位なので，距離の目盛りを平均二乗距離 1 にそろえる
    ct <- contour_mds(r$conf, y, center = mean(y), normalize = TRUE)
    svg_html(function() {
      plot(ct, labels = TRUE)
      graphics::mtext(paste("電位マップ:", input$target, "(平均より上が山)"), side = 3, line = 0.2)
    })
  })

  output$near <- shiny::renderTable({
    r <- result()
    shiny::req(is.null(r$error))
    S <- r$S
    if (!complete()[1]) return(data.frame(メモ = "自分の採点がそろうと出ます。"))
    js <- which(complete() & raters$group == "審査員")
    if (length(js) == 0) return(data.frame(メモ = "審査員の採点が入ると出ます。"))
    v <- r$pf$vector
    me <- rater_names()[1]
    tab <- data.frame(
      審査員 = rownames(S)[js],
      点の付け方の相関 = vapply(js, function(j) stats::cor(S[1, ], S[j, ]), numeric(1)),
      地図の上の向きの近さ = vapply(rownames(S)[js], function(j) {
        if (!j %in% rownames(v) || !me %in% rownames(v)) return(NA_real_)
        sum(v[me, 1:2] * v[j, 1:2]) / sqrt(sum(v[me, 1:2]^2) * sum(v[j, 1:2]^2))
      }, numeric(1)),
      check.names = FALSE
    )
    tab[order(-tab$点の付け方の相関), ]
  }, digits = 2)

  output$fit_tab <- shiny::renderTable({
    r <- result()
    shiny::req(is.null(r$error))
    v <- r$pf$vector
    data.frame(人 = rownames(v), グループ = raters$group[r$keep],
               cos_D1 = v[, 1], cos_D2 = v[, 2], 重相関R = r$pf$multiple_r,
               check.names = FALSE)
  }, digits = 2)

  # ---- 保存と読み込み ---------------------------------------------
  output$save <- shiny::downloadHandler(
    filename = function() "m1_2026_scores.csv",
    content = function(file) {
      S <- scores()
      utils::write.csv(data.frame(act = colnames(S), t(S), check.names = FALSE), file,
                       row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  shiny::observeEvent(input$load, {
    d <- utils::read.csv(input$load$datapath, check.names = FALSE, fileEncoding = "UTF-8")
    if (nrow(d) != n_act || ncol(d) != nrow(raters) + 1) {
      shiny::showNotification("この画面で保存した CSV を選んでください。", type = "error")
      return()
    }
    shiny::updateTextInput(session, "act_last", value = d[n_act, 1])
    for (k in seq_len(n_friends)) {
      shiny::updateTextInput(session, paste0("fname", k), value = names(d)[1 + length(judge_names) + 1 + k])
    }
    for (r in seq_len(nrow(raters))) {
      for (a in seq_len(n_act)) {
        shiny::updateNumericInput(session, input_id(raters$id[r], a), value = d[a, r + 1])
      }
    }
  })
}

shiny::shinyApp(ui, server)
