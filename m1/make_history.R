# 先生の M1score2024.csv(2001〜2024・元は Wikipedia)と Wikipedia の 2025 年分(data/wiki2025.csv)から縦長の data/history.csv を作る(m1/ で実行)
src <- "~/Library/CloudStorage/Dropbox/MobileTemp/M1analyse/M1score2024.csv"
d <- utils::read.csv(src, na.strings = c(".", ""), check.names = FALSE, fileEncoding = "UTF-8")
nm <- names(d)
long <- do.call(rbind, lapply(4:ncol(d), function(k) {
  data.frame(year = 2000 + d[[1]], order = d[[3]], act = d[[2]], judge = nm[k], score = d[[k]])
}))
long <- long[!is.na(long$score), ]
# 先生ご家族の点は公開サイトに入れない
long <- long[!long$judge %in% c("小杉考司", "小杉倫世"), ]
s25 <- utils::read.csv("data/wiki2025.csv", check.names = FALSE, fileEncoding = "UTF-8")
full <- c(大吉 = "博多大吉", 駒場 = "駒場孝", 塙 = "塙宣之", 山内 = "山内健司", 後藤 = "後藤輝基",
          哲夫 = "哲夫", 柴田 = "柴田英嗣", ともこ = "海原ともこ", 礼二 = "中川礼二")
l25 <- do.call(rbind, lapply(names(full), function(j) {
  data.frame(year = 2025, order = seq_len(nrow(s25)), act = s25$act, judge = full[[j]], score = s25[[j]])
}))
h <- rbind(long, l25)
h <- h[order(h$year, h$order), ]
utils::write.csv(h, "data/history.csv", row.names = FALSE, fileEncoding = "UTF-8")
# 確かめ: 年ごとの組数・審査員数・欠け
chk <- do.call(rbind, lapply(split(h, h$year), function(x) {
  data.frame(year = x$year[1], acts = length(unique(x$act)), judges = length(unique(x$judge)),
             cells = nrow(x), dup = any(duplicated(x[, c("act", "judge")])))
}))
utils::write.csv(chk, stdout(), row.names = FALSE)
