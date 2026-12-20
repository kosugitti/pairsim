# pairsim

一対比較で類似度行列を取る汎用の Shiny アプリです。刺激(文字か画像)と評定項目を置くだけで実験画面が出て，類似度行列と反応時間が返ります。分析は [mdspace](https://github.com/kosugitti/mdspace) のモデルを使います(mdspace にまだない対称のモデルは stats・MASS・smacof で代えています)。

## 起動

```r
shiny::runApp(".")        # 参加者の画面  → http://.../?exp=<実験の ID>
shiny::runApp("admin")    # 管理画面(パスワードは環境変数 PAIRSIM_ADMIN_PASS)
```

実験と回答の置き場は環境変数 `PAIRSIM_HOME`(既定はこのフォルダ)の下の `experiments/<ID>/` と `responses/<ID>/` です。どちらもリポジトリには入りません。見本は `examples/demo/` にあります。

## 実験の置き方

`experiments/<ID>/` に次のファイルを置きます(管理画面から zip で上げることもできます)。

- `config.yaml` … 設定(見本は `examples/demo/config.yaml`)
  - `pairs`: `undirected`(無向・n(n-1)/2 組) / `directed`(有向・n(n-1) 組・「左は右にどのくらい似ているか」)
  - `response`: `slider`(0〜100・触れるまでつまみを出さない) / `likert`(`likert_k` 件法) / `rt`(2択をできるだけ速く・`rt_keys` のキーでも答えられる)
  - `n_per_person`: `all` か整数(1人に割り当てる組の数。組を順番に回して全組の回数をそろえる)
  - `n_repeat`(最後にもう一度出す組の数)・`n_practice`・`known_check`(知っている刺激の確認)・`ratings`・`rating_response`・`passcode`
- `stimuli.csv` … `id,label,image`(image が空なら文字だけ。画像は `img/` に置く)
- `items.csv` … `item,left,right`(評定項目と両端のことば)

## 記録されるもの

- `<pid>_pairs.csv` … 試行ごとの組・左右・値・`rt_first`(最初に触れた時刻)・`rt_submit`(確定した時刻)・繰り返しかどうか(ms・画面に出た時点から)
- `<pid>_ratings.csv` … 刺激×項目ごとの値・最初に触れた時刻・最後に動かした時刻・確定した時刻
- `<pid>_known.csv`・`<pid>_meta.csv`

## 管理画面でできること

- 書き出し: 縦長のデータ，平均の類似度行列，組ごとの回答数，平均の反応時間，一人ひとりの行列(zip)，全部をまとめた rds(三元配列つき)
- 分析(モデルを選ぶ)
  - 類似度だけ: 古典的 MDS・isoMDS・SMACOF・INDSCAL(暫定)，HFM・円モデル・二相三元の円モデル・楕円モデル・フォンミーゼスモデル・GSTATIS(mdspace)
  - 類似度＋評定: 布置に属性ベクトル(`mdspace::prefmap_mds` のベクトルモデル・方向余弦 cosθ と重相関)と等高線マップ(`mdspace::contour_mds`)を重ねる，または `mdspace::contour_joint_mds` で同時に推定する

## M-1 グランプリ 好みの地図(`m1/`)

採点表(採点した人 × 演者)から演者の布置を作り(MDPREF)，一人ひとりの採点を PREFMAP(ベクトル・理想点)と電位マップ(Abelson の等高線マップモデル)で重ねる遊びのサイトです。[shinylive](https://posit-dev.github.io/r-shinylive/) でブラウザの中だけで動き，採点はどこにも送りません。

- 年度(2001〜2010・2015〜2026)を選べる。過去の審査員の点は `m1/data/history.csv`(各大会の Wikipedia の記事による・2025 年分は `m1/data/wiki2025.csv`・`m1/make_history.R` で作る)
- 2026 年の演者は `m1/data/acts.csv`，審査員の点は `m1/data/judges.csv`(放送後に入れる)
- `m1/mdspace/` は mdspace の `prefmap_mds()`・`contour_mds()` の写し(MIT・`VERSION` のコミット)
- 書き出し: `shinylive::export("m1", "site")`
