#!/bin/bash
# M-1 の採点の突き合わせに使う資料を取ってくる(m1/check/ で実行)
#   wiki/     Wikipedia の各大会の記事(wikitext)
#   official/ m-1gp.com の過去大会アーカイブ(点が文字で載っている年だけ)
# そのあと: python3 compare.py(CSV と Wikipedia)・python3 official.py(CSV・Wikipedia・公式)
set -e
cd "$(dirname "$0")"
mkdir -p wiki official
UA="pairsim-check/0.1 (https://github.com/kosugitti/pairsim)"
api="https://ja.wikipedia.org/w/api.php?action=parse&prop=wikitext&format=json&formatversion=2&redirects=1&page="
curl -s -A "$UA" "${api}M-1%E3%82%B0%E3%83%A9%E3%83%B3%E3%83%97%E3%83%AA" -o wiki/main.json  # 2001-2010 はここにある
for y in 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025; do
  sleep 10; curl -s -A "$UA" "${api}M-1%E3%82%B0%E3%83%A9%E3%83%B3%E3%83%97%E3%83%AA$y" -o wiki/$y.json
done
get() { sleep 2; curl -s -L -A "$UA" "https://www.m-1gp.com/archive/$1" -o "official/$2.html"; python3 -I totext.py "official/$2.html" > "official/$2.txt"; }
for y in 2005 2006 2007; do get $y/final.html f$y; done
for y in 2010 2017 2018 2019 2020 2022 2023 2024 2025; do get $y/ idx$y; done
get 2015/schedule/final/index.html 2015_schedule_final_index.html
get 2016/final/index.html 2016_final_index.html
