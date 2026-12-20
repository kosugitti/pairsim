// ============================================================
// pairsim: 試行の表示と反応時間の測定(ブラウザ側)
// 反応時間は performance.now() で測り，確定時にまとめてサーバへ送る
// ============================================================
(function () {
  "use strict";
  var state = { t0: null, tFirst: null, value: null, keyHandler: null };

  function esc(s) {
    return String(s).replace(/[&<>"']/g, function (c) {
      return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c];
    });
  }

  // 刺激の表示(画像があれば画像＋名前，なければ名前だけ)
  function stimHtml(s) {
    var img = s.image ? '<img src="' + esc(s.image) + '" alt="">' : "";
    return '<div class="ps-stim">' + img + '<div class="ps-label">' + esc(s.label) + "</div></div>";
  }

  // スライダー: つまみは触れるまで出さない(初期位置に引っ張られない)
  function sliderHtml(id, left, right) {
    return '<div class="ps-scale"><span class="ps-end">' + esc(left) + "</span>" +
      '<input type="range" min="0" max="100" step="1" class="ps-slider untouched" id="' + id + '">' +
      '<span class="ps-end">' + esc(right) + "</span></div>";
  }

  function likertHtml(id, k, left, right) {
    var b = "";
    for (var i = 1; i <= k; i++) {
      b += '<button type="button" class="ps-lk" data-for="' + id + '" data-v="' + i + '">' + i + "</button>";
    }
    return '<div class="ps-scale"><span class="ps-end">' + esc(left) + "</span>" +
      '<div class="ps-likert" id="' + id + '">' + b + "</div>" +
      '<span class="ps-end">' + esc(right) + "</span></div>";
  }

  function clearKeys() {
    if (state.keyHandler) {
      document.removeEventListener("keydown", state.keyHandler);
      state.keyHandler = null;
    }
  }

  // ---- 一対比較の1試行 ----------------------------------------
  function showTrial(m) {
    clearKeys();
    var box = document.getElementById("ps-box");
    var h = '<div class="ps-progress">' + esc(m.progress) + "</div>";
    h += '<div class="ps-question">' + esc(m.question) + "</div>";
    h += '<div class="ps-pair">' + stimHtml(m.left) + stimHtml(m.right) + "</div>";
    if (m.response === "slider") {
      h += sliderHtml("ps-r", m.labels[0], m.labels[1]);
      h += '<button id="ps-next" class="btn btn-primary" disabled>次へ</button>';
    } else if (m.response === "likert") {
      h += likertHtml("ps-r", m.k, m.labels[0], m.labels[1]);
      h += '<button id="ps-next" class="btn btn-primary" disabled>次へ</button>';
    } else {
      h += '<div class="ps-rt">' +
        '<button type="button" class="btn btn-outline-secondary ps-rtb" data-v="0">' + esc(m.labels[0]) +
        " [" + esc(m.keys[0].toUpperCase()) + "]</button>" +
        '<button type="button" class="btn btn-outline-secondary ps-rtb" data-v="1">' + esc(m.labels[1]) +
        " [" + esc(m.keys[1].toUpperCase()) + "]</button></div>";
    }
    box.innerHTML = h;
    state.tFirst = null;
    state.value = null;

    // 描画が画面に出た時点を起点にする
    requestAnimationFrame(function () {
      requestAnimationFrame(function () {
        state.t0 = performance.now();
      });
    });

    var send = function () {
      var t = performance.now();
      clearKeys();
      Shiny.setInputValue("trial_done", {
        trial: m.trial, value: state.value,
        rt_first: state.tFirst === null ? null : Math.round(state.tFirst - state.t0),
        rt_submit: Math.round(t - state.t0)
      }, { priority: "event" });
    };

    if (m.response === "slider") {
      var sl = document.getElementById("ps-r");
      var touch = function () {
        if (state.tFirst === null) state.tFirst = performance.now();
        sl.classList.remove("untouched");
      };
      sl.addEventListener("pointerdown", touch);
      sl.addEventListener("input", function () {
        touch();
        state.value = Number(sl.value);
        document.getElementById("ps-next").disabled = false;
      });
      document.getElementById("ps-next").addEventListener("click", send);
    } else if (m.response === "likert") {
      box.querySelectorAll(".ps-lk").forEach(function (b) {
        b.addEventListener("click", function () {
          if (state.tFirst === null) state.tFirst = performance.now();
          box.querySelectorAll(".ps-lk").forEach(function (x) { x.classList.remove("on"); });
          b.classList.add("on");
          state.value = Number(b.dataset.v);
          document.getElementById("ps-next").disabled = false;
        });
      });
      document.getElementById("ps-next").addEventListener("click", send);
    } else {
      var choose = function (v) {
        state.tFirst = performance.now();
        state.value = v;
        send();
      };
      box.querySelectorAll(".ps-rtb").forEach(function (b) {
        b.addEventListener("click", function () { choose(Number(b.dataset.v)); });
      });
      state.keyHandler = function (e) {
        if (state.t0 === null) return;
        var k = e.key.toLowerCase();
        if (k === m.keys[0]) choose(0);
        if (k === m.keys[1]) choose(1);
      };
      document.addEventListener("keydown", state.keyHandler);
    }
  }

  // ---- 評定(1刺激1画面・全項目) ------------------------------
  function showRating(m) {
    clearKeys();
    var box = document.getElementById("ps-box");
    var h = '<div class="ps-progress">' + esc(m.progress) + "</div>";
    h += '<div class="ps-single">' + stimHtml(m.stim) + "</div>";
    m.items.forEach(function (it, i) {
      h += '<div class="ps-item"><div class="ps-itemname">' + esc(it.item) + "</div>";
      h += m.response === "slider" ? sliderHtml("ps-i" + i, it.left, it.right)
                                   : likertHtml("ps-i" + i, m.k, it.left, it.right);
      h += "</div>";
    });
    h += '<button id="ps-next" class="btn btn-primary" disabled>次へ</button>';
    box.innerHTML = h;
    window.scrollTo(0, 0);

    var n = m.items.length;
    var vals = new Array(n).fill(null), firsts = new Array(n).fill(null), lasts = new Array(n).fill(null);
    var t0 = null;
    requestAnimationFrame(function () { requestAnimationFrame(function () { t0 = performance.now(); }); });
    var check = function () {
      document.getElementById("ps-next").disabled = vals.some(function (v) { return v === null; });
    };
    var mark = function (i, v) {
      var t = performance.now();
      if (firsts[i] === null) firsts[i] = t;
      lasts[i] = t;
      vals[i] = v;
      check();
    };
    for (var i = 0; i < n; i++) {
      (function (i) {
        if (m.response === "slider") {
          var sl = document.getElementById("ps-i" + i);
          sl.addEventListener("input", function () { sl.classList.remove("untouched"); mark(i, Number(sl.value)); });
          sl.addEventListener("pointerdown", function () { if (firsts[i] === null) firsts[i] = performance.now(); });
        } else {
          document.querySelectorAll('.ps-lk[data-for="ps-i' + i + '"]').forEach(function (b) {
            b.addEventListener("click", function () {
              document.querySelectorAll('.ps-lk[data-for="ps-i' + i + '"]').forEach(function (x) { x.classList.remove("on"); });
              b.classList.add("on");
              mark(i, Number(b.dataset.v));
            });
          });
        }
      })(i);
    }
    document.getElementById("ps-next").addEventListener("click", function () {
      var t = performance.now();
      Shiny.setInputValue("rating_done", {
        index: m.index, values: vals,
        rt_first: firsts.map(function (x) { return x === null ? null : Math.round(x - t0); }),
        rt_last: lasts.map(function (x) { return x === null ? null : Math.round(x - t0); }),
        rt_submit: Math.round(t - t0)
      }, { priority: "event" });
    });
  }

  // 受け口は接続の前(読み込みの時点)に登録する
  Shiny.addCustomMessageHandler("ps_trial", showTrial);
  Shiny.addCustomMessageHandler("ps_rating", showRating);
  Shiny.addCustomMessageHandler("ps_clear", function (m) {  // 引数1つが必須
    clearKeys();
    document.getElementById("ps-box").innerHTML = "";
  });
})();
