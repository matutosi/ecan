# 進捗の履歴 (CLAUDE.md から移動)

古くなった進捗の記録．現在の状態・積み残しは `.claude/CLAUDE.md` を見る．

## CRAN 提出の手順 (0.2.2，実施済み)

> 別 PC へ移って作業を続けるための申し送り (2026-08-18)．手順は完了しているので参考用に残す．

提出用のパッケージは `D:\Dropbox\todo\ecan_0.2.2.tar.gz`
(別 PC には無いので，その場合は `devtools::build(path = "..")` で作り直す)．

方法 1: **対話的な R セッション**から呼ぶ．

```r
# RStudio か R.exe のコンソールで (Rscript では動かない)
setwd("<ecan のディレクトリ>")
devtools::submit_cran()
```

方法 2: Web フォーム <https://cran.r-project.org/submit.html> から手動で提出．
name は `Toshikazu Matsumura`，email は `matutosi@gmail.com`，
コメント欄には `cran-comments.md` の内容を貼る．

どちらでも**確認メールのリンクを踏むまで提出は完了しない**．

CRAN の受付停止期間中 (2026-08-05 〜 08-19) の確認コマンド:

```
curl -sS -o /dev/null -w "%{http_code}\n" https://xmpalantir.wu.ac.at/cransubmit/index2.php
```

## 進捗状況 (過去の記録)

- 更新: 2026-08-21 02:27 (JST)
- **提出しようとしたが，CRAN の提出サーバへ接続できなかった** (受付停止とは別の症状)．
  - `xmpalantir.wu.ac.at` は **443 も 80 も TCP がつながらない** (いずれも 21 秒でタイムアウト)．
    DNS は引けている (137.208.57.16)．`cran.r-project.org` は 200 なので回線側の問題ではない．
  - 8-18 の 404 (受付停止の告知が出ていた状態) とは違い，**サーバまで届いていない**．
    サーバ側の停止か一時的な不通とみて，**時間をおいて再確認する**．
  - 準備は整っている: 版数 0.2.2，`cran-comments.md` は4環境 0/0/0，
    `main` と `develop` の差は `.claude/CLAUDE.md` だけ (コードは同一)，タグ `v0.2.2` は push 済み．
  - `D:\Dropbox\todo\ecan_0.2.2.tar.gz` は無くなっていた (「後始末」のとおり消したもの)．
    `submit_cran()` は自分でビルドするので支障はない．

- 更新: 2026-08-20 10:01 (JST)
- **CRAN の受付停止期間 (2026-08-05 〜 08-19) は明けた．0.2.2 の提出はいつでもできる**．
  提出の前に受付が開いているか確認する (200 なら開いている)．

- 更新: 2026-08-18 09:32 (JST)
- **CRAN 提出を試みたが，CRAN 側が受付を停止していてできなかった**．
  - フォームのページ <https://xmpalantir.wu.ac.at/cransubmit/> に
    `CRAN submissions will be offline from Aug 5, 2026 to Aug 19, 2026` と告知が出ており，
    入力欄ごと消えている．devtools が POST する `index2.php` は **404** を返す．
  - 対話的な R コンソールから `devtools::submit_cran()` を実行したところ，
    ビルドは成功 (`ecan_0.2.2.tar.gz`，72.4 Kb) したが，
    アップロードで `Resolving timed out [xmpalantir.wu.ac.at]` になった．
    **これは DNS の一時的な失敗で本質ではない** (直後に確認したら 0.008 秒で解決した)．
    名前解決が通っても，受付が再開するまでは 404 で `Package failed to upload.` になる．
- **この PC (`MATUTOSI_DP`) には devtools が入っていなかったので導入した**
  (R 4.6.1 のユーザーライブラリ `win-library/4.6`，devtools 2.5.2 と依存一式)．
  LaTeX は `C:\texlive\2024` にあり `pkgbuild::has_latex()` は TRUE なので，
  `build(manual = TRUE)` は通る．
- 【参考】非対話セッションから `submit_cran()` を回したいときは，
  `devtools:::yesno()` を差し替える．**`yesno()` は「はい以外」で TRUE を返す**ので，
  `utils::assignInNamespace("yesno", function(msg, .envir = parent.frame()) FALSE, ns = "devtools")`
  とすれば「はい」を選んだのと同じになる．確認は 2 か所だけで，他に対話は入らない．
- `.claude/CLAUDE.md` を新規作成し，パッケージの構成・ブランチ運用・開発の作法を記録した
  (あわせて `.Rbuildignore` に `^\.claude$` を追加)．
- 開発用パッケージを導入した (R 4.6.1 のユーザーライブラリ `win-library/4.6`)．
  devtools 2.5.2 / roxygen2 8.1.0 / testthat 3.3.2 / pkgdown 2.2.1 / ggdendro 0.2.0 /
  knitr 1.51 / rmarkdown 2.31．
- `main` を `develop` へマージし，版数の逆転を解消した．
  `develop` の `DESCRIPTION` は 0.2.1.9000，`CRAN-SUBMISSION` は 0.2.1 になった．
  `README.Rmd` の `remotes` 修正も取り込んだ．
- **段階 2 (基準線) を完了した**．
  - `devtools::check()` は変更の前後とも **0 errors / 0 warnings / 0 notes** (R 4.6.1)．
  - `DESCRIPTION` に `BugReports` を追加した．
  - `devtools::document()` を実行した．roxygen2 が 8 系になり
    `RoxygenNote` → `Config/roxygen2/version`，`NAMESPACE` の `importFrom` が複数行形式に
    変わったが，**`man/*.Rd` の内容に差分は無かった**．
  - `README.Rmd` に `set.seed(1)` を入れた．`ind_val()` が並べ替え検定のため，
    従来は `build_readme()` のたびに p 値と全 PNG が変わっていた．
    再実行して**差分ゼロ**になることを確認した．
  - `README.md` と `man/figures/README-*.png` を再生成した．
- **段階 3 (品質) を完了した**．`check()` は 0/0/0，テストは 108 パス・警告 0．
  - **`pcoa` のバグを直した (`R/ordination.R`)**．
    `res$st_scores <- ord$` と `$` の後ろが空のまま行が終わっており，
    R がコメントを飛ばして次行を続きとして解釈するため，
    `res$eig_val <- ord$eig` が丸ごと飲み込まれていた．
    その結果 `st_scores` に固有値のベクトルが入り，`eig_val` は設定されなかった．
    構文としては正しいので `R CMD check` は素通りしていた．
  - `ca` と `dca` も距離法を使わないので `distance_method` を `NULL` にした
    (`pca` に合わせた．従来は未使用の `"bray"` を記録していた)．
  - `df2table()` の `pivot_wider()` を `dplyr::all_of()` で包み，
    tidyselect の非推奨警告 60 件を解消した．
  - テストを追加した (`cluster`, `convert`, `one2multi`, `ind_val` は新規，
    `ordination` は拡充)．3 本 → 35 本．
    既存の `expect_equal(res_ord$sdev, res_pca$eig_val)` は
    **両辺とも NULL で素通りしていた**ので比較先を直した．
- **段階 4-5 (リリース準備) を完了した．CRAN 提出だけが残っている**．
  - 版数を 0.2.2 に上げ，`NEWS.md` に 0.2.2 の項を書いた．
    `DESCRIPTION` の `URL:` をカンマ区切りにし，`Suggests:` の余分なコンマを消した．
  - **4 環境すべてで 0 errors / 0 warnings / 0 notes**．
    ローカル Windows R 4.6.1，win-builder R-devel (r90413)，
    rhub の linux / macOS / Windows (いずれも R-devel)．
  - rhub は 2.x から GitHub Actions 方式なので `.github/workflows/rhub.yaml` を追加した
    (`rhub::rhub_setup()` が生成．**デフォルトブランチに無いと動かない**)．
    実行は `$env:GITHUB_PAT = (gh auth token)` を設定してから
    `rhub::rhub_check(platforms = c('linux','macos','windows'))`．
  - `develop` を `main` へ `--no-ff` でマージし，**タグ `v0.2.2`** を付けて push した
    (このリポジトリで最初のタグ)．pkgdown のデプロイも成功した．

## コミット履歴 (2026-08-22 時点，直近)

以後は `git log` を正とする．

- `aa29ffa` Merge branch 'develop' for 0.2.2 (main，タグ `v0.2.2`)
- `84585b5` add the R-hub v2 workflow
- `0b7b92b` prepare release 0.2.2
- 段階 3: pcoa 修正 → ca/dca の distance_method → tidyselect 非推奨 → テスト追加 の 4 つに分けた
- `fbe6b4a` rebuild README.md and figures (生成物)
- `2f26e16` set the seed in README.Rmd for reproducible output (生成元)
- `dd943e0` add BugReports and re-document with roxygen2 8.1.0
- `3db5453` Merge branch 'main' into develop
- `79ba137` add .claude/CLAUDE.md with project notes
- `b00f309` Merge branch 'develop' (main の先端)

## 進捗の記録 (2026-08-22 〜 08-27，CLAUDE.md から移動)

- 更新: 2026-08-27 09:12 (JST)
  **TWINSPAN と Modified TWINSPAN を R で実装した** (公表された記述からの実装．原典 FORTRAN は未参照)．
  `tw_ra()` が `vegan::cca()` の第1軸と完全一致することを確認し，新規 49 検査を含む全 185 テストが成功．
  **原典 FORTRAN のライセンスは MIT と判明** (jarioksa/twinspan)．clean-room は不要になった．

- 更新: 2026-08-23 (JST)
- **CRAN から 0.2.2 の受理連絡 (auto-check OK) が届いた．積み残しの手順をすべて終えた**．
  `develop` を `main` へマージし (`CRAN-SUBMISSION` の食い違いを解消)，
  `main` の `DESCRIPTION` を `0.2.2.9000` に上げてこの運用の作法どおり開発版へ戻した．
  `develop` も `main` に追随させて版数をそろえた．**push は未実施 (次の一手)**．

- 更新: 2026-08-22 19:05 (JST)
- **CLAUDE.md の書き方ルール (todo 直下で確定) をこのプロジェクトにも適用した**．
  段階ごとの作業ログ (08-18 〜 08-21) と直近のコミット履歴を `.claude/notes/history.md` へ移し，
  本体には現在の状態・積み残しだけを残した．CRAN 提出まわりの現在の状況・積み残しは変更なし．

- 更新: 2026-08-22 18:09 (JST)
- **0.2.2 を Web フォームから手動で提出し，確認メールのリンクも踏んで完了した**．
  疎通確認 (同日) で受付が開いていることを確かめたうえでの提出．
  `CRAN-SUBMISSION` は 0.2.2 (2026-08-22 09:06:50 UTC) に自動更新されていた
  (手動提出でも更新されると分かった．前回の記述は誤り)．

- 更新: 2026-08-22 (JST)
- **CRAN 提出サーバへの疎通を再確認した．提出可能な状態**．
  `https://xmpalantir.wu.ac.at/cransubmit/` は HTTP 200，フォームの入力欄も通常どおり表示．
  ページ内の「受付停止」の文言は `<!-- -->` でコメントアウトされた 2017/2018 年の古い告知で，
  現在アクティブな告知は無い．
  準備 (版数 0.2.2，`cran-comments.md` 4環境 0/0/0，タグ `v0.2.2` push 済み) は整っている．

## 現在の状態から送ったもの (2026-10-05)

- 更新: 2026-09-02 09:05 (MATUTOSI_DP)
  **黙って結果が壊れるバグ 6 件を直し，テストを 216 → 257 に増やした** (0 失敗)．
  shdi の NaN・ind_val の並べ替え無効・cls_add_group の全 NA・dist2df の 0 距離消失・
  ordination の不明メソッド・ord_add_group の未使用引数．README も再生成．

## 現在の状態から送ったもの (2026-09-26)

- 更新: 2026-08-27 (JST)
  **原典 TWINSPAN と完全一致に到達した**．dune・sipoo・varespec・mite・BCI・pyrifos の
  6 データで，**標本の分類も種の分類も，群・番号・固有値まで原典と一致**する．
  決め手は「種の分類は指標種を使わない (`MIND = 0`)」ことだった．

## 現在の状態から送ったもの (2026-09-03)

- 更新: 2026-08-27 (JST)
  **原典 FORTRAN を読んで同じ分割手順を実装し，`polish = "hill"` を既定にした**．
  **dune・varespec・mite・sipoo・BCI の 5 データで，階層のすべてのレベルの分類が
  原典と完全一致** (ARI = 1.000)．固有値も一致．全 216 テスト成功．

- 更新: 2026-08-27 11:13 (JST)
  **TWINSPAN の一式を `develop` へ merge した**．README に節を足して `build_readme()` で再生成し，
  **ecan で初めての vignette** (`vignettes/twinspan.Rmd`) を新設．merge 前の `R CMD check` で
  `as.hclust` の総称関数を import していない不具合が見つかり修正 (**0 errors / 0 warnings**)．
  `develop` を push 済み．

## 2026-12-22 (まとめる前の「次にやること」)

### 積み残し

**【完了 2026-10-05】0.3.0 は CRAN に受理された** (提出・確認リンク・受理が同日．
自動チェックは r-devel の Linux・Windows とも OK)．タグ `v0.3.0` (`66f835f`) を push し，
版数を `0.3.0.9000` に上げて `main` と `develop` の両方へ入れた．
**次の提出は CRAN の目安から 2026-11-05 以降** (急ぐ理由が無ければ 12 月)．

- 版数上げは `develop` でコミットして `main` へ merge した (前回は `main` 側で直接)．
  この PC で `git checkout main` が `unable to write new index file` で途中停止し，
  作業ツリーだけが `main` の内容になったため．以後は `git merge-tree --write-tree` と
  `commit-tree` で，作業ツリーを切り替えずに `main` を進めている．

0.2.2 の CRAN 対応はすべて完了 (受理・main マージ・版数上げ・push まで済み)．

**【変更 2026-09-26・ユーザ指示】次の CRAN 提出は 2026-10-05，版数は 0.3.0**．
0.2.2 の提出 (08-22) から約 1.5ヶ月で，CRAN の目安「1〜2ヶ月」の範囲内．
以下は 09-02 に「10-23 以降」と決めたときの根拠 (記録として残す)．

- CRAN の方針は「**1〜2ヶ月に1回より頻繁にはしない**」
  ("no more than every 1-2 months" seems appropriate．
  <https://cran.r-project.org/web/packages/policies.html>)．
  **0.2.2 の提出は 2026-08-22 (受理 08-23)** なので，1ヶ月なら 09-22，2ヶ月なら 10-23．
- **2ヶ月側を採る**．急ぐ理由が無く，TWINSPAN は公開前で実利用を経ていない．
  急いで 0.3.0 を出して数週間後に 0.3.1 を出すのが，CRAN が最も嫌う形になる．
  今回のバグ6件も読み直しで見つかったもので，詰める余地がまだある．
- **版数は 0.2.3 ではなく 0.3.0**．TWINSPAN 一式・vignette の新設・
  引数名の変更 (`include_self`) を含み，パッチ番号では実態を表さない．
- **例外**: CRAN から check の失敗や依存の変更で連絡が来たら，
  **期間を待たずに直ちに出す**．この目安の対象外．
- 提出直前にやること: `DESCRIPTION` を 0.3.0 に上げる →
  `NEWS.md` に日付を入れる → `cran-comments.md` を更新 →
  `check(--as-cran)` を回し直す．

TWINSPAN (`develop` へ merge 済み．詳細は [notes/twinspan.md](notes/twinspan.md))

- **【決定 2026-08-27】pure R の独立実装のままとし，現時点では原典との完全一致は追わない**．
  `?twinspan` に既知の差異と，原典どおりの結果が要る場合の案内 (jarioksa/twinspan) を明記済み．
- **【訂正 2026-09-02】`max_depth` の既定は 6** (原典の `levmax`)．
  2026-08-27 にいったん 7 にしたが，実測に合わせて 6 に戻してある．
- **【完了 2026-08-27】README への記載，vignette の新設，`develop` への merge**．
1. **【完了 2026-09-02】`devtools::check(--as-cran)` を通した**．
   **Status: OK (0 errors / 0 warnings / 0 notes)**．vignette を足した後も問題なし．
2. **【完了 2026-09-03】`main` へ merge して push した**．
   `.github/workflows/pkgdown.yaml` の trigger は `main`/`master` への push なので，
   これで pkgdown サイトに vignette が載る (`develop` への push では走らない)．
