# ecan (R パッケージ)

生態学の解析 (序列化・クラスタリング・多様度・指標種分析) を支援する R パッケージ．
`stats`・`vegan`・`labdsv` などのラッパを揃え，一貫した書き方で使えるようにしている．
CRAN 公開済み (最新リリース 0.3.0．2026-10-05 受理)．

- CRAN: <https://CRAN.R-project.org/package=ecan>
- GitHub: <https://github.com/matutosi/ecan>
- pkgdown サイト: <https://matutosi.github.io/ecan/>
- shiny 版 (ほぼ同じ機能): <https://matutosi.shinyapps.io/ecanvis/>

## ディレクトリ構成

| パス | 内容 |
| --- | --- |
| `R/` | 関数の本体 (`ordination.R`, `cluster.R`, `diversity.R`, `ind_val.R`, `one2multi.R`, `convert.R`, `layer_construction.R`, `gen_example_layer.R`, `read_biss.R`, `utils*.R`) |
| `man/` | roxygen2 が生成する `.Rd`．**手で編集しない** |
| `man/figures/` | README 用の PNG (`README.Rmd` の knit で生成) |
| `tests/testthat/` | テスト |
| `vignettes/` | vignette (`twinspan.Rmd`．2026-08-27 に新設) |
| `docs/` | pkgdown の出力．`.gitignore` 済みで，GitHub Actions が `gh-pages` へデプロイ |
| `.github/workflows/pkgdown.yaml` | pkgdown のビルドとデプロイ |
| `inst/`, `tools/` | 付随データ・補助ファイル |

## 主な公開関数

- 序列化: `ordination()`, `ord_plot()`, `ord_extract_score()`, `ord_add_group()`
- クラスタリング: `cluster()`, `cls_color()`, `cls_add_group()`
- 距離: `distance()`, `dist2df()`
- 多様度: `shdi()` (種数・Shannon・Simpson など)
- 指標種分析: `ind_val()`
- TWINSPAN: `twinspan()`, `pseudospecies()`, `tw_ra()`, `tw_downweight()`,
  `tw_inertia()`, `tw_preference()`, `tw_hill_const()`, `tw_two_way()`
  (Modified TWINSPAN も `twinspan(modified = TRUE)` で)．
  **既定の `polish = "hill"` は原典 TWINSPAN の分割手順そのもので，
  5 データで分類が原典と完全一致する**．`polish = "ecan"` で従来の挙動．
- データ変換: `df2table()`, `table2df()`, `one2multi` 系 (`is_one2multi()` など)
- その他: `gen_example()`, `read_biss()`, `draw_layer_construction()`, `pad2longest()`

## 開発の作法

- **ブランチ運用: 開発は `develop`，公開は `main`**．
  `main` へは `develop` からマージする (直接コミットしない)．
  リリース後の版数は `main` 側で `x.y.z.9000` の開発版に上げる運用になっている．
- `R/` の roxygen コメントを直したら **`devtools::document()`** で `man/` を再生成する．
- README は **`README.Rmd` が原稿**．`README.md` と `man/figures/README-*.png` は
  `devtools::build_readme()` (knit) で生成するので，`README.md` を手で直さない．
- リリース前は `devtools::check()` (できれば `--as-cran`) を通す．
- 版数を上げたら `NEWS.md` に日付と変更点を追記する．
- CRAN 提出の記録は `CRAN-SUBMISSION` (提出時に自動更新される)．

## check の生成物の後始末

- **`R CMD check` などで作られる `*.tar.gz` は，役割が終わったら削除する**．
  結果を確認し終えたら (CRAN へ出す場合は提出が済んだら) 消してよい．
  DESCRIPTION とソースから何度でも作り直せるため，残しておく理由がない．
- 同じ理由で，`*.Rcheck/` (check の作業ディレクトリ) も確認が済んだら消す．
- 補足: `*.tar.gz` を作るのは `R CMD build` / `devtools::build()` で，
  `devtools::check()` は既定で一時ディレクトリに作るためプロジェクト直下には残らない．
  プロジェクト直下に残るのは `R CMD build` を直接実行したときが多い．
  どちらの経路でできたものでも，見つけたら消す．

## 進捗状況

**CRAN 提出の手順・段階ごとの作業ログ・過去のコミット履歴は
[.claude/notes/history.md](notes/history.md)**．

**TWINSPAN の方針・ライセンス調査・実装の構成・原典との差異は
[.claude/notes/twinspan.md](notes/twinspan.md)**．
**原典 FORTRAN を読んで分かった仕様と，一致に至るまでの詰めは
[.claude/notes/twinspan_fortran.md](notes/twinspan_fortran.md)**．
**実装の際にユーザが入力したプロンプトは
[.claude/notes/twinspan_prompts.md](notes/twinspan_prompts.md)** (2026-08-27 の1セッション分)．

### 現在の状態

- 更新: 2026-10-05 10:46 (このセッション，MATUTOSI_DP)
  **0.3.0 を CRAN へ提出し，同日に受理された** (タグ `v0.3.0`，版数は `0.3.0.9000` へ)．提出前に `ind_val()` の群を因子の水準順に直し，
  `read_biss()` の例を同梱の JSON (`inst/extdata`) に替えた．check は手元・win-builder・R-hub (3 OS) とも 0/0/0．

- 更新: 2026-09-26 09:24 (MATUTOSI_DP)
  **CRAN への 0.3.0 の提出日を 10-05 に変更した** (ユーザ指示．旧予定は 10-23 以降)．

- 更新: 2026-09-03 17:45 (x280-home)
  **`develop` を `main` へ merge し，GitHub の `main` を最新にした**．
  併せて README の Installation 節に，**GitHub 版は CRAN 版より進んでいて一致しない**ことと，
  未公開の `twinspan()` を含む旨を明記した (`build_readme()` で再生成)．
  CRAN 提出は予定どおり 2026年10月下旬・0.3.0 のまま (今回は提出しない)．

- それ以前は [notes/history.md](notes/history.md) を見る．

### 未了・次にやること

**するべきことはこの一覧だけに書く** (ほかの節には番号で指す)．終わったら行を消し，経緯は [history](notes/history.md) へ．
2026-12-22 にまとめる前の記述は history の「2026-12-22 (まとめる前の「次にやること」)」に原文がある．

#### C. 相手待ち・別の機会

1. **次の CRAN 提出**．目安は 2026-11-05 以降 (CRAN の方針は「1〜2ヶ月に1回より頻繁にはしない」．前回 0.3.0 は 10-05)．CRAN から check の失敗や依存の変更で連絡が来たら，期間を待たずに直ちに出す．
   提出直前に，`DESCRIPTION` の版数を上げる → `NEWS.md` に日付を入れる → `cran-comments.md` を更新 → `check(--as-cran)` を回し直す．手順は [notes/history.md](notes/history.md)．
2. **pkgdown サイトに TWINSPAN の vignette が載ったことを確認する** ([notes/twinspan.md](notes/twinspan.md)．状態未確認)．
3. **`pyrifos` の深い分割の差** (同点の破り方の違いとみられる．[notes/twinspan.md](notes/twinspan.md)．6 データで原典と一致したという記述と食い違うため，状態未確認)．

### CRAN 対応と開発の決まり

- 版数上げは `develop` でコミットして `main` へ merge した (0.3.0)．この PC で `git checkout main` が `unable to write new index file` で途中停止したことがあり，以後は `git merge-tree --write-tree` と `commit-tree` で，作業ツリーを切り替えずに `main` を進めている．
- TWINSPAN の `max_depth` の既定は 6 (原典の `levmax`)．

### 2026-09-02 の点検で直したもの

**バグ** (いずれも実測で再現を確認してから直した．テストを先に足して落ちることを見た)

- `shdi()`: abundance に 0 があると `h` が NaN になっていた (`0 * log(0)`)．
- `ind_val()`: 並べ替えが効いていなかった．`res$ind.val` が代入前の labdsv の結果を
  指し，成分名 (`indval`/`pval`) に部分一致しないので `NULL` になっていた．
- `cls_add_group()`: 標本が1つでも `df` に無いと**全ラベルが NA** になっていた
  (`pad2longest()` の `max()` が NA を返すため)．
- `dist2df()`: 対角を外す `filter(dist != 0)` が，別プロット間の距離 0 も落としていた．
- `ordination()`: 未知の `o_method` で `switch` の末尾のカンマ (`fspa` の名残) により
  無関係なエラーが出ていた．
- `ord_add_group()`: `group` 引数が完全に未使用だった (今は必ず残す)．

**その他**: `tw_hill_const()` の `@return` に `mz_out` を追加，`polish = "hill"` が
定数 (`frq_lim`・`cwt_min`) を実際に使うようにした (値は同じで結果は不変)，
`ordination()` の無操作な `res$d_method <- NULL` 3 か所を削除，
`inculde_self` を `include_self` に改名 (旧名も受ける)．

**テスト**: 216 → 257 検査．重複していた検査 (無操作の代入の検査，
`tw_two_way()` の重複，seed の 2 ブロック，`draw_layer_construction()` の 2 ブロック) を整理．

いつか

1. ~~`ind_val()` の群の並びは「df に現れた順」で，因子の順ではない~~
   → **【完了 2026-10-05】因子なら水準の順，それ以外は `sort()` の順にした** (0.3.0 に入れた)．
2. 段階 3 の修正の後に `build_readme()` を回し，`README.md` に差分が出ないことは確認済み
   (README は `pcoa` を載せていないため)．

### コミット履歴 (直近)

- `10b7b0e` bump version to 0.2.2.9000 for development (main)
- `95e6382` Merge branch 'develop' (main，CRAN-SUBMISSION の食い違いを解消)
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
