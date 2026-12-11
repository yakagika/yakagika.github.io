---
plan_id: latex-lecture-2026-12-11-feedback
status: landed
created: 2026-12-11
updated: 2026-12-11
priority: medium
---

# 2026-12-11 の LaTeX の授業の内容を共通資料へ反映する

## メタ情報

- **状態**: landed (2026-12-11 テンプレートを push し, サイトを公開した (7a11ad37). Windows での確認は common-agent-literacy-material の next_action (3) へ移した)
- **作成日**: 2026-12-11
- **最終更新**: 2026-12-11
- **対象**: `lectures/common/latex.md`, `lectures/common/agent.md`, `courses/dsproj/writing.md`,
  テンプレートリポジトリ `yakagika/ssi-paper-template` (public), `images/common/latex/` (図)
- **関連計画**: [../landed/2026-11-24-common-latex-material.md](../landed/2026-11-24-common-latex-material.md) (latex.md の初版),
  [common-agent-literacy-material.md](common-agent-literacy-material.md) (agent.md)
- **材料**: 授業の録音の文字起こし `_scratch/latex-lecture-2026-12-11/` (Whisper large-v3-turbo. 無音区間の反復と固有名詞の誤変換を含む), 板書の写真 (会話で受領)

## 概要

2026-12-11 の特別講義で LaTeX の導入を説明した際に話した内容 (ファイルの役割の分離, AI との相性, 文献を集めるルールとハーネス, 論文の構成) のうち, 資料に無いものを共通資料と科目のページへ入れる.

## 動機

授業では資料に無い説明を口頭と板書で補った. 特に文献の扱い (PDF を保存したものだけを使う, bib に入れる, 本文を読んで確かめる) と, AI にルールを守らせる強さの段階 (会話 < memory < AGENTS.md < lint と hook) は, 資料に書かれていないと学生が後から確かめられない. また TeX Live のインストールが授業時間内に終わらなかった.

## 設計

本人の裁定 (2026-12-11, AUQ):

- 範囲は案の全部 (latex.md, agent.md, dsproj の論文と発表の回).
- 文献の PDF の置き場所は, テンプレートに `literature/` を用意し, PDF は `.gitignore` で外す. 本文を確かめた記録 (md) だけを記録して教員と共有する.

### latex.md

1. 冒頭の「LaTeX で原稿を書く理由」に, 板書のファイルの役割の図を概念図 (SVG → PNG) で置く. 様式 (`.cls`, `.sty`, 文献の書式 `.bst`), 本文 (`.tex`, 図の位置と引用の指示), 文献 (`.bib`) を build して PDF になる. 様式を替えれば体裁が一度に変わり, Word は一体なので書き直しになる, を本文に書く. クラスとスタイルの違いは 1 文で補う.
2. 理由に 2 点を足す: AI との相性 (docx は書式のタグを含む XML なので AI が読む量が増え, 差分も読みにくい. LaTeX はテキストなので git で前の版に戻せる), 数式 (LaTeX は数式の組版のために作られた).
3. 前書きに「エージェントに頼めば環境は作れるが, 設定を自分で読んで変えられるように一度は手で行う」を入れる.
4. 冒頭の warn か TeX Live の節に「授業の前の週に入れ始める」を入れる.
5. 「テンプレートの中身」のファイルの表を, 図の区分 (様式, 本文, 文献) の順に並べ替え, `literature/` の行を足す.
6. 「原稿の書き方」の小節「参考文献」を, 独立した大節「参考文献を集めて管理する」に移す. 小節: 3 つのルール (保存, bib, 本文の確認) とその理由 (論文サイトの多くは AI のアクセスを止めており, AI は要旨しか読めないのに内容を推測で書く) → PDF を `literature/` に保存する → bib に入れる (AI に書かせてよいが, 誤りはそのまま捏造になるので照合する) → 本文を確かめて記録する (確認の手順は dsproj の LLM の回と agent.md の skill `lit-verify` へリンクし, 重複して書かない) → `\cite` と書式 (既存の内容) → 検査の script.
7. 演習 Exercise LATEX-4 を足す: 文献 3 件の PDF を保存し, bib に入れ, 本文の確認を記録し, 引用して, 検査の script が通ることを確かめる.

### テンプレートリポジトリ

- `literature/` (説明の README と `.gitkeep`), `.gitignore` に `literature/*.pdf`.
- 本文を確かめた記録の様式 `literature/<bib のキー>.md` (書誌, 読んだ箇所, 要約, 原稿のどこで何の根拠に使うか). agent.md の `lit-verify` の様式に揃える.
- 検査の script (lint): `paper.tex` の `\cite` のキーごとに, `references.bib` にあるか, `literature/<キー>.pdf` と `literature/<キー>.md` があるかを確かめ, 欠けていれば一覧を出して失敗する. 言語は Python (共通資料の Python の回で導入済み) で, 標準ライブラリだけを使う. ビルドを止めないように latexmk には組み込まず, 手で実行するか hook から呼ぶ.
- `AGENTS.md` の見本 (3 つのルールと, 引用の前に検査の script を走らせること).

### agent.md

- 新しい節「決まりを守らせる強さ」: 会話での指示 (session が切れると消える) < memory < `AGENTS.md` (毎回読む) < lint と hook (必ず実行される). lint は文章や code の中のパターンを機械的に検査するもの, hook はエージェントの操作 (ファイルの書き込みなど) の前後に決まった command を走らせる仕組み. 例は, `.tex` を書き換えたら上の検査の script を走らせる hook.
- codex の hook の現在の仕様 (設定ファイルの場所, 発火の契機) は書く前に公式の文書で確かめる. hook が使えないか不安定なら, 例は「lint を `AGENTS.md` から毎回走らせ, 最後は人が走らせる」に留め, その旨を書く.

### courses/dsproj/writing.md

- 「論文の構成」に, 大きな主張を小さな主張と根拠 (先行研究か分析の結果) で支える構造と, 書く順 (方法から書く, 序論は箇条書きから, 結果と考察は分析を進めながら, 題目と概要は最後) を加える. 「各節の書き方は講義で扱います」は残りの内容に合わせて直す.

## ロードマップ

- [x] Phase 1: latex.md の図 (SVG), 理由の 2 点, 方針の段落, TeX Live の案内, ファイルの表 (2026-12-11)
- [x] Phase 2 (push 前): テンプレートリポジトリ. 作業 clone `~/.isolated-checkouts/ssi-paper-template-lit` に 2 commit (660ff0b, 53d68da), 未 push. `AGENTS.md` の見本はテンプレートに入れず latex.md の本文に載せた (agent.md の「AGENTS.md を配布しない」方針と揃えるため). script に `--hook` (欠けがあれば stderr + exit 2) を足した.  (`literature/`, `.gitignore`, 記録の様式, 検査の script, `AGENTS.md` の見本). clone してゼロからビルドし, 検査の script が通ること, 欠けたときに失敗することを macOS で確かめる. public なので push は本人の承認の後
- [x] Phase 3: latex.md の大節「参考文献を集めて管理する」と Exercise LATEX-4
- [x] Phase 4: agent.md の節「決まりを守らせる仕組みの強さ」. codex 0.177.0 で PostToolUse + matcher apply_patch の hook を実測し, 書き換え直後に検査の結果がエージェントへ返ることを確かめた (project の trust と hook の trust が要る. 試験で入れた一時 path の trust は ~/.codex/config.toml から外した)
- [x] Phase 5: dsproj の writing.md の論文の構成
- [ ] 検証 (prose_lint 指摘なし, check_callouts は writing.md に囲みが無い警告のみ (元から無い), stack exec main build と check_local_refs は通過. docs/ はビルド後に戻したので, 公開時に rebuild する. 残り: codex の review, Windows での script と hook の確認): `stack exec main build`, publish.sh の参照検査, 本文は writing-style の規約で書き, 別ベンダ (codex) の review を通す. Windows での検査の script の動作は, 既存の Windows VM の確認の機会にまとめて確かめる

## コスト見積もり

Phase 1〜5 で 1〜2 session. 図 1 枚, script 1 本 (50 行程度).

## 未解決事項 / リスク

- テンプレートリポジトリは public. 既に Use this template で作った学生のリポジトリには変更が届かないので, 学生には `literature/` と script を手で足す手順を資料に書くか, 講義で案内する必要がある (Phase 2 で案を出す).
- codex の hook の仕様は未確認.
- 文字起こしの 2 本目の 13 分以降 (学生のエージェントのトラブル対応) は聞き取れず, 反映の対象外とした.

## 関連ファイル

- `lectures/common/latex.md`, `lectures/common/agent.md`, `courses/dsproj/writing.md`, `courses/dsproj/llm.md` (#literature)
- `_scratch/latex-lecture-2026-12-11/`

## 変更履歴

- 2026-12-11: 作成 (授業の録音と板書から案を出し, 本人が範囲と PDF の置き場所を裁定)
- 2026-12-11: Phase 1〜5 の本文を main に書いた (未公開). テンプレートは未 push
- 2026-12-11: codex (Astra) の review 16 件をすべて反映 (5ad91252, テンプレート 98caba3). 演習は LATEX-2/3 を見本の文献のまま進め LATEX-4 で置き換える順に変更 (番号は維持). 検査の script は空の記録・空の PDF・\input・改行を挟む \cite・UTF-16・使えない名前を判定する. hook の例は `uv run tools/check_refs.py --hook` (一番上で codex を起動する前提) に簡素化し, codex 0.177.0 で発火を再確認. Windows での実機確認は未実施 (次に Windows VM で講義資料を確かめるときにまとめて行う)

- 2026-12-11: 本人の承認を得てテンプレートを push (390e582..98caba3) し, publish.sh で公開した. writing.md に囲みが無い警告は, 元から囲みの無いページで, 足した内容 (構造と書く順) に補足や注意へ分けるものが無いので残した
