---
plan_id: ai-research-value-post
status: in-progress
created: 2026-12-06
updated: 2026-12-06
priority: medium
next_actor: user
next_action: "grill-me で本人から論点を聞き取る (読者, 中心の主張, 3 つの主題のつなぎ方, 対話の草稿から移す論点, XBRL の論文の公開先と著者の表記). 本文は本人が書く"
---

# ブログ記事: AI の自律研究の実験と, 研究者と教育に残るもの

## メタ情報

- **状態**: in-progress (2026-12-06 起票. 素材の整理と記事の本数を本人が決めた段階)
- **作成日**: 2026-12-06
- **最終更新**: 2026-12-06

## 概要

本人の構想 (2026-12-06) による次の記事. 自律研究の実験の結果, 研究者が AI を使って何をするべきか, AI を前提にした教育は 10x (東大の類型の最後の段階) 以外なくなるだろうという意見, の 3 つを 1 本で書く. 本文は本人が書く.

## 動機

本人の原文 (2026-12-06): 「次に書くblog 記事で扱います. 自律研究実験の結果と, 研究者がAIを使って何をするべきか, AI前提の教育が10x(東大のレベルの最後の1つ)以外なくなるだろうという意見を書きます.」

## 設計 (2026-12-06 本人の決定)

- **本数**: 3 つの主題を 1 本にまとめる (AUQ). 中心の筋の候補は「人間の価値が残るとしたら何か. それを定義し識別できなければ, 人間の知的な仕事は速さと費用で負ける」(本人のメモ). 確定は grill-me で.
- **対話の記事 (ai-teaching-post の節「対話の記事」) は取りやめ, 一部の論点だけをこの記事へ移す** (AUQ). 移す論点は grill-me で本人が選ぶ. 候補: 評価制度は研究労働が希少だったことの代理指標で, 生産の費用が下がると壊れる / 希少なまま残るのは何が面白いかの判断と, 他人からの信頼 / 学生 with AI より AI 単独が有用で任せる仕事がない (正統的周辺参加の経済的な前提の崩れ) / 推論の限界が破られても把握と行為の限界は残る. なお「手間が消えて何も残らない」と「クエスチョンバースト」は公開済みの「AI を前提とした講義とは?」に取り込み済み. 草稿 `_scratch/ai-dialogue-post/post.md` は素材として残す.
- **10x 学習法の具体的な設計は別の記事にする** (AUQ. plan `ai-10x-learning-post`). この記事からは主張の根拠として参照する.
- 記事を書く前に grill-me で論点を本人から聞き取る (以前, agent の初期案が本人の論点からずれたため).

## 素材

| 素材 | 出所 (手渡し) | 状態 |
|---|---|---|
| 本人のメモ「価値のある研究の基準を人間が確立する必要がありかつそれをAIが自立出来ないという条件」. 説明「何か人間の価値が残るとしてそれが定義及び識別できない場合には人間の知的な仕事は速度とコストで淘汰される」 | assistant 2026-12-06 (次の記事の素材) | 記録のみ |
| 東大 utelecon「授業課題・取り組みにおける AI 利用範囲の類型と表示」 https://utelecon.adm.u-tokyo.ac.jp/gen-ai/education/ai-use-policy-levels/ | 同上 | 未読 |
| AI を著者にした XBRL の論文 (統合版). PDF: `~/Developer/Research/xbrl-rounding-consistency/review/writing-style/merged.pdf` (50 頁, commit 9ceaebc). source は同 repo の `LaTeX/`. 題 "Do the Rounded Numbers Add Up Together? Joint Rounding Consistency of XBRL Calculation Relationships", 著者 Claude Fable 5.2. 実験の記録は同 repo の REPORT.md, PROGRESS.md, DECISIONS.md, review/ | assistant 2026-12-04 (事例として公開), xbrl-rounding-consistency 2026-12-04 (本体) | PDF の存在を確認予定. 公開先と著者の表記は未決 |
| iwashi86 の post (論文執筆が能力の signal にならなくなった. 老舗学術誌の週間投稿数がピークで 112 本) https://x.com/iwashi86/status/2128036461572149392 | assistant 2026-12-04 | 元のエントリは未取得 |
| 対話の記事の草稿 `_scratch/ai-dialogue-post/post.md` | desktop_app 2026-12-02 | 一部の論点を移す |

## 論文の公開で決めること (手渡しの要求)

XBRL の論文を公開するときの状態 (REPORT.md 6 節の要約): 本人は学術誌に投稿しない. 統合版は模擬査読も比較評価も受けていない. 人は証明を読んでいない. 引用文献 9 件は委譲先の読解だけに拠る. 実データの節は公開の提出書類 496 件で, 実例の数値は実在の提出書類のもの. Data Availability の文は現状と合わないので公開するなら直す (原稿の修正は xbrl-rounding-consistency の側で行う). repo は remote が無い.

- [ ] 公開先の候補 (arXiv, SSRN, Zenodo, blog への PDF の設置, GitHub での repo の公開など) と, 各公開先が AI を著者として認めるかの表を作り, 本人に示す.
- [ ] PDF を blog repo に写すかを本人が決める.

## ロードマップ

1. [x] 素材の整理と記事の本数の決定 (2026-12-06).
2. [ ] grill-me で論点を聞き取る.
3. [ ] 公開先と AI 著者の規程の表 (上の節).
4. [ ] 本人が本文を書く. agent は表記と出典を整える.
5. [ ] 別ベンダの reviewer に見てもらい, 公開する (push は本人の承認後).

## 未解決事項 / リスク

- 論文の実例の数値は実在の提出書類のもの. 掲載の可否は本人の判断.
- AI を著者にできない公開先がある.

## 関連ファイル

- `posts/2026-12-02-ai-teaching.md` (「AI を前提とした講義とは?」. 前の記事)
- `plan/in-progress/ai-teaching-post.md` (対話の記事の経緯)
- `plan/proposed/ai-10x-learning-post.md` (10x 学習法の記事)

## 変更履歴

- 2026-12-06: 作成 (手渡し 9 件の整理と本人の決定)
