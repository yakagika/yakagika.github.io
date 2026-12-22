---
plan_id: mulmocast-fd-and-paper-video
status: proposed
created: 2026-12-22
updated: 2026-12-22
priority: low
next_actor: user
next_action: "延期 (2026-12-22 本人). 本人が TDBIOT の repo で動画作成を試しており, その結果できる skill で試す. skill ができたら題材と作り方を決める"
---

# MulmoCast で FD の動画と論文説明の動画を作れるか

## メタ情報

- **状態**: proposed (仕様の調査まで. 導入と試作はしていない)
- **作成日**: 2026-12-22
- **最終更新**: 2026-12-22
- **依頼**: 本人の Todoist 6jCxP2XPh45XmMRH (「mulmo claude は仕様を調査して FD 動画, と論文説明動画 (blog) に使えないか検討」)

## 概要

スライドと読み上げ原稿から動画を作れるので, どちらの用途にも使える見込みがある. ただし動画を作る本体は MulmoClaude でなく
MulmoCast (CLI) と, その前段の MulmoCast-Slides である. 使うなら後の 2 つを直接使う.

## 動機

教員 FD の動画と, 論文を説明するブログ用の動画を, スライドから少ない手間で作りたい.

## 設計

### 3 つの道具の違い

| 道具 | 内容 | ライセンス |
|---|---|---|
| [MulmoClaude](https://github.com/receptron/mulmoclaude) | Claude Code を画面つきで使う汎用のアシスタント. README で動画に触れるのは「ffmpeg は動画生成に必要」の項だけで, 作り方の説明は無い | MIT |
| [MulmoCast](https://github.com/receptron/mulmocast-cli) (2.28.0) | JSON の台本 (MulmoScript) から動画, 音声, PDF を作る CLI | AGPL-3.0 |
| [MulmoCast-Slides](https://github.com/receptron/MulmoCast-Slides) | PPTX, PDF, Markdown, Keynote から, スライドの画像と発表者ノートを取り出して台本と動画にする | MIT |

### 用途ごとの見立て

| 用途 | 作り方の案 | 合うところ | 合わないところ |
|---|---|---|---|
| FD の動画 | 発表者ノートつきの PPTX を MulmoCast-Slides に渡す | 本人が話す部分と AI が話す部分を, スライドごとに録音と音声合成で分けられる (台本の 1 場面ごとに音声ファイルを指定できる) | 前半の「AI の能力を見せるデモ」は画面の録画が要る. 録画は動画の素材として場面に入れる |
| 論文説明の動画 (ブログ) | 公開済みの論文から作ったスライドを同じ手順で動画にする | スライドは画像として取り込まれるので, PPTX や PDF に組んだ数式は見た目のまま出る見込み | MulmoCast 自身の Markdown のスライドに数式の記法があるかは, README と画像の docs に記載が無い |

### 必要なもの

- Node.js, ffmpeg (この Mac には両方ある), PDF と PPTX の変換に ImageMagick と Ghostscript, PPTX にはさらに LibreOffice.
- 音声合成は外部の API (OpenAI, Gemini, Google, ElevenLabs, OpenRouter, Kotodama). ソースの一覧に, 手元の Mac だけで動く音声合成は無い.
- README は OpenAI の API key を必須としている. 全場面に自分の録音と画像を指定すれば key 無しで動く可能性があるが, 未確認.

### 送信される内容

- 音声合成を使うと, 読み上げ原稿が各社の API へ送られる.
- MulmoCast-Slides の `-g` (読み上げ原稿の自動生成) は OpenAI へスライドの内容を送る. 発表者ノートを自分で書けば要らない.
- 画像の指定が無い場面は, 原稿から画像を AI で生成する (意図しない送信と課金になる). 全場面に画像を指定する.
- 未公開の原稿には使わない. 公開済みの論文と, 公開してよい FD のスライドに限る.

## ロードマップ

0. (2026-12-22 本人裁定) MulmoCast での試作は延期する. 本人が TDBIOT の repo で動画作成を試しており, その結果できる skill で先に試す.
1. skill で足りない場合に, MulmoCast で試作するかを本人が決める.
2. 公開済みの論文のスライド 3 枚で, 音声合成と本人の録音の両方の動画を作り, 日本語の読み, 数式の見え方, 字幕を比べる.
3. FD の日時と持ち時間が決まったら, 使うかを決める.

## コスト見積もり

- 音声合成の単価は, MulmoCast のソースにある記録で gpt-4o-mini-tts が出力 100 万 token あたり 12 ドル (2026-07-03 の値). 数分の動画の費用は未実測. `mulmo movie --estimate` で事前に見積もれる.
- API key の発行と課金の設定は本人の作業.

## 未解決事項 / リスク

- API key 無しで動くか, 日本語の読み上げの質, 数式の見え方は, どれも実際に動かして確かめていない.
- FD の日時, 持ち時間, 形式が未定なので, 動画が要るかどうかも決まっていない (計画 ai-own-problem-education-post の FD の項).

## 関連ファイル

- plan/in-progress/ai-own-problem-education-post.md (FD の方針)

## 変更履歴

- 2026-12-22: 作成. 公式の README, 台本の schema, 音声合成の一覧のソースを読んで仕様をまとめた (版, ライセンス, 音声合成の一覧, 録音の指定, 画像の自動生成は原文で確かめた).
- 2026-12-22: 試作の延期を記録した.
