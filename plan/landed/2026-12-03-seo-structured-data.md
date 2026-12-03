---
plan_id: seo-structured-data
status: landed
created: 2026-12-03
updated: 2026-12-03
priority: low
next_actor: user
next_action: "なし (完了). 本人の作業も 2026-12-03 に済んだ"
---

# 検索エンジンと LLM に向けたメタ情報の整備

## メタ情報

- **状態**: landed
- **作成日**: 2026-12-03
- **最終更新**: 2026-12-03

## 概要

検索結果, SNS での共有, LLM の検索と回答にサイトが載りやすいように, OGP, 構造化データ (JSON-LD), llms.txt をテンプレートと生成器で出す.

## 動機

2026-12-03 に, 不具合の修正 (ページごとの meta description, title の順, sitemap へのトップ等の追加, robots.txt) を commit 522df75c で入れた. 残る対策のうち, テンプレートと生成器で済むものをこの計画にまとめる. robots.txt は本人の判断で AI のクローラを含めて全体を許可した.

## 設計

1. **OGP と Twitter Card**: `templates/default.html` に `og:title`, `og:url`, `og:type` (記事は article, 他は website), `og:image`, `og:site_name`, `twitter:card` を足す. `og:url` は canonical があればその値, 無ければ siteRoot と url から作る. title と description は escape した値を使う (commit 522df75c の metaDescription と同じ扱い).
2. **JSON-LD**: 記事に `BlogPosting` (headline, author, datePublished, dateModified), 講義の並びと分野に `Course` か `LearningResource`, トップに `Person` を出す. `Person` の `sameAs` に researchmap, ORCID, GitHub, Hackage を並べる (URL は本人に確かめる). JSON の文字列は Haskell 側で JSON として escape して作る (template で組み立てない).
3. **llms.txt**: サイトの概要と主要なページ (ExchangeAlgebra, 講義の並び, 分野, 主要な記事) を Markdown で列挙し, 生成器で `/llms.txt` に出す. 主要な LLM が公式に読むとは表明していないので, 手で保守しない形に限る.

## ロードマップ

1. OGP と Twitter Card: 2026-12-03 に commit dc24ae80 で完了 (画像はサイト共通の 1 枚)
2. JSON-LD: 2026-12-03 に commit d3ff594f で完了 (sameAs は本人が指定した 5 件)
3. llms.txt: 2026-12-03 に commit 3ff4b7da で完了 (旧 dsp のページは入れない)
4. description: 2026-12-03 に commit 7e5c5fa3 で完了. 本人の選択で, 手書きは主要な 5 ページだけにし, 他は build のときに本文の最初の段落から作る (約 340 ページ).

本人の作業 (この計画の外): Google Search Console と Bing Webmaster Tools に sitemap を登録する. Hackage, GitHub の README, researchmap からこのサイトへリンクを張る.
2026-12-03 の状況: Search Console への sitemap の送信と Bing Webmaster Tools への登録を本人が済ませた. researchmap は整備済み. ExchangeAlgebra の README と Hackage からはリンクを張らないと本人が決めた. GitHub のプロフィールの Website 欄にも本人がこのサイトを入れた.

## コスト見積もり

1〜3 は合わせて半日程度. 4 は下書きの生成は機械的で, 本人の確認に時間がかかる.

## 未解決事項 / リスク

なし. 本人の作業 (Search Console と Bing Webmaster Tools への sitemap の登録, 外部からのリンク) はロードマップの末尾に記録した.

## 関連ファイル

- `templates/default.html`
- `templates/sitemap.xml`
- `src/Main.hs` (metaDescriptionField, sitemap の生成)
- `robots.txt`

## 変更履歴

- 2026-12-03: 作成. 不具合の修正は commit 522df75c で先に入れた.
- 2026-12-03: OGP と Twitter Card を入れた (commit dc24ae80).
- 2026-12-03: JSON-LD を入れた (commit d3ff594f). dateModified は lastmod の扱いと合わせて未着手.
- 2026-12-03: llms.txt を入れた (commit 3ff4b7da).
- 2026-12-03: description の自動抽出を入れ, 仮置きの「資料」を消した (commit 7e5c5fa3).
- 2026-12-03: 更新日を git の最終 commit 日に替え, dateModified を足した (commit a5eb774f). landed.
