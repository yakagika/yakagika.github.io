---
status: in-progress
next_actor: agent
next_action: "worktree .claude/worktrees/home-selection (branch home-selection) で Home の生成を確かめ, commit → main へ ff-merge → main で stack build → bash publish.sh (本人の指示「Home 画面の表示の選び方をチェック」に続く修正. publish は本人の依頼の範囲)"
---

# Home 画面の各欄の選び方を公開日の順にする

状態: in-progress (2026-12-02 起票)

## 背景

本人の指摘 (2026-12-02): Home 画面の Featured を「AI を前提とした講義とは?」に替えた後, 「Home 画面の research なども更新されていない」.

調べた結果 (`src/Main.hs` の index の生成):

- 3 つの欄とも, 公開日でなくファイルの更新時刻 (`recentByMtime`) で並べていた. 旧講義ページへの移転先の案内や, 記事へのリンク 1 行の追加でも順序が変わる.
- Research: `category: research` かつ `featured: true` の記事だけ. 最新の研究記事 (2026-11-24 の exchangealgebra の manual) は `featured: false` で作られていて漏れていた.
- Lectures: 候補が `lectures/**` の `featured: true` だけで, 11 月に作った講義の並び (`courses/`) と分野 (`fields/`) が出なかった. 移転済みの特別講義 DS の旧ページが上に出ていた.
- Blog: Featured の枠と一覧も `featured: true` の記事を更新時刻の順. 別の記事を編集すると Featured の枠が入れ替わる.

## 決定 (本人の AUQ 回答, 2026-12-02)

- Research: `category: research` の記事を featured に関係なく公開日の新しい順に 6 件.
- Blog: research 以外の記事を公開日の新しい順に. `featured: false` の記事だけ外す. 先頭を Featured の枠にし, 残りを一覧にする (agent 判断で一覧は 6 件までに絞った. 記事が増えても Home が伸びないように).
- Lectures: 講義の並び (データサイエンスプロジェクト, データサイエンス実践) と関数型プログラミングのカード, 分野別の参考資料への入口のカードを `pages/index.html` に直接書く. 講義一覧のページ (`pages/lectures.markdown`) のカードと揃える. 特別講義 (データサイエンス) の旧ページは Home に出さない (講義一覧のページには残る).

## やること

1. [x] `src/Main.hs`: index の選び方を `recentFirst` (公開日) に変え, `featured` 関数を `notHidden` (featured: false を外す) に替え, 使わなくなった `recentByMtime` を消す.
2. [x] `pages/index.html`: Lectures の欄をカードにする.
3. [x] worktree で build し, Home の各欄を確かめた (Research 3 件に manual が入る, Lectures はカード 4 枚, Blog の先頭は「AI を前提とした講義とは?」).
4. [ ] commit → main へ ff-merge → main で `stack build` → `bash publish.sh` (publish.sh には実行権限がない).
5. [ ] 計画を landed へ移す.

## 注意

- 講義の `featured:` (lectures/ の front matter) は Home では使わなくなった. 記事の `featured: false` だけが Home の Blog の欄から外す意味を持つ.
- 講義や分野を足したら, `pages/index.html` と `pages/lectures.markdown` の両方のカードを直す.
