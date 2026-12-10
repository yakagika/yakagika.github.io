---
plan_id: slds-special-panel-data-material
status: proposed
created: 2026-06-21
updated: 2026-12-10
priority: medium
next_actor: user
next_action: "パネルデータ分析を参考資料の独立した分野にするか, 扱う手法の範囲 (固定効果, 変量効果, DID, 動的パネル) と着手時期を本人に確認する"
---

# 特別講義DS: パネルデータ分析 (教材)

## メタ情報

- **状態**: proposed (handoff import, 2026-07-14 処理)
- **由来**: handoff `python-todoist-2026-06-21T16-07-33-259711` (Todoist 6gVFQj8Wg427G6xX, 特別講義DS project)
- **class**: substantive → ユーザ承認待ち

## 内容

「パネルデータ分析」の教材コンテンツを blog repo で作成/整備する (特別講義DS 向け).

## 2026-12-07 の追加

- 動的パネルの推定量: uncorrelated の X (https://x.com/uncorrelated/status/2129364991493259378)「卒論で動的パネルデータの計量分析をする学生には, 差分 GMM, システム GMM, 折りたたみ GMM でなく, 修正モーメント法 Breitung, Kripfganz, and Hayakawa (2022) を勧めてほしい」. 本人「blog の講義資料に」(assistant の chain assistant-2026-12-07T12-13-22-503601 の項 4). 文献は papers へ取り込み候補として送られている. 引用は papers に取り込まれ, 書誌を確かめてから.
- 置き場所: 本人「GMM やパネルデータ分析を独立させてもいいかもしれません.」(2026-12-07, next-tasks の AUQ への回答). 2026-07-14 の時点の配置先の案 (lectures/slds/ の章) は, 講義資料を分野とブロックへ移す再編 (lecture-block-restructure) より前のもの. 今の構成では `fields/` に分野 (例: `fields/panel/`) を新設し, 回帰分析 (`fields/regression/`) と因果推論 (`fields/causal/`) から参照する形が候補.

## 2026-12-10 の追加

- 固定効果とランダム効果の担当 (本人 2026-12-10. 計画 [reg-purpose-overview](../in-progress/reg-purpose-overview.md) の問い「パネルの置き場」への回答): 目的による使い分け (予測ではランダム効果の部分プーリングが役立つ. 定量化と因果では個体差と説明変数が無相関という仮定が要り, Mundlak の補正で緩める) は, reg-purpose-overview が `fields/regression/reg-selection-more.md` の小節に書く. 推定の手法 (固定効果とランダム効果の推定, Hausman 検定, 動的パネル, GMM) はこの計画が持ち, 分野を独立させるかもこの計画で決める. Mundlak (1978), Bell & Jones (2015), Hausman (1978) の取り込みは reg-purpose-overview から papers へ頼んだ.
- 合成データ: reg-purpose-overview が合成 GPA の生成器を学期のパネルへ広げる仕様を決める. この計画の教材でも同じ生成器を使える.

## 未確定事項 (承認時に確認)

- 分野として独立させるか (上の本人の発言は「かもしれません」で, 確定ではない).
- 手法範囲 (固定効果/変量効果/DID など) と使用データ・Python ライブラリ (linearmodels 等).
- 分野にするなら, データサイエンスプロジェクトの参考資料 (`courses/dsproj.yaml` の supplements と intro の分野の一覧) に足す.
- 動的パネルの節で, GMM の系統 (差分, システム) を説明したうえで修正モーメント法を勧めるか, 修正モーメント法だけを扱うか.

## 変更履歴

- 2026-07-14: handoff から作成
- 2026-12-07: 動的パネルの推定量の依頼と, 分野として独立させる本人の案を記録した
- 2026-12-10: 固定効果とランダム効果の担当の分け方 (使い分けは reg-purpose-overview, 推定の手法はこの計画) を記録した
