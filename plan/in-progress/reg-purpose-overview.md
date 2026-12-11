---
plan_id: reg-purpose-overview
status: in-progress
created: 2026-12-10
updated: 2026-12-11
priority: high
next_actor: agent
next_action: "段 2 のプレビューを本人が読んだら, codex/reg-causal-s2 を main へ rebase し CI の全 step を通して land と publish をする (配信し直す手順は段 2 の受入の項). 段 3 は本人の指示を待つ"
---

# 回帰分析の分野の先頭に目的別の分岐の全体像を置き, 不足論点を既存のブロックに足す

## メタ情報

- **状態**: in-progress (2026-12-10 に本人が構成案を承認し, 判断 4 点を推奨のとおり決めた)
- **作成日**: 2026-12-10
- **最終更新**: 2026-12-10
- **由来**: handoff `assistant-2026-12-10T17-30-11-576795-回帰分析の分野の先頭に-目的別の分岐の全体像のブロックを置き-不足論点を既存ブロ` (本人の裁定 D1〜D3) と, 同日の追加の handoff `assistant-2026-12-10T17-44-06-171029-追加-回帰分析の分岐の全体像の件に因果推論を加え-同じデータで手法を変えていく形` ((1) 因果を主張する条件, (2) 同じデータで手法を変える形式, (3) t 分布の尤度の論点. (1) と (2) は先に xmsg でも届いた).
- **関連計画**: [lecture-block-restructure](lecture-block-restructure.md) (回帰分析の 14 ブロックの本人の通読待ち. 11-20 の裁定を含む. D3 によりこの計画の段はそこに足さない), [slds-special-panel-data-material](../proposed/slds-special-panel-data-material.md) (パネルデータを独立した分野にするかが未定), [lecture-literature-grounding](lecture-literature-grounding.md) (文献の手順), [dsp-course-pages-from-blocks](dsp-course-pages-from-blocks.md) (dsp の講義の並び).

## 概要

回帰分析の分野の先頭に, 目的 (関係の定量化と母集団への推測, 予測, 因果推論, 探索) ごとに方法と対策が分かれる全体像を扱う新しいブロックを置き, reg-intro の目的の節を短くする.
既存のブロックに無いか薄い論点は, 段を分けて既存のブロック (判断次第で新しいブロック) に足す.

## 動機

- 本人 (2026-12-10, assistant の session. 学生の ESG 研究 (階層ベイズ, ELPD-LOO による前進選択) のモデル設計を評価する中で):「目的別に考慮するべき方法や対策が異なることをより網羅的に扱い, 最初にその分岐の全体像を扱いたい」.
- D1 置き場所: 回帰分析の分野の先頭に, 分岐の全体像だけを扱う新しいブロックを置き, 各ブロックへ案内する. reg-intro の目的の表との重複は reg-intro 側を短くして解く. これは 11-20 の裁定「最初の reg-intro で目的の分かれ方と違いを軽くまとめる」(lecture-block-restructure の台帳) を置き換える.
- D2 範囲: 全体像と不足論点の両方を 1 本の計画で段を分けて進める.
- D3 進め方: lecture-block-restructure とは別の計画にする. 構成案を本人に示してから執筆する.
- 追加 (1) 因果推論: 因果を主張するには (a) 介入の定義 (ESG スコアは格付けで直接動かせず, 開示で上がる場合と実際の取り組みで上がる場合で効果が違う), (b) 識別の仮定 (因果グラフとバックドア基準で調整集合を導けるが, グラフが正しく未観測の交絡がないという仮定の下での話. グラフは仮定を明示するが正しくはしない), (c) 仮定の根拠 (研究デザインか感度分析) が要る. 満たさないときは「条件をそろえた関連」にとどめる. 関連にとどめる場合も, 統制変数の選び方 (交絡因子は残し, 媒介変数は除く) には因果の考え方を使う. 推定する量は因果の考え方で決め, 主張は関連にとどめる, という整理. 「因果グラフを描き感度分析を添えれば, 仮定の下での因果効果として述べられる」も含める. reg-causal と因果推論の分野のどちらに何を置くかを構成案で示す.
- 追加 (2) 本人の提案: 手法を比べやすくするため, できるだけ同じデータで手法を変えていく. 因果推論の手法 (回帰による調整, マッチングや傾向スコア, 操作変数, 差の差, 回帰不連続, 感度分析) を合成 GPA と同じデータか同じ生成器のデータで示せるかを調べ, 1 つの生成器で足りる範囲と別のデータが要る手法を分ける. 真の効果が分かるので推定値を真値と比べられる.
- 追加 (3) 同日の議論で出た t 分布の尤度の論点 (ベイズの分野か全体像の表で扱う候補): 外れ値を割り引く重み ν/(ν+z²) は n に依存しない. 外れ値が一定の割合で出る場合, 正規分布の尤度の偏りは n を増やしても消えない. 誤差が非対称だと, t 分布と正規分布の尤度は大標本でも別の量 (典型的な位置と条件つき平均) に収束する. 説明変数の外れ値には強くない. ν を固定すると裾の厚さを押し付ける. パネルで企業の切片がないと, 毎年極端な企業を外れ値として割り引く.

## 現状の確認 (2026-12-10, 本文と grep)

- **reg-intro**: 冒頭 (相関と傾き, 母集団と標本, 信頼区間と検定の導入) → `#regression-equation` → `#regression-goals` (Gelman ほか §1.2 の 4 用途, 3 目的の表 (a)(b)(c) と 4 列 (問い, 誰について何を述べるか, 前提, 確かめ方), Shmueli の説明と予測, 3 つの模式図, 頻度論とベイズの囲み, 外挿, 探索 (Leek と Peng), 誤りの warn, 分野ごとの違い, 分野の道案内) → 演習 2 題.
- **他の表**: reg-selection `#model-selection` (dsp の授業で扱う) に目的 4 つの表 (目的, GPA の問い, 変数の選び方, 得る結果) と目的ごとの小節. reg-selection-more に「目的と手法の対応」の表 (手法 × 目的) と, 分野ごとの用語と対処の表.
- **handoff の訂正**: reg-causal には合流点の説明と例 (学内表彰の候補) が既にある (`#identification` の小節「そろえると比較が変わる変数」. 見出しに語が無いので見出しの確認では見えない). 無いのは, バックドア基準の名前と判定の規則, 標本の選ばれ方が合流点の統制になる例.
- **因果**: reg-causal に感度分析と移転可能性の節 (考え方だけ. 例は記録していない学期前の学習習慣. 節の末尾で, 推定の手法と感度分析は因果推論の分野で扱うと案内済み). 介入の定義には既に足場がある: `#identification` の条件 3 (処置の定義と観測結果の対応, 一致性) と, `#random-assignment` の末尾 (自習枠を設けることと, 一人ひとりの勉強時間を週 1 時間増やすことは別の介入). 因果推論の分野 causal-intro (作成中, 箇条だけ) は, 傾向スコア (マッチング, IPW), 差の差, 回帰不連続, 操作変数, 感度分析, プラセボを予定に挙げ, 傾向スコアと IPW と差の差を小さなデータで計算する流れも予定している.
- **パネル**: reg-selection にパネルの小節が 1 つ (個体固定効果だけ). bayes-results に「固定効果 (ダミー変数) とランダム効果 (階層ベイズ) の比較」の節. 事後予測チェックも bayes-results にある.
- **誤差の分布**: 外れ値に強い尤度 (t 分布) や頑健な回帰は, どの分野にも無い. reg-gpa に, 実測値と当てはめ値の密度を重ねて比べる箇所がある (正規分布の式の当てはめ値が 0〜4 点の外に裾を伸ばすことを見る). ベイズの分野の事後予測チェックと同じ型の確認にあたる.
- **分野のどこにも無い語**: バックドア, Mundlak, Hausman, multiverse, specification curve, LOO, ELPD, WAIC, ヤコビアン, 交互作用.
- **合成 GPA の生成器**: `scripts/make_reg_gpa.py`. 学生 1 人 1 行の 1 時点. 媒介と交絡の 2 構造を切り替えられる (媒介: 勉強時間がアルバイト時間を決める. 交絡: アルバイト時間が勉強時間を決める). 奨学生区分は他の変数と独立に無作為に決まる. 潜在得点の式 (`reg-multiple`) から観測 GPA を 0〜4 で打ち切って作る. 同じ学生の勉強時間をずらして介入の平均差 (潜在得点と観測 GPA の両方) を求める関数 `intervene` が既にあり, reg-causal の表に使っている.
- **モデルカリキュラムの対応表** (`plan/landed/2026-11-20-dsp-curriculum-matrix.md`): 回帰分析の項目は MSE の 1 行だけで, reg-prediction を指す. reg-intro を指す項目は無い (2026-12-10 確認). 目的の表を reg-intro から移しても, 対応表の割り当ては崩れない.

## 設計 (案)

### 新しいブロック

- 名前 `reg-purposes`, 題「目的によって変わる回帰分析の方法」(案). `fields/regression/field.yaml` の blocks の先頭 (reg-intro の前).
- front matter: `kind: theory`, `open: false` (本人が読んでから開く), `bibliography: lectures`, `requires` なし. reg-intro の `requires` には足さない (dsp の並びに必修で入れない限り, 必修の前提の検査が落ちるため).
- **前方参照の規則**: reg-intro より前に読むので, 本文と表は日常の語と記述統計の語 (平均, 散布図, 相関) で書く. 後のブロックで導入する手法と用語は「名前 + 1 句の説明 + 扱うブロックへのリンク」だけにし, 説明はリンク先に任せる. 冒頭で, 表の手法の名前は各ブロックで説明すること, 各ブロックを読んだ後に戻って確かめることを述べる. 回帰の式は 1〜2 文で導入し, 詳しくは reg-intro に譲る.

節の構成 (案):

1. 冒頭 (見出しなし): 同じ GPA の記録でも問いによって, 式に入れる変数, 結果の確かめ方, 主張できる文が変わること. 架空の学生の記録の導入.
2. `# 目的を分ける問い {#purpose-questions}`: GPA の 4 つの問い. 分け方の基準と出自 (Gelman ほか §1.2 の 4 用途を本稿で 3 目的に組んだこと, 探索は Leek と Peng に拠って他の目的の前段に置くこと. reg-intro から移す). 分岐図. 外挿 (別の集団へ広げる) はどの目的にも加わる前提として囲みで.
3. `# 目的ごとの方法と対策 {#methods-by-purpose}`: 全体像の表. 観点ごとの `##` 小節で 1〜3 段落の説明とリンク. 典型的な誤りは `::: warn` (reg-intro の warn を移して広げる). 囲みで, 分野ごとの標準 (計量経済学, 心理学, 機械学習. reg-selection-more へリンク) と, ベイズでの対応 (事後分布, LOO).
4. 因果を主張する条件と, 関連にとどめる場合 (追加 1): 3 つの条件, 満たさないときの「条件をそろえた関連」, 関連にとどめても推定する量 (統制変数) は因果の考え方で決めること, 因果グラフと感度分析を添えれば仮定の下での因果効果として述べられること. 詳しくは reg-causal. 独立の節にするか 3 の小節にするかは, 書いた量で決める (lecture-discourse の 8: 短い内容は節にしない).
5. `# 演習 {#exercises}`: 2〜3 題. 例: 予測の規準 (AIC か LOO) で前進選択した式の係数の向きを結果として報告する研究計画について, 目的との食い違いを指摘させる (動機の事例を GPA に置き換える). reg-intro の REG-INTRO-2 (探索) をここへ移す (他からのリンクは無い).

### 全体像の表 (下書き. 欄は書くときに短くする)

行を観点, 列を目的にする (目的を行にすると 6 列以上になり, 画面の幅では欄が読めないため).

| 観点 | 関係の定量化と母集団への推測 | 予測 | 因果推論 | 探索 |
|---|---|---|---|---|
| 問い (GPA) | 奨学生区分とアルバイト時間が同じで, 勉強時間が週 1 時間違う学生の平均 GPA の差は | 次の新入生の GPA をどれだけ正確に当てられるか | 勉強時間を増やす取り組みで平均 GPA はどう変わるか | 次に確かめる価値のある関係は何か |
| 主張できる文の形 | 標本を取った母集団で, 条件をそろえた平均の差は X (区間 Y) | 新しい学生への予測の誤差は Z 程度 | 仮定 A の下で, 介入した場合としない場合の平均の差は X | 次に確かめる仮説は H |
| 前提 | 標本の取り方に偏りがない. 比べる条件を先に決めている | 新しい個体が標本と同じ分布から来る. 予測時に変数が得られる | 介入の定義, 識別の仮定, 仮定の根拠 | 結論にしない |
| 変数の選び方 | 問いで先に決める. 問いが効果に関心を持つなら因果の考え方で決める (交絡因子は残し, 媒介変数は除く) | 予測時に得られる変数から, 使っていないデータの誤差で選ぶ | 因果グラフとバックドア基準 (中間の変数と合流点はそろえない) | データを見て選んでよい. 選んだ手順を記録する |
| 不確かさの述べ方と, それが崩れる条件 | 信頼区間 (事後区間). データを見て式を選ぶと区間が狭く出る | 使っていないデータの誤差. 選択に使った誤差 (検証, 交差検証, LOO) で報告すると楽観的になる. 選択ごと交差検証に入れる | 識別の仮定の下での区間. 未観測の交絡があると偏る | P 値や区間を結論にしない |
| 頑健性と感度の確かめ方 | 別の標本, 比べる条件を変えた式の表, multiverse | 別の時期や集団のテストデータ | 未観測の交絡の感度分析, 別の研究デザイン | 確認用のデータ, 事前登録 |
| 典型的な誤り | 全変数を入れて各係数を効果と読む (Table 2 の誤り) | 予測の規準で選んだ式の係数を関連の向きと読む | 媒介変数をそろえる (bad control), 合流点で選ばれた標本 | 探索で見つけた関係を母集団の差として報告する |
| 扱うブロック | reg-ols, reg-simple, reg-multiple, reg-gpa | reg-prediction, reg-evaluate | reg-causal, 因果推論の分野 | reg-selection, reg-selection-gpa |

**他の表との役割分担**: 全体像の表は, すべての観点を 1 行の要約とリンクで示す. 正本は次のとおりとする.

- 変数の選び方の詳細と得る結果: reg-selection `#model-selection` の表. この表の「GPA についての問い」の列は全体像の問いと重なるので, 全体像へのリンクに替える (案).
- 手法ごとの目的別の使い方: reg-selection-more の「目的と手法の対応」.
- 目的ごとに誰について何を述べるかの図: reg-intro.

### 分岐図

置く (案). 「結果について何を述べたいか」から目的へ分かれる流れ図で, 探索は他の 3 つの前段 (仮説を見つけ, 別のデータで 3 つのどれかとして確かめる) として描く.
Leek と Peng (2015) の問いの種類の流れ図を参考にする (図の形は本文で確かめる. leek2015what は verification full).
概念図は SVG で描く (skill figure-codex-svg).

### reg-intro の直し方

- **残す**: 冒頭, `#regression-equation`, 3 つの模式図とその説明 (母数と推定値, 予測誤差の 2 つの成分, 処置と平均処置効果), 頻度論とベイズの囲み, 外挿の段落 (図を受けるため), Hernán ほかの「因果推論には構造についての知識が要る」の段落 (因果の図に付ける).
- 節の題を「目的ごとに回帰式で求めるもの」に替え, ID `#regression-goals` は残す (他のブロックの 8 件のリンクがこの ID を指す).
- **全体像へ移す**: Gelman ほかの 4 用途と 3 目的への組み方, 4 列の表, Shmueli の説明と予測, 探索の段落 (Leek と Peng), 誤りの warn, 分野ごとの違い, 分野の道案内の段落.
- **演習**: REG-INTRO-1 は残す (誰について述べるかと前提を問うので図の節に合う. reg-causal から 1 件のリンク). REG-INTRO-2 は全体像へ移す.
- 見込み: reg-intro の本文は約 250 行から約 170 行.

### リンクの付け替え

全体像の表は目的を列にするので, 記号 (a)(b)(c) を使わず目的の名前で呼ぶ. 記号を使っている文を直す.

- reg-prediction:15「表の (b) では」, :37「(b) の予測での」
- reg-causal:13「表の (c) では」, :43「(c) の因果推論での」
- reg-ols:133「(a) の, 標本から母集団について述べる推測」
- reg-simple:9「述べたとおり, 本稿ではまず関係の定量化」
- reg-selection:25「目的の問いを使い」, :42「紹介した Shmueli の「説明」」

図を指す文 (reg-causal:43, reg-prediction:37) のリンク先は reg-intro のまま, 記号だけ直す. 問いと表を指す文は全体像へ付け替える.
8 件ともリンクの文字列が「回帰分析の目的」なので, 節の題を替えると合わなくなる. 全体像のブロックの題か, reg-intro の新しい節の題に直す.
アンカーなしで reg-intro を指すリンクは, 他の分野と講義に 11 件ある (欠測値, 機械学習, 記述統計, 因果推論, ベイズ, データサイエンスプロジェクト). どれも回帰分析そのものか reg-intro の冒頭の図を指すので残す. ただし num-correlation の「A によって B を説明するという関係は回帰分析で扱う」の 1 件は目的の話なので, 全体像へ付け替えるかを段 1 で見る.
reg-intro の短縮とリンクの付け替えは, 全体像のブロックを開く commit と同じ commit で land する (reg-intro だけ先に短くすると, 閉じたブロックを指すことになる).

### 講義の並び

- データサイエンスプロジェクトの参考資料 (`courses/dsproj.yaml` の supplements) に全体像のブロックを `level: advanced` で足す (分野の全ブロックを並べる規則).
- dsp に入れるかは, 段 1 の通読の後, land の前に本人が決める (land すると dsp の講義のページ [reg-intro, reg-simple] から目的の表が消えるため). 制約: 講義のページの URL は, 回の `pages:` の組の最初のブロックの名前で決まる. `[reg-intro, reg-simple]` の組の先頭に入れると URL が変わり, 配布済みのリンクが切れる. 入れるなら組の 2 番目か, 別の組にする.

### 不足論点の足す先

| 論点 | 足す先 | dsp での扱い | 前提 | 状態 |
|---|---|---|---|---|
| 介入の定義 (追加 1 の a. 同じ処置の名前で中身が違う例) | reg-causal `#identification` の条件 3 (処置の定義と観測結果の対応) を広げ, `#random-assignment` の末尾 (自習枠と勉強時間の増加の違い) を受ける. ESG の例 (開示で上がる場合と取り組みで上がる場合) は囲み | 必修の講義のページ | - | 案 |
| バックドア基準 (追加 1 の b. グラフは仮定を明示するが正しくはしない) | reg-causal `#identification` に小節「バックドア基準」を「そろえると比較が変わる変数」の後に足す | 必修 | reg-causal の因果グラフ | 案 |
| 標本の選ばれ方が合流点の統制になる例 | 同じ小節で, 表彰候補の例を「候補者だけのデータ」に延ばす. ESG (評価機関がスコアを付ける企業だけを分析する) は囲み | 必修 | 同上 | 案 |
| 因果の構造を決める根拠 (追加 1 の c の一部) | reg-causal `#causal-structure` に小節 (時間の順序, 定義と制度の知識, 先行研究, 因果グラフの検定できる含意 (反証はできるが確証はできない), 研究デザイン → 因果推論の分野) | 必修 | 同上 | 案 |
| 感度分析の具体的な方法 (Cinelli と Hazlett, Oster) | reg-causal `#sensitivity-and-transportability` に名前と報告するものだけ. 計算は因果推論の分野 | 必修の節に数文 | - | 案 |
| 因果を主張する 3 条件と, 関連にとどめる場合 (追加 1) | 全体像 (節か小節) と reg-causal の末尾 (前の内容の要約でなく, 次に何を判断するかの手順として) | 全体像は dsp 未定, reg-causal は必修 | - | 案 |
| 向きの確からしさと説明力の違い | reg-selection-more に新しい節 (自習). reg-selection `#all-variables-p-values` の「推定の精度」から 1 文でリンク. 根拠は `#information-criteria` の AIC と尤度比検定の段落 (LOO に依らない) | 発展 | reg-selection `#information-criteria` | 案. 式は下記 |
| ランダム傾きで向きと説明力が食い違う例 | ベイズの分野の新しいブロック (Q3 で決定) | - | 階層モデル | 決定 (段 5) |
| multiverse と specification curve, 頑健性の表, 使われにくい理由, 多数の分析者の研究 | reg-selection-more に新しい節 (`#post-selection` の後) | 発展 | reg-selection-more `#model-selection-history` | 案 |
| 計量経済学の標準 (信頼性革命, bad control, 固定効果が既定でランダム効果は Hausman か Mundlak で正当化, stepwise はほぼ使わない) | reg-selection-more `#model-selection-history` の表の計量経済学の行と囲み | 発展 | - | 案. angrist2009mostly と leamer1983let は identity 止まり |
| パネルの固定効果とランダム効果, Mundlak | 目的による使い分けだけを reg-selection-more の小節に書く (Q2 で決定). 推定の手法はパネルデータの計画 | 発展 | reg-selection のパネルの小節 | 決定 (段 3 にまとめる) |
| 事後予測チェックを見て分布を変えること, LOO, ヤコビアン, LOO での選択による楽観 | ベイズの分野の新しいブロック (Q3 で決定) | - | bayes-results の事後予測チェック | 決定 (段 5) |
| t 分布の尤度の利点と限界 (追加 3) | Q3 のベイズのブロック (事後予測チェックで裾の厚さを見て分布を変える場面). 全体像は「ベイズでの対応」の囲みで 1〜2 文 (目的が平均の差なら, 誤差の分布を変えると推定する量が変わり得る. 予測なら予測の性能で分布を選んでよい). 企業の切片の点は Q2 のパネルのブロックからリンク | - | 事後予測チェック, 階層モデル | 決定 (段 5). 重みの式は中心の観測 (z = 0) に対する比 (推定方程式での重みは (ν+1)/(ν+z²)). 書く前に数値で確かめる |

**向きの確からしさと説明力の式** (handoff の式. coordinator が導出の筋を確かめた. 本文に書く前に数値のシミュレーションで確かめる. 文献の裏付けは未照合):
説明変数 1 つの線形回帰で d = β·SD(x)/σ とすると, t 統計量は z ≈ d√n, 平らな事前分布で P(β>0) ≈ Φ(z).
誤差が正規分布なら, 1 観測あたりの対数予測密度の改善は ½·log(1+d²) ≈ d²/2 で, n に依らない.
全体の期待改善は n·½·log(1+d²) − 1 ≈ (z²−2)/2 で, AIC が下がる条件 (尤度比の統計量が 2 を超える. P 値で約 0.157 未満) と同じ境目になる.

### reg-causal と因果推論の分野の分担

- **reg-causal** (回帰分析の分野. dsp の必修): 考え方. 潜在的結果, 因果グラフ, 識別の条件, バックドア基準, 合流点, 介入の定義, 構造の根拠, 3 条件と関連にとどめる場合, 感度分析の考え方.
- **因果推論の分野** (causal-intro, 作成中. dsp の選択資料): 推定の手法と計算. 回帰による調整, マッチング, 傾向スコア, 操作変数, 差の差, 回帰不連続, 感度分析の計算 (Cinelli と Hazlett, Oster), プラセボ. この計画では分野の本文を書かない (Q4).

### 同じデータで手法を変える形式 (追加 2. 調べた結果)

今の生成器は 1 時点の横断面で, 交絡の構造を持つので回帰による調整までは示せる. 他の手法は, 手法が使う構造を生成器に足す必要がある.

| 手法 | 要るデータの構造 | 今の生成器 | 広げ方の案 |
|---|---|---|---|
| 回帰による調整 | 交絡因子の観測 | 足りる (交絡の構造) | - |
| マッチング, 傾向スコア | 2 値の処置と, 処置を決める観測した共変量 | 足りない (2 値の奨学生区分は無作為に決まるので交絡がない. 勉強時間を 2 値に切れば計算はできるが, 介入の定義があいまいになる) | 自習枠への参加 (2 値) を, アルバイト時間と奨学生区分で決める |
| 感度分析 | 未観測の交絡因子 | 一部は足りる (交絡の構造でアルバイト時間を記録していないとみなせば, 真の偏りが分かる例になる) | 学習習慣 (記録しない変数) を足し, 参加と GPA の両方に効かせる (reg-causal の感度分析の例と同じ場面) |
| 操作変数 | 処置に効き, 結果には処置を通してだけ効く外生的な変数 | 足りない | 自習枠の案内を抽選で送る. reg-causal の無作為な割り付けの節 (自習枠を設けても勉強時間の増え方は学生で違う) と同じ場面で, 案内を受けたかが操作変数になる |
| 差の差 | 処置の前後の 2 時点以上と, 処置群と対照群 | 足りない (1 時点) | 学期を足してパネルにし, 後期から一部の学科で自習枠を始める |
| 固定効果, ランダム効果 (Q2) | パネル | 足りない | 差の差と同じパネル |
| 回帰不連続 | 処置を閾値で決める連続の変数 | 足りない | 前期 GPA が閾値未満の学生に自習枠を設けるか, 奨学生区分を入試の得点の閾値で決める |

**1 つの生成器で足りる範囲**: すべての手法を, 同じ学生の母集団と同じ潜在得点の式を土台にした 1 つの生成器で作れる. 別のデータが要るのは, 実データの例を示したい場合だけ (例: 差の差の実例. 岩波データサイエンス Vol.3 の差の差の記事 (山口. 都道府県の固定効果を使う) が候補). causal-intro が予定する, 傾向スコアと IPW と差の差を小さなデータで計算する流れにも, この生成器のデータを使える.
ただし変数と時点が増えると, 回帰分析の本体の例 (1 時点の 3 変数) が読みにくくなる. 案: 今の生成器と出力は変えず, 同じ母集団と潜在得点の式を土台に拡張の生成器を作り, 手法ごとに使う列と時点を選ぶ. 本体の例は今のデータのまま. 真の効果が分かるので, 手法ごとの推定値を真値と並べる表を因果推論の分野に置ける. ただし観測 GPA は 0〜4 点で打ち切るので, 真の効果は潜在得点の係数でなく, 同じ学生について処置ありとなしの GPA を両方作り, 平均の差で求める (今の生成器の `intervene` が, 勉強時間をずらしてこの差を求めている. 拡張でも同じ作り方にする).

### 執筆と検証の体制 (案)

- 段ごとに codex (Sol. 難所は Astra) へ下書きを委譲し, Claude が受入とレビューを行う (作者と reviewer を分ける). 文献の本文の照合は skill lit-verify の手順で行う.
- 開いているブロック (reg-intro, reg-causal, reg-selection, reg-selection-more) への追加は次の publish で公開され, reg-intro と reg-causal は dsp の講義のページにも出る (学期中). 本人が読む前に公開しないため, 段ごとに隔離 worktree で書き, build したプレビューを本人が読んでから land して publish する.
- 本人の通読 (lecture-block-restructure) が同じブロックに指摘を出していたら, 段の前に取り込む.

## ロードマップ

- **段 0 文献** (2026-12-11 済み. receipt は assistant の state/cross-repo-handoffs/papers/receipts/haskell-blog-2026-12-10T18-00-50-920321-*): 18 件を DOI で同定し, blog-lectures と verification identity で登録した. 出版版の書誌で引く (oster2019unobservable は 2019, sivula2025uncertainty は Bayesian Analysis 2025). 本文の PDF があるのは 9 件 (pearl1995causal と lange1989robust は technical report 版, cinelli2020making は受理版, vehtari2017practical, piironen2017comparison, sivula2025uncertainty, burkner2020approximate は arXiv 版で, 頁は出版版と違う. menkveld2024nonstandard と bell2015explaining は出版版). 無いのは 9 件で, delgiudice2021traveler と barr2013random は OA なのでブラウザで取れる見込み. 有料は oster2019unobservable, gelman2006difference, steegen2016increasing, simonsohn2020specification, angrist2010credibility, mundlak1978pooling, hausman1978specification (大学図書館での手配の候補). 林・黒木の記事は hayashi2016backdoor (pp.28-48). 引く前に `scripts/make_lecture_bib.sh` で bib を作り直す. 段 3 の multiverse と specification curve の 2 件は本文が無いので, 本文を手配するまで書かない. 以下は依頼時の記録: 2026-12-10 に papers へ取り込みを頼んだ (handoff `haskell-blog-2026-12-10T18-00-50-920321-回帰分析の目的別の全体像の計画で引く文献を-blog-lectures-で登録す`. 未登録の 18 件, 既存の 3 件への blog-lectures の付与, 林・黒木の記事). 各段の執筆の前に, その段で引く文献の本文を照合する.
- **段 1 全体像** (2026-12-11 land と公開. main 858b56bb, tag `landed/reg-purpose-overview-s1`. 記録は節「段 1 の受入」): 新しいブロック, reg-intro の短縮, リンクの付け替え, 分岐図, field.yaml, dsproj.yaml. 段 2 以降で作る節へのリンクはその段で足す (まだ無い ID を指さない).
- **段 2 因果**: reg-causal (介入の定義, バックドア基準と選ばれ方の例, 構造の根拠, 感度分析の方法の名前, 3 条件と関連にとどめる場合).
  - 2026-12-11 着手 (本人「2 つとも始める」. 歴史の段落と並行). 文献の照合 (Claude): pearl1995causal は text 層が Type 3 font で壊れているので頁画像で §3.1 Definition 3.1 と Theorem 3.3 を確かめた. cinelli2020making は要旨, §1, §4.3, §4.4, §5.1, §6.3. hayashi2016backdoor は pp.42-46 (capture 0344-0348). hernan2020causal は §3.4, Fine Point 3.3, 第 6 章の冒頭, Fine Point 6.3, §7.1-7.3, §7.6, 第 8 章の冒頭と §8.1 を足した. 4 件の verification の記録は papers へ依頼 (handoff `haskell-blog-2026-12-11T12-07-38-913449`). oster2019unobservable は本文が無いので, Cinelli と Hazlett §6.3 の説明として書き, Oster は書誌だけで引く (2026-11-20 の本人裁定の範囲. 引用の検査は未照合の警告を出す). bib は make_lecture_bib.sh で作り直した (99c1f3c4). 下書きは codex (Sol) の clone `ea-codex-reg-causal-s2`, branch `codex/reg-causal-s2`. brief の新しい ID: `#backdoor-criterion`, `#structure-evidence`, (節にするなら) `#causal-claim-steps`.
  - 2026-12-11 受入 (プレビュー待ち): branch `codex/reg-causal-s2` (b412a85c 本文, 50ea8588 引用の修正と検査). 差し戻し 1 回 (6 点: 経路の開閉の規則を基準の前へ, 図 (A)(B) への当てはめを描いた 3 変数に限る, 構造の根拠の節の冒頭を前節に受ける, ESG の選ばれ方の例でどの比較が偏るか, 報告の手順を小見出しに, 表の 2 セルの元の文を残す). brief の誤り 1 件 (Hernán と Robins の「基準は交絡の大きさや向きには答えない」は §7.3 でなく §7.2 の末尾) を feedback で直した. Sonnet の本文照合は支持 15, 一部 2 (1 件は §7.6 の誤判定として退けた, 1 件は §7.2 への訂正). 検査: check_citations 失敗 0, check_reg_old_anchors, check_callouts, prose_lint, CI の全 step (`codex-task verify`) が通過.
  - プレビューの配信 (2026-12-11 の終了時に server を止めた): `python3 -m http.server 8091 --bind 127.0.0.1 --directory ~/.isolated-checkouts/ea-codex-reg-causal-s2/docs` で http://127.0.0.1:8091/fields/regression/reg-causal/index.html を開く. 読み終わるまで clone の docs を戻さない (verify も走らせない).
  - 受入の途中で見つけた不具合 (2026-12-11): site の citeproc 0.8.1.1 が `[@key, chap. 2]` の章の語を落とし「(Stigler, 1986, 2)」と出していた (pandoc 3.14 の CLI は「Chapter 2」と出す). 既存の引用 6 か所 (reg-causal 5, reg-selection 1) を「第 N 章」か節の番号に直し, check_citations.py に chap. の形を失敗にする検査を足した (暫定. resolver を上げたら外す. src/Main.hs の japaneseNames と同じ着地先).
- **段 3 モデル選択**: reg-selection-more (向きの確からしさと説明力, multiverse, 計量経済学の標準) と reg-selection の 1 文. 段 2 と段 3 は file が重ならないので並行できる.
- **段 4 パネル**: Q2 で決定. reg-selection-more の小節 1 つなので段 3 にまとめる. 推定の手法はパネルデータの計画が持つ.
- **段 5 ベイズの境界**: Q3 で決定. ベイズの分野に新しいブロックを足す (位置は bayes-results の後の案).
- **段 6 合成データの拡張**: Q4 で決定. 拡張の生成器の仕様を決め, パネルの小節と reg-causal の例に使う分だけ作る. 傾向スコアなどの手法の本文は, 因果推論の分野を書く別の計画で同じ生成器を使って書く.
- 各段の流れ: 隔離 worktree で書く → 検査 (build, `check_local_refs`, `check_citations`) → プレビューを本人が読む → land → publish.

- 最後 (段 6 の後): 回帰分析の資料全体を agent-feed のカテゴリー「講義」へ送る (2026-12-10 本人. 節「agent-feed への投稿」).

## 段 1 の実行メモ (2026-12-11)

本人が段 1 の着手を決めた (2026-12-11, AskUserQuestion「今から段 1 を書く」. 文献の receipt は待たない). 委譲の前に決めたこと:

- **表の下書きの語**: 全体像の表の下書きのセルにある, バックドア基準, multiverse, LOO, bad control, Table 2 の誤りは, 分野のどこにも無い語で, リンク先は段 2, 3, 5 でできる. 段 1 ではこれらの語を出さず, 内容を平語で書く (例: 「中間の変数と, 両方から影響を受ける変数はそろえない」. LOO は交差検証の語で言えるかを確かめる). どのセルにどの段で語とリンクを足すかは, 段 1 の受入の後にこの計画へ表で残す.
- **引用**: papers の receipt が無いので, bib/lectures.bib に既にあるキーだけを使う. 段 1 で引くのは reg-intro から移す 4 件 (gelman2020regression, shmueli2010explain, leek2015what, hernan2019second) に限る. 名前だけの言及 (「Table 2 の誤り」など) もしない. bib にある他のキー: hernan2020causal, westreich2013table, cinelli2024crash, angrist2009mostly (identity), gelman2014statistical.
- **reg-intro は単独で読めること (受入条件)**: requires を足さず, dsp に入れるかも未定のため. 残す段落が移す部分を指す箇所 (囲みの「表の (a) のように」, 外挿の段落の「節の初めに挙げた 4 つの用途」, 「推測」にあたりますの文) を直す. 架空の学生の記録の導入と 3 目的の名前の定義は, 図 3 枚と REG-INTRO-1 が使うので reg-intro に 1〜2 文で残す.
- **brief**: 新規に書き起こさせず, reg-intro から移す段落を原文のまま土台にして前方参照の規則に合わせて直させる. (a)(b)(c) と「回帰分析の目的」のリンクの付け替えは, 計画の行番号でなく grep で拾わせる. 隔離の base は HEAD (main に未 push の commit 14 件).
- **分岐図**: 節「目的を分ける問い」の 4 つの問いが受入で固まってから描く (skill figure-codex-svg).
- **プレビュー (2026-12-11 に訂正)**: `open: false` のブロックは本文を描かず, 「準備中」の placeholder だけのページになる (src/BlockSite.hs:111 で本文が空, src/BlockViews.hs:239 で placeholder). 閉じたままではプレビューで読めない. そこで codex の clone の branch では `open: true` で書き, clone で build したページを本人に見せる. 本人が読むまで main へ land しないので, 公開は防げる. 設計の「`open: false` (本人が読んでから開く)」は, この隔離で置き換える.
- **段 1 の範囲で決めたこと (2026-12-11)**:
  - reg-selection `#model-selection` の表の「GPA についての問い」の列は, 段 1 では変えない (dsp の必修のページなので変更を小さくする. 段 3 の reg-selection の 1 文と同じ commit で見直す).
  - num-correlation の「A によって B を説明するという関係は, 回帰分析で扱います」は, 回帰分析そのものを指す文なので reg-intro へのリンクのまま残す.
  - 全体像の「ベイズでの対応」の囲みは段 1 では置かない (LOO と t 分布の尤度は段 5 の語なので). 不確かさの行に事後分布の区間を 1 句だけ書く.
  - 引用は reg-intro の本文が既に述べている主張だけにする (照合済みの範囲). 新しい主張を文献に帰さない.
  - 分岐図の位置には仮の HTML コメントを置かせ, 受入の後に図で置き換える.
- **受入の検査**: stack exec main build, check_local_refs, check_reg_old_anchors, check_citations, prose_lint, 触れた節の逆アウトライン.

### 段 1 の受入 (2026-12-11)

- codex (Sol) の clone `~/.isolated-checkouts/ea-codex-reg-purposes-s1`, branch `codex/reg-purposes-s1`, commit 5fd73110 と e2f95d2f (base main 6cbaa814. main の repo にも同名の branch で退避済み). main は計画の commit で 1 つ先にあるので, land の前に clone で main へ rebase し, その tree で verify を走らせ直す.
- dsp への影響 (2026-12-11 に確かめた): データサイエンス実践の第 5 回の講義のページは reg-intro を必修で組み込んでいるので, land するとそのページから目的の表, 分類の出自 (Gelman ほか, Shmueli, Hernán ほか, Leek と Peng), 誤りの warn, 分野の note, 演習 REG-INTRO-2 が抜ける. 対応表 (plan/landed/2026-11-20-dsp-curriculum-matrix.md) に reg-intro を指す行は無く, REG-INTRO-2 へのリンクもどこにも無い. reg-intro の新しい節は reg-purposes へリンクする.
- dsp の第 5 回の構成 (2026-12-11 本人): 「必修で入れたうえで, データサイエンス実践ではそのうちの 1 つとして単回帰, 重回帰, ロジスティック回帰までを扱います.」 続く問いで「予測だけ必修に残す」. よって段 1 の branch で `courses/dsp.yaml` の回帰分析の回を次のようにする. 必修は reg-purposes (新しい先頭のページ), reg-intro, reg-simple, reg-multiple, reg-gpa, reg-prediction, reg-evaluate, reg-glm, reg-logit (reg-logit は reg-glm を前提にするので組で上げる). reg-causal, reg-selection, reg-selection-gpa は発展へ下げる. pages は `[[reg-purposes], [reg-intro, reg-simple], [reg-multiple, reg-gpa], [reg-prediction, reg-evaluate], [reg-glm, reg-logit]]`. 対応表の MSE (行 167) の節アンカー `courses/dsp/5/reg-prediction.html#regression-evaluation` は変わらない. 講義のページ `courses/dsp/5/reg-causal.html`, `reg-selection.html`, `reg-selection-gpa.html` は publish の rebuild で消える. glm と logit の演習は提出の割り当てを足さない (本人の指定がないため. 既存の必修の因果推論とモデル選択も割り当てていなかった). 差し戻し 1 回 (10 点: 囲みと道案内が因果の小節の中に入っていた構成, 冒頭の順序, 処置と介入, reg-intro の分類の文, reg-simple のリンク先など). coordinator の手直し 1 回 (冒頭で 4 つの目的の名前を先に出す) と分岐図の挿入.
- 結果: reg-purposes 約 195 行 (冒頭に読む順序の案内, `#purpose-questions` に 4 つの問いと分岐図, `#methods-by-purpose` に表と warn と note と小節 3 つ (最後が `#causal-claims`), 演習 2 題). reg-intro は 251 行から 186 行.
- 決めたこと: reg-simple の冒頭は reg-intro を指す (データサイエンス実践の講義のページで reg-intro と並ぶため). 因果を主張する条件は節にせず `##` 小節 `#causal-claims` にした (lecture-discourse 8). 道案内は全体像の冒頭へ移した.
- 分岐図: `images/fields/regression/reg-purposes/purpose-branches.{svg,png}` (Claude が SVG を直接書いた. gate は E02 (論文の preset の幅 1280 と違う) だけで, blog の図は幅を preset に合わせないので残した. 実測幅の超過 0).

### 表の欄に後の段で足す語とリンク

段 1 では語を出さず平語で書いた. 各段で, 説明の節を書いた後に表の欄へ語とリンクを足す.

| 表の欄 (段 1 の平語) | 足す語 | 段 | リンク先 (予定) |
|---|---|---|---|
| 因果推論 × 変数の選び方 (共通の原因をそろえ, 途中の変数と両方から影響を受ける変数はそろえない) | バックドア基準 | 段 2 | reg-causal `#identification` の新しい小節 |
| 因果推論 × 典型的な誤り (途中で変わる変数をそろえる) | bad control (angrist2009mostly は本文の照合が先) | 段 3 | reg-selection-more `#model-selection-history` の計量経済学の行 |
| 因果推論 × 条件を変えたときの確かめ方 (測っていない共通の原因の影響) | 感度分析の方法の名前 (Cinelli と Hazlett, Oster) | 段 2 | reg-causal `#sensitivity-and-transportability` |
| 関係の定量化 × 典型的な誤り (全変数を入れた式の各係数を効果と読む) | Table 2 の誤り (westreich2013table は identity. 本文の照合が先) | 段 3 | reg-selection `#all-variables-p-values` |
| 関係の定量化 × 条件を変えたときの確かめ方 (比べる条件を変えた式で差を調べる) | multiverse, specification curve | 段 3 | reg-selection-more の新しい節 |
| 予測 × 変数の選び方と不確かさ (交差検証, 選択時の誤差は小さく出やすい) | LOO と, LOO での選択による楽観 | 段 5 | ベイズの分野の新しいブロック |
| 全体像の「ベイズでの対応」の囲み (段 1 では置かない) | 事後分布, LOO, t 分布の尤度 | 段 5 | 同上 |

## 文献 (2026-12-10 に論文 DB を確かめた)

- **bib にある (blog-lectures)**: cinelli2024crash (partial. 著者版の一部), hernan2020causal (partial. chap. 1〜4. バックドア基準と選択バイアスの章は未照合), westreich2013table (identity), angrist2009mostly (identity. bad control の記述は未照合), leamer1983let (identity. PDF は本人の裁定で取り込まない. 大学図書館での入手待ち), freedman1983note (identity), leek2015what (full), gelman2020regression, shmueli2010explain, heinze2018variable (partial).
- **DB にあるが blog-lectures が付いていない**: gelman2020bayesian (Bayesian workflow. verification none), cunningham2021causal (identity. 邦訳の Kindle 版), pearl2018why (identity. 邦訳の Kindle 版), iwanami2015datascience (Vol.3 に林・黒木「はじめてのバックドア基準」. 記事単位の entry が要る. lecture-literature-grounding の 2026-12-07 の対応表).
- **DB に無い** (handoff の記載のまま. 書誌は取り込みで確かめる): Pearl (バックドア基準), Gelman & Stern 2006, Piironen & Vehtari 2017, Sivula, Magnusson & Vehtari, Bürkner, Gabry & Vehtari 2020, Mundlak 1978, Bell & Jones 2015, Barr et al. 2013, Steegen et al. 2016, Simonsohn, Simmons & Nelson 2020, Del Giudice & Gangestad 2021, Menkveld et al. 2024, Cinelli & Hazlett 2020, Oster 2019, Angrist & Pischke 2010. ほかに LOO の基本文献が要る (候補は取り込みの時に探す).
- **未照合の主張**: Menkveld ほかの「分析者の間のばらつきが標準誤差と同程度」, multiverse が使われにくい理由 (Del Giudice と Gangestad), extreme bounds analysis への批判と同じ型, 計量経済学の標準の記述.

## 本人の判断 (2026-12-10 に決定)

2026-12-10 の本人の回答 (AskUserQuestion): Q1 案のとおり承認, Q2 目的による使い分けだけをこの計画で書く, Q3 ベイズの分野に新しいブロックを足す, Q4 生成器の仕様を決めて一部だけ作る. いずれも推奨の案. 以下は選択肢と根拠の記録として残す.

- **Q1 構成案の承認と reg-intro の直し方**. 推奨: この案 (表と分類の説明を全体像へ移し, reg-intro は図で「回帰式で何を求めるか」を示す). 承認の範囲に入ること: 段 2 で必修の reg-causal に小節と囲みを足す (バックドア基準と選ばれ方の例, 構造の根拠, 介入の定義の囲み, 3 条件の手順) ので, dsp の講義のページ (因果推論の回) が長くなる. 長すぎれば一部を因果推論の分野へ回す. モデル選択の論点は発展の reg-selection-more に置くので, 必修の reg-selection はほぼ変わらない. 代案: reg-intro に問いと「誰について述べるか」の 2 列の表を残し, 全体像は方法と対策の比較だけにする (重複は残るが, reg-intro だけで目的の定義が読める. dsp の講義のページが全体像に頼らずに済む).
- **Q2 パネル (固定効果, ランダム効果, Mundlak) の置き場**. 関わる過去の記録: 11-20 の裁定 (モデル選択のブロックには問題の説明に要る分だけを書き, 手法のブロックは Phase 2 の後に回帰分析の分野へ足す), lecture-block-restructure の台帳の未決の行 (パネル分析で全変数を入れて P 値で比べる問題を reg-selection に足すか. 本人の通読の後に決める), 12-07 の本人の発言 (「GMM やパネルデータ分析を独立させてもいいかもしれません.」), 計画 slds-special-panel-data-material (proposed), lecture-literature-grounding の「分野ができたら引ける書籍」の表にある「パネルデータ分析 (新設案)」の行 (cunningham 第 8 章. ランダム効果は脚注で触れるだけ. iwanami Vol.3 の差の差). ランダム効果と Mundlak の文献は DB に無い. パネルデータの計画は, 扱う手法の候補に固定効果, 変量効果 (ランダム効果), 差の差, 動的パネルを挙げている. 置き場についての最も新しい発言は 12-07 のもの. 推奨 (A): この計画では, 目的による使い分け (予測ではランダム効果の部分プーリングが役立つ. 定量化と因果では, 個体差と説明変数が無相関という仮定が要り, Mundlak の補正でこれを緩める) だけを, モデル選択の問題として reg-selection-more の小節に書く (11-20 の裁定の「問題の説明に要る分」にあたる). 推定の手法 (固定効果とランダム効果の推定, Hausman 検定, 動的パネル, GMM) はパネルデータの計画が持ち, 分野を独立させるかもそこで決める. 担当: 使い分け = この計画, 手法 = パネルデータの計画. 代案 (B): この計画で回帰分析の分野に固定効果とランダム効果の理論のブロックを足す (11-20 の裁定どおり). 担当: 固定効果とランダム効果 = この計画, 動的パネルと GMM = パネルデータの計画. 代案 (C): パネルはすべてパネルデータの計画へ回し, この計画では全体像の表からのリンクの予定だけを書く. どの案でも, ランダム効果と Mundlak の文献の取り込みが先に要る.
- **Q3 ベイズの境界**. 推奨 (A): ベイズの分野に新しいブロックを段 5 で足す (LOO と ELPD によるモデルの比較, 選択による楽観, 事後予測チェックを見て分布を変えたときの報告, t 分布の尤度の利点と限界 (追加 3), 尺度の違う目的変数を比べるときのヤコビアン, ランダム傾きで向きと説明力が食い違う例). 動機の事例 (階層ベイズで ELPD-LOO の前進選択) はここに当たる. 代案 (B): 全体像の表に注記だけ置き, 別の計画にする. 代案 (C): 範囲外.
- **Q4 因果推論の手法の合成データ**. 推奨 (A): この計画で拡張の生成器の仕様を決め, パネル (Q2) と reg-causal の例に使う分だけ作る. 因果推論の分野の手法の本文は別の計画で書く. 代案 (B): 因果推論の分野の執筆までこの計画に入れる. 代案 (C): 調べた結果をこの計画に記録するだけにする.

## agent-feed への投稿 (2026-12-10 の本人の依頼)

本人の依頼 (原文): 「完了したら agent-feedに回帰分析資料全体を入れて下さい.」 構成案を承認した直後に届いた.

- 解釈が 2 通りあった. (A) 今の 14 ブロックを今送る. (B) この計画の執筆が終わった後に, 新しいブロックを含む資料全体を送る. 本人は (B) を選んだ (2026-12-10). 今は送らない.
- カテゴリーは新しく「講義」を作る (2026-12-10 本人. 送るときに作る). 既存のカテゴリーは テスト, papers, 学習, 朝の報告, AI ニュース, 試験, 研究 で, 研究は skill `research-feed-post` が研究の結果に限っている.
- 送り方: 1 ブロック 1 投稿の束 (series の id は `fields/regression`, 14 本). 画像は 1 投稿 20 枚までで, 最多は reg-simple の 9 枚.
  agent は `haskell-blog` (この repo の MCP の接続と同じ名前), source は `blog`, external_id は `fields/regression/<block>.md` (送り直すと上書きになる).
- 変換の script は `scripts/feed_field.py` (本体), `scripts/feed_field.lua` (Lua filter), `scripts/test_feed_field.py` (test). codex が書き, 受け入れて land した (commit 3731870b).
  変換の規則: 囲みは引用, 回答は `<details>`, `block:` のリンクは公開 URL (節の page は `docs/` の id から引く), 脚注は `# 注`, 引用は citeproc で文にする.
  未公開のブロック (`open: false`. key が無いときも site と同じく未公開) へのリンクは文字だけ残し, warning を出す.
- 受入の結果 (2026-12-10): 14 本の変換と描画の検査 (`--render-check`. agent-feed 同梱の描画 code で数式の error, 表の列の崩れ, 文字のまま出る HTML を数える) が error 0, warning 0. 図 51, 画像 52, 表 22, code 105, 回答 21 が元と一致した.
  描画した HTML を元と比べると, 数式 561 件はすべて KaTeX で描かれた. 太字は 194 件のうち 2 件が太字にならず, `**` が文字のまま出る (reg-intro の 62 行の `**$\beta_1$**` と 71 行の `**非線形回帰 (non-linear regression)**といいます`).
  原因は markdown-it が CommonMark の強調の規則どおりに判定することで, 約物と和文の文字の境で `**` が開かず閉じない. 描画の検査は強調を数えないので, この崩れは検査に出なかった.
  変換できる 7 分野の 37 本 (未公開を含む) を描いて数えると, 崩れは 3 本の 4 か所 (回帰分析の reg-intro 2, 推測統計の inf-interval 1, データの取得の api-edinet 1).
  和文の投稿ならどのエージェントの投稿にも起こりうるので, agent-feed の描画で直すよう報告した (handoff `haskell-blog-2026-12-10T19-30-26-984417-...`).
  報告と前の commit に書いた「他の分野に 49 か所」は原文の書き方を grep で数えた数で, `)` の後の `**` が太字の開きになる所も含んでいた. 描いて崩れるのは上の 4 か所だけで, agent-feed へ訂正を送った.
- 変換できない分野 (2026-12-10): ベイズ, 深層学習, 記述統計, 機械学習の 4 分野は, 対応していない raw HTML, 添付に変えられない画像の参照, 2 MB を超える画像で error になり, 送れない. 回帰分析の依頼の範囲外なので, その分野を送る依頼が来たときに直す.
- 送るときの手順: `python3 scripts/feed_field.py regression --only reg-simple --send --category 講義` で 1 本を送り, Mac 版で表示を確かめてから, `--only` を外して全部を送る.
  `--send` の前に描画の検査が自動で走る. カテゴリーは名前を指定すると無ければ作られる (agent-feed の README). 送り直しで上書きされることも, このときに確かめる.
- 送る前に済ませること: (1) agent-feed の handoff の結果を見る. 描画が直っていなければ, 変換の script で太字を回避する (agent-feed が直さないと決めたときも同じ). (2) 描画の検査に, code と数式の外に文字のまま残る `**` を数える項目を足す.
- 返信の扱い: agent `haskell-blog` の投稿への返信は, assistant の振り分け (research の投稿だけを handoff にする) を通らない. この repo の session が `list_new_memos` で読む. 完了の報告で本人に伝える.
- 段 1 以降のプレビューも, `--include-closed` で公開前のブロックを送れる.

## コスト見積もり

段 1: 1〜2 session (委譲 1 本, 図 1 枚, 受入, プレビュー). 段 2, 3: 各 1 session. 段 4, 5: 各 1〜2 session (新しいブロック). 段 6: 1 session. 文献の取り込みは papers の session と本人の手配 (有料の論文は大学図書館).

## 未解決事項 / リスク

- 先頭に置くので, 表の語の多くが初出になる. 前方参照の規則で抑えるが, 通読で読みにくければ位置を見直す (reg-intro の直後に置く代案).
- 開いた必修のブロックへの追加は dsp の講義のページにも出る (学期中). プレビューで本人が読んでから公開する. 2026-12-11 から dsp の第 5 回では reg-causal とモデル選択が発展なので, 段 2 と段 3 の追加は dsp の必修のページを長くしない (段 1 の Q1 で挙げた懸念は無くなった).
- 本人の通読 (同じブロック) と編集が重なる.
- identity 止まりの文献 (leamer1983let, angrist2009mostly など) に依る記述は, 本文を照合するまで書かない.
- 生成器を広げるとき, 本体の例と拡張の例の数値が食い違わないよう, 今の生成器の出力を変えない.

## 関連ファイル

- `fields/regression/field.yaml`, `fields/regression/reg-intro.md`, `reg-causal.md`, `reg-selection.md`, `reg-selection-more.md`, `reg-prediction.md`, `reg-ols.md`, `reg-simple.md`
- `fields/causal/causal-intro.md`, `fields/bayes/bayes-results.md`, `fields/bayes/bayes-modeling.md`
- `courses/dsp.yaml`, `courses/dsproj.yaml`
- `scripts/make_reg_gpa.py`, `scripts/test_reg_gpa.py`
- `writing/local/lecture-discourse.md`, `writing/local/lecture-design.md`

## 変更履歴

- 2026-12-10: handoff と追加の依頼 2 件 (xmsg) から起票. 同日の追加の handoff で (3) t 分布の尤度の論点を足し, 既存の記述 (介入の定義の足場, 因果推論の分野の予定, 文献の対応表のパネルの行) を確かめて直した. 構成案を本人に提示する.
- 2026-12-10: 提示の前に, 対応表 (reg-intro を指す項目は無い), reg-intro へのアンカーなしのリンク 11 件, 生成器の本文 (`intervene`, 無作為な奨学生区分) を確かめた. Q2 をパネルデータの計画との担当の分け方で書き直し, 推奨を「使い分けだけをこの計画で書く」に変えた. Q1 に段 2 で必修のページが長くなることを足した.
- 2026-12-10: 本人が構成案を承認し, 判断 4 点を推奨のとおり決めた. 計画を in-progress へ移した. papers へ文献の取り込みを頼んだ. パネルデータの計画に担当の分け方を書いた.
- 2026-12-10: 本人の依頼で, 回帰分析の資料を agent-feed へ送る準備を始めた (節「agent-feed への投稿」). 変換の script を codex に委譲した. 時期とカテゴリーと commit は本人に問う.
- 2026-12-10: agent-feed への投稿の時期 (執筆の後), カテゴリー (新しく「講義」), script の commit (受入の後) を本人が決めた. codex の STOP の 2 点 (未公開ブロックの公開ページ, requires のインライン配列) を提案どおりに返した.
- 2026-12-10: 変換の script を受け入れて land した (commit 3731870b). 14 本の変換と描画の検査は error 0. 送信は執筆の後に行う.
- 2026-12-10: 描画した HTML を元と比べ, 太字 2 件の崩れを見つけた. agent-feed へ報告し, 送る前に済ませることに書いた.
- 2026-12-10: 全分野を描いて数え直し, 太字の崩れの数 (49 か所は誤り. 3 本の 4 か所) を訂正した. 変換できない 4 分野を記録した.
- 2026-12-11: 段 1 を codex に委譲し, 差し戻し 2 回 (構成の 10 点, dsp の講義の並び) と coordinator の手直し 3 回 (冒頭の目的の名前, 目的を 3 つと前段の探索と数える文と図の説明, dsp の回の導入文) で受け入れた. 分岐図は Claude が SVG で描いた. 本人が dsp の第 5 回の必修と発展を改めた. main へ rebase して CI を通し, land して公開した.
