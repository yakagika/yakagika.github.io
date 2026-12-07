---
plan_id: probability-inference-figure-audit
status: in-progress
created: 2026-11-28
updated: 2026-11-28
priority: medium
next_actor: agent
next_action: "描き直しは 2026-11-28 に完了. 本計画は親計画 probability-inference-fields の公開と同時に landed へ移す"
---

# 確率と確率分布・推測統計の図の点検

## 集計

| ブロック | 候補のスライド数 | kept | merged | dropped-redraw | dropped-ok | giant |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `prob-basics` | 22 | 7 | 1 | 3 | 11 | 0 |
| `prob-variable` | 18 | 4 | 1 | 4 | 5 | 4 |
| `prob-discrete` | 13 | 4 | 0 | 0 | 9 | 0 |
| `prob-continuous` | 23 | 5 | 3 | 3 | 12 | 0 |
| `prob-normal` | 24 | 4 | 6 | 5 | 9 | 0 |
| `prob-clt` | 22 | 2 | 2 | 6 | 11 | 1 |
| `prob-sampling` | 9 | 2 | 2 | 0 | 5 | 0 |
| `inf-population` | 8 | 4 | 1 | 0 | 2 | 1 |
| `inf-point` | 8 | 3 | 2 | 0 | 3 | 0 |
| `inf-interval` | 18 | 4 | 3 | 3 | 8 | 0 |
| `inf-testing` | 16 | 4 | 2 | 3 | 7 | 0 |
| `inf-mean-variance-tests` | 18 | 1 | 3 | 4 | 10 | 0 |
| **合計** | 199 | 44 | 26 | 31 | 92 | 6 |

`dropped-redraw` の件数は元スライドの数. 8-28 と 8-29, 8-48〜50, 8-51 と 8-52, 8-85 と 8-87, 10-16 と 10-29 は, それぞれ 1 図の複数パネルにまとめられる.

## 対象と判定方法

- 2026 年度の第6〜10回の PowerPoint 5 本, 計 393 枚 (第6回 60, 第7回 64, 第8回 101, 第9回 90, 第10回 78). 第9回は `第9回資料_t分布発展追加.pptx` を使用. 非表示 88 枚を含め, PowerPoint の並び順と PDF・PNG のページ数を照合した.
- `python-pptx` で画像, グラフ, グループ, 矢印や吹き出しなどを抽出し, 60 dpi のレンダリングで画像の内容と図形の役割を確認した. プレースホルダーや XML の代替要素に入る画像・表も確認した. 色付きの見出し帯, 通常の下線, 箇条書き, 数式の編集用画像だけのページは候補から外した. 装飾画像・独立の区切り図・表・別置きの吹き出しも判定表に記録した. 学生の反応を紹介する箇所は対象外とした.
- [公開前点検](probability-inference-review.md)の「著作権と出典」と[分野の計画](probability-inference-fields.md)の「分野とブロック」を起点に, 記載のないスライドは内容で割り当てた. 第6回の相関の復習 (6-8, 6-9) とベイズ統計学に移した図 (6-44〜46, 6-51) は今回の 12 ブロックの範囲外. 第7回 8, 9 は第6回の演習の復習なので `prob-basics` に置いた.
- 第10回の図 8 点は公開前点検では位置注釈とされているが, この checkout には本文から参照する 8 点の画像があり, 12 ブロックで計 66 点を確認した. 9-17 は区間推定の手法選択なので `inf-interval` に置いた. 9-67, 9-73, 9-75, 10-40, 10-41, 10-47 は分布・数値表の本体がある `prob-sampling` に一度だけ計上した. 第10回のカイ二乗分布・ガンマ分布の図 (10-60, 10-62) も分布の内容で割り当てた.
- `kept` は同じ役割を果たす図, `merged` は複数の図や他の図の一部に内容を移した場合. `dropped-redraw` は本来の図が示した関係や手順を図で読める形に戻す候補. `dropped-ok` は同じ図の再掲, 外部素材, 区切りの挿絵, 同じ内容の表や式の注釈など. `giant` は指定の 6 枚.
- 挿入位置は対応ブロックの既存見出し ID. 図を置く場合は, その節で図に必要な量や仮定を導入した後, 本文で図に言及して読み取りを説明する. `-` は対応する挿入位置なし. 画像名の前に他ブロック名がある場合はそのブロックの図を指す.

## prob-basics

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 6-1 | 表紙の装飾図 | dropped-ok | 表紙の挿絵. | - |
| 6-11 | 講義全体の構成と今回の位置を示す樹形図 | dropped-ok | 授業の進行を示す区切り図. | - |
| 6-12 | 確率の歴史の年表と 2 人の肖像 | dropped-ok | 歴史の導入に使う外部の人物画像. | - |
| 6-13 | 確率の定義と解釈を並べた 4 段の枠 | dropped-redraw | このブロックで扱う古典的定義, 頻度による解釈, 公理主義的定義を 3 枠で並べ, それぞれの入力と確率の扱いを示す. | `#probability` |
| 6-14 | コインの表の相対度数が 1/2 に近づく折れ線 | merged | inf-population/coin-relative-frequency.png と prob-discrete/coin-relative-frequency.png に集約. 本節は大数の法則へ文章で接続. | `#probability` |
| 6-15 | 標本点の説明に添えた 2 個のサイコロの絵 | dropped-ok | サイコロの絵は導入の挿絵. 目と標本空間の対応は本文にある. | `#probability` |
| 6-16 | 確率の範囲と公理を指す吹き出し | dropped-ok | 同じ定義・式の注釈. 3 公理は本文の番号付きリストにある. | `#probability` |
| 6-19 | 事象と補事象を塗り分けたベン図 | kept | complement.png | `#event-operations` |
| 6-20 | 和事象と積事象のベン図 | kept | union-intersection.png | `#event-operations` |
| 6-23 | 包含, 重なり, 排反を並べたベン図 | kept | event-relationships.png | `#event-operations` |
| 6-26 | 分配法則とド・モルガンの法則のベン図 | kept | set-laws.png | `#event-operations` |
| 6-27 | 排反の場合と共通部分がある場合のベン図 | kept | addition-rule.png | `#addition-rule` |
| 6-31 | 階乗の積の説明を囲む吹き出し | dropped-ok | 定義と同じ内容の注釈. 本文の積と例で読める. | `#counting` |
| 6-32 | 順列の積の各因子を説明する吹き出しと順列の列挙 | dropped-redraw | 4 枚から 2 枚を選ぶ樹形図で枝数 4, 3 を示し, 順序付きの 12 通りをたどれるようにする. | `#counting` |
| 6-33 | 組合せを印で示すカードの表と重複を数える吹き出し | dropped-redraw | 本文の 5 枚から 3 枚の例で, 同じ 3 枚の 6 順列を一つの組合せに束ねる図を置く. | `#counting` |
| 6-35 | 順列・組合せ・階乗の式を再掲する色付き枠 | dropped-ok | 演習で既出の式を再掲した枠. 式と計算は本文の解答にある. | `#exercise-prob-basics-5` |
| 6-36 | 色と番号を持つ玉を箱に入れた条件付き確率の図 | kept | conditional-balls.png | `#conditional-probability` |
| 6-38 | 条件付き確率の式を示す解答の吹き出し | dropped-ok | 式の再掲. 解答の計算と専攻別の数値表は本文にある. | `#exercise-prob-basics-6` |
| 6-40 | 条件付き確率の式を言い換える吹き出し | dropped-ok | 同じ式の注釈. 乗法定理の説明は本文にある. | `#conditional-probability` |
| 6-58 | 3 回のコイン投げの標本空間と事象の重なり | kept | coin-outcomes.png | `#exercise-prob-basics-9` |
| 7-8 | 前回のコイン演習の事象図 | dropped-ok | 6-58 の図の再掲. coin-outcomes.png | `#exercise-prob-basics-9` |
| 7-9 | 前回の条件付き確率の解答の吹き出し | dropped-ok | 6-60 の部活動の設問を再掲し, 既出の式を添えたもの. 計算は本文の解答にある. | `#exercise-prob-basics-10` |

## prob-variable

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 7-1 | 離散型確率分布の回の表紙を飾る円 | dropped-ok | 表紙の装飾. | - |
| 7-11 | 講義全体の構成と今回の位置を示す樹形図 | dropped-ok | 授業の進行を示す区切り図. | - |
| 7-14 | - | giant | - | `#data-and-inference` |
| 7-15 | - | giant | - | `#data-and-inference` |
| 7-16 | - | giant | - | `#data-and-inference` |
| 7-17 | - | giant | - | `#data-and-inference` |
| 7-18 | 3 回のコイン投げの標本空間と表が 2 回以上の事象 | kept | three-toss-event.png | `#random-variable` |
| 7-19 | コイン投げの標本点を表の回数でまとめる図 | merged | three-toss-count-groups.png と three-toss-random-variable.png. | `#random-variable` |
| 7-20 | 標本点から実数への写像を矢印で示す図 | kept | three-toss-random-variable.png | `#random-variable` |
| 7-21 | サイコロの目と確率を示す 6 本の棒 | kept | fair-die-mass.png | `#probability-distribution` |
| 7-22 | 離散型の棒と連続型の密度曲線下の面積 | kept | discrete-and-continuous.png | `#probability-distribution` |
| 7-23 | 代表値・散らばり・形を並べた一覧表 | dropped-redraw | 値の中心, 散らばり, 形の 3 群に分けた一覧を作り, モーメントで扱う歪度・尖度には参照先を添える. | `#distribution-center` |
| 7-24 | 期待値の線形性の式とサイコロの例を対応づける吹き出し | dropped-redraw | 同じ出目の確率を保ったまま賞金を加算・倍増したとき, 値の軸と期待値がどう動くかを棒で示す. | `#distribution-center` |
| 7-25 | くじの等・本数・米の量の表 | dropped-ok | 同じ数値を演習の表に掲載. | `#exercise-prob-variable-1` |
| 7-26 | 同じくじの表と期待値の解答 | dropped-ok | 7-25 と同じ数値表. 解答は本文にある. | `#exercise-prob-variable-1` |
| 7-27 | 対称・非対称な分布に最頻値, 中央値, 平均を引いた図 | dropped-redraw | 対称例と右裾の長い例で三つの位置を縦線で示し, 中央値の両側を等面積に塗る. | `#distribution-center` |
| 7-28 | 分散の展開式で使う項を指す吹き出し | dropped-ok | 式の再掲と注釈. 定義と計算公式は本文にある. | `#variance` |
| 7-30 | カードの値と確率を並べた解答表 | dropped-redraw | 横軸に -1, 1, 2, 縦軸に確率 0.2, 0.4, 0.4 の棒を置き, 値ごとの重みを読めるようにする. | `#exercise-prob-variable-2` |

## prob-discrete

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 7-31 | 離散型確率分布の区切りの扉 | dropped-ok | タイトルと装飾線のみの区切り. | - |
| 7-32 | 具体的な分布の一覧と分布を選ぶ導入の挿絵 | dropped-ok | 離散型の一覧は本文の表に掲載. 連続型は別ブロックで扱う. | `#distribution-summary` |
| 7-33 | 一様分布の扉のサイコロ写真 | dropped-ok | 区切りの挿絵. | - |
| 7-35 | 離散一様分布の等しい高さの棒 | kept | discrete-uniform-mass.png | `#uniform-distribution` |
| 7-36 | 2 通りの賞金の値と期待値・分散の計算欄 | dropped-ok | 賞金の数値は本文の表, 計算欄は解答の式に置換. | `#exercise-prob-discrete-1` |
| 7-37 | 2 通りの賞金から偏差を求める表 | dropped-ok | 賞金の数値は本文の表, 偏差と分散の計算は解答の式に置換. | `#exercise-prob-discrete-1` |
| 7-38 | 同じ賞金の値を使う別解の表 | dropped-ok | 同じ数値表の再掲. 分散の公式による別計算は本文にある. | `#exercise-prob-discrete-1` |
| 7-39 | 二項分布・ベルヌーイ分布の扉のコイン写真 | dropped-ok | 区切りの挿絵. | - |
| 7-40 | コインの表の相対度数の推移 | kept | coin-relative-frequency.png | `#bernoulli-distribution` |
| 7-42 | 二項分布の確率質量の棒と式の各因子の注釈 | kept | binomial-mass.png. 各因子の意味は同節の本文で説明. | `#binomial-distribution` |
| 7-52 | ポアソン分布の扉の馬の写真 | dropped-ok | 区切りの挿絵. | - |
| 7-53 | ポアソン分布の確率質量の棒 | kept | poisson-mass.png | `#poisson-distribution` |
| 7-57 | 離散型分布を定義, 適用例, 期待値, 分散で比較する表 | dropped-ok | 本文の「分布を選ぶ条件」の表に置換. | `#distribution-summary` |

## prob-continuous

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 8-1 | 連続型確率分布の回の表紙の背景画像 | dropped-ok | 表紙の挿絵. | - |
| 8-11 | 講義全体の構成と今回の位置を示す樹形図 | dropped-ok | 授業の進行を示す区切り図. | - |
| 8-12 | 統計史の項目を並べた年表と人物画像 | dropped-ok | 歴史の導入に使う外部の人物画像. | - |
| 8-13 | 確率史の項目を並べた年表と人物画像 | dropped-ok | 歴史の導入に使う外部の人物画像. | - |
| 8-14 | 人物の肖像と平均・分散の異なる正規密度の比較 | merged | 曲線は prob-normal/normal-mean-and-spread.png に集約. 肖像は歴史の導入用. | `#density` |
| 8-15 | ラプラスらの業績を並べた年表と肖像 | dropped-ok | 歴史の導入に使う外部の人物画像. | - |
| 8-16 | 微積を使う範囲の導入と装飾図形 | dropped-ok | 講義の案内に添えた区切りの装飾. | - |
| 8-17 | 離散型と連続型の分布名・題材を並べた表 | dropped-ok | 本文の各分布の説明と prob-discrete の分布一覧表に分けた. | `#density` |
| 8-18 | 分布の代表値・散らばり・形の一覧表 | dropped-ok | 7-23 と同じ一覧. 中心は prob-variable, 形は本節の説明に対応. | `#moments` |
| 8-19 | 歪度の異なる分布の比較 | kept | skewness-signed-contributions.png | `#moments` |
| 8-20 | 尖度の異なる分布の比較 | kept | kurtosis-tail-contributions.png | `#moments` |
| 8-23 | 正方形の一辺の増分と面積を分けた図 | kept | square-area-increment.png | `#moments` |
| 8-24 | 正方形の面積の増分と 2 次の項 | merged | square-area-increment.png. 極限で消える項は図に続く本文にある. | `#moments` |
| 8-26 | 連続型確率分布の扉 | dropped-ok | タイトルと装飾線のみの区切り. | - |
| 8-27 | 離散型の棒, 連続型の密度, 区間の面積 | merged | density-interval-area.png と prob-variable/discrete-and-continuous.png. | `#density` |
| 8-28 | 期待値の積分と重みを説明する吹き出し | dropped-redraw | 密度曲線の細い区間を塗り, 面積を区間確率とし, 横軸の値を掛ける前後の量を示す. | `#density` |
| 8-29 | 分散の積分と偏差の 2 乗を説明する吹き出し | dropped-redraw | 8-28 と同じ密度の図で平均を縦線で示し, 区間までの距離の 2 乗と面積の積を追記する. | `#density` |
| 8-30 | 指数分布の扉 | dropped-ok | タイトルと装飾線のみの区切り. | - |
| 8-31 | 率が異なる指数密度を重ねた図 | dropped-redraw | 横軸を待ち時間, 縦軸を密度として複数の率の曲線を重ね, 初期の高さと尾の長さを比較する. | `#waiting-time-distributions` |
| 8-32 | 指数密度の 0 から t までの面積を塗った図 | kept | exponential-cumulative-area.png | `#waiting-time-distributions` |
| 8-34 | 指数分布の計算で同じ式を使う解答の吹き出し | dropped-ok | 8-32 の累積確率の式の再掲. 本文の演習は待ち時間の数値を変更. | `#exercise-prob-continuous-1` |
| 8-36 | ガンマ分布・カイ二乗分布の扉 | dropped-ok | タイトルと装飾線のみの区切り. | - |
| 8-37 | ガンマ密度の形の比較 | kept | gamma-shapes.png | `#waiting-time-distributions` |

## prob-normal

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 8-40 | 正規分布の扉 | dropped-ok | タイトルと装飾線のみの区切り. | - |
| 8-41 | 平均と分散を変えた正規密度の比較 | kept | normal-mean-and-spread.png | `#normal-density` |
| 8-44 | 標準化と尺度変更の関係を示す式と吹き出し | dropped-ok | 式に添えた注釈. 平均と尺度の変換は本文にあり, 曲線の操作は 8-51, 8-52 を参照. | `#standardization` |
| 8-45 | 平均を固定して標準偏差を変えた正規分布の重ね描き | merged | normal-mean-and-spread.png に含まれる同平均の 2 曲線. | `#normal-density` |
| 8-46 | 真の値を中心に測定誤差の正負を示す正規曲線 | kept | measurements-around-true-value.png | `#normal-density` |
| 8-48 | 同じ得点差を散らばりが異なる 2 試験の三角形で比較 | dropped-redraw | 試験 A・B の本文の数値で横軸を得点, 縦軸を密度とし, 平均と平均より 3 点高い点を両パネルに引く. 8-49, 8-50 と 1 図にできる. | `#standardization` |
| 8-49 | 三角形の横軸で平均からの差と基準の幅を比較 | dropped-redraw | 8-48 の曲線に得点範囲の幅と平均との差の目盛りを加え, 幅を単位にすると位置がどう見えるかを示す. | `#standardization` |
| 8-50 | 2 試験で得点差を幅で割った値を比較する図 | dropped-redraw | 8-48 の各パネルに得点差と範囲の幅の比 0.30, 0.375 を添える. 標準得点は標準偏差を使う次の例で示す. | `#standardization` |
| 8-51 | 2 本の正規曲線の中心を 0 に移す前後の図 | dropped-redraw | 平均と標準偏差が異なる 2 本の正規密度を, 横軸の中心だけ 0 にそろえ, 幅が変わらない中間段階を示す. | `#standardization` |
| 8-52 | 中心化した 2 曲線の幅をそろえ標準正規分布に重ねる図 | dropped-redraw | 8-51 の次のパネルで各横軸を標準偏差で割り, 変換後の 2 本が同じ標準正規密度になる様子を示す. | `#standardization` |
| 8-54 | 正規曲線上の下側・上側・区間の面積 | kept | normal-probability-regions.png. 標準正規分布で 4 種の領域を比較. | `#normal-probabilities` |
| 8-55 | 標準正規分布の右半分の面積と数値表が表す面積 | merged | standard-normal-table-area.png と数値表. 右半分の 0.5 は本文にあり, 差を取る図は 8-94 を参照. | `#normal-probabilities` |
| 8-56 | 標準正規分布数値表の全体 | dropped-ok | 再計算した本文の数値表に置換. | `#normal-probabilities` |
| 8-57 | 3 種の確率の図と数値表を並べた計算案内 | merged | normal-probability-regions.png, standard-normal-table-area.png と本文の数値表. | `#normal-probabilities` |
| 8-59 | 区間と上側の確率を尋ねる演習の正規曲線 | merged | normal-interval-symmetry.png の左上と右下が問われた領域に対応. | `#exercise-prob-normal-2` |
| 8-60 | 同じ演習の解答と区間・上側の図 | dropped-ok | 8-59 と同じ図の再掲. normal-interval-symmetry.png と本文の答えに反映済み. | `#exercise-prob-normal-2` |
| 8-61 | 11 から 12 の塗りを標準化して -0.5 から 0 に移す図 | merged | normal-interval-symmetry.png の上段. | `#exercise-prob-normal-2` |
| 8-62 | 負側の区間を正側に反転して表の 0.1915 を読む図 | merged | normal-interval-symmetry.png の右上と左下. 表の値は本文にも掲載. | `#exercise-prob-normal-2` |
| 8-96 | 平均 8, 標準偏差 2 の曲線で 6 から 8 を塗った設問図 | kept | normal-exercise-interval.png | `#exercise-prob-normal-3` |
| 8-97 | 同じ塗りを用いた分布と標準化の解答 | dropped-ok | 8-96 の図の再掲. 標準化後の区間は同じ演習の解答に記載. | `#exercise-prob-normal-3` |
| 8-98 | 同じ塗りから数値を求める設問 | dropped-ok | 8-96 の図の再掲. 直前の演習に normal-exercise-interval.png を掲載. | `#exercise-prob-normal-4` |
| 8-99 | 同じ塗りと数値表から確率を求める解答 | dropped-ok | 8-96 の図の再掲. 左右反転と表の参照先は解答の式に記載. | `#exercise-prob-normal-4` |
| 9-10 | 前回の分布と標準化の演習の塗り | dropped-ok | 8-96 の図の再掲. normal-exercise-interval.png | `#exercise-prob-normal-3` |
| 9-11 | 前回の数値表を使う演習の塗りと板書案内 | dropped-ok | 8-98 と同じ図の再掲. 板書案内は授業運営用. | `#exercise-prob-normal-4` |

### 指定範囲で候補から外したスライド

| 回-スライド | レンダリングで確かめた内容 |
| --- | --- |
| 8-42 | 練習問題の見出し. 図は表示されない. |
| 8-43 | 練習問題の解答の見出し. 図は表示されない. |
| 8-47 | 標準化の説明と例の数式. タイトル帯以外に図はない. |
| 8-53 | 標準得点の標準偏差についての見出し. 前の 2 枚にある曲線はこのページに表示されない. |
| 8-58 | 正規分布の確率計算を 4 項目で列挙した文字画像. 図による標準化・反転は 8-61, 8-62 にある. |

## prob-clt

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 8-65 | - | giant | - | `#central-limit-theorem` |
| 8-66 | 翻訳した中心極限定理の動画の再生画面 | dropped-ok | 外部の動画の画面. | - |
| 8-67 | ウサギの調査を始める場面の動画静止画 | dropped-ok | 外部の動画の挿絵. | - |
| 8-68 | ウサギの個体の体重をベル形に並べた動画静止画 | dropped-ok | 外部の動画の静止画. 個々の値の分布と平均の分布の対照は 8-75 を参照. | `#central-limit-theorem` |
| 8-69 | ウサギ全体から無作為に小集団を選ぶ動画静止画 | merged | inf-population/three-observations.png と inf-population/sampling-and-inference.png に抽出の操作を集約. | `#central-limit-theorem` |
| 8-70 | 組の大きさを変えた平均体重のヒストグラム列 | kept | waiting-time-sample-means.png. 題材を待ち時間に変更. | `#central-limit-theorem` |
| 8-71 | 標本サイズが大きいほど平均の分布が集中する動画の図 | merged | waiting-time-sample-means.png の標本サイズ別パネル. | `#central-limit-theorem` |
| 8-72 | 二峰性の題材として登場するドラゴンの動画静止画 | dropped-ok | 外部の動画の挿絵. 二峰性を使った図の案は 8-73 を参照. | `#central-limit-theorem` |
| 8-73 | ドラゴンの羽を測った標本平均のベル形の図 | dropped-redraw | 二峰性を持つ元の分布と, 独立に選んだ n=2, 8, 32 の標本平均のヒストグラムを同じ尺度で並べる. | `#central-limit-theorem` |
| 8-74 | 標本サイズの増加でベル形に近づく図の再掲 | dropped-ok | 8-71 と同じ動画の図. waiting-time-sample-means.png に集約済み. | `#central-limit-theorem` |
| 8-75 | 個体・標本内の値と標本平均の分布を区別する画面 | dropped-redraw | 待ち時間を題材に, 1 組の観測値の分布と, 同じ大きさの多数の標本の平均の分布を並べる. 抽出の流れは 8-65 の図と併用できる. | `#central-limit-theorem` |
| 8-83 | 独立な 2 変数の同時確率を並べた表 | dropped-redraw | 行を X, 列を Y とした小さな同時確率表で, セルの確率 p_i q_j と積 x_i y_j の重みを示す. | `#central-limit-theorem` |
| 8-84 | ラプラスの定理の扉に置かれたキャラクター画 | dropped-ok | 区切りの挿絵. | - |
| 8-85 | 0・1 の試行が n 個並ぶ図 | dropped-redraw | 数個の独立な 0・1 の試行を並べ, 成功数の和から二項分布の棒に結ぶ. 8-87 の前段と 1 図にできる. | `#binomial-normal-approximation` |
| 8-86 | ラプラスの定理の近似式と分散の吹き出し | dropped-ok | 同じ式と適用条件の注釈. 本文は二項分布から正規近似に進む. | `#binomial-normal-approximation` |
| 8-87 | コイン 1 回, n 回の和, 正規近似を結ぶ流れ図 | dropped-redraw | ベルヌーイ 1 回, n 回の成功数, 正規近似を 3 段で結ぶ. 最後の段は binomial-normal-approximation.png を使える. | `#binomial-normal-approximation` |
| 8-88 | ラプラスの定理を示す外部動画のボード・落球の画面 | dropped-ok | 外部動画の静止画. 本文から動画を参照できる. | `#binomial-normal-approximation` |
| 8-93 | コインの表 5100 回以上の領域を標準化する図 | kept | coin-count-upper-tail.png | `#exercise-prob-clt-1` |
| 8-94 | z=2 の右裾を右半分と表の面積の差で求める 3 曲線 | dropped-redraw | 標準正規曲線の右半分 0.5, 表の区間 0 から 2, 残る右裾 2 以上を並べ, 面積の引き算を示す. | `#exercise-prob-clt-1` |
| 9-12 | 0・1 のベルヌーイ試行を n 個並べた図の再掲 | dropped-ok | 8-85 の再掲. 描き直しは 8-85 に記載. | `#binomial-normal-approximation` |
| 9-13 | 正規近似と分散の式を指す吹き出しの再掲 | dropped-ok | 8-86 と同じ注釈. 計算は本文に掲載. | `#binomial-normal-approximation` |
| 9-14 | コインと正規近似を結ぶ流れ図の再掲 | dropped-ok | 8-87 と同じ流れ図. 描き直しは 8-87 に記載. | `#binomial-normal-approximation` |

## prob-sampling

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 8-35 | t 分布を予告する扉 | dropped-ok | 区切りの装飾. | - |
| 9-67 | t 分布と標準正規分布の密度比較 | kept | student-t-densities-and-tails.png | `#t-distribution` |
| 9-73 | 自由度ごとの t 密度, 右裾の拡大と臨界値の比較表 | merged | student-t-densities-and-tails.png と自由度別の上側 2.5% 点の本文表. | `#t-quantiles` |
| 9-75 | 自由度と上側確率で引く片側 t 分布表 | dropped-ok | 再計算した本文の数値表に置換. | `#one-sided-t-table` |
| 10-40 | 片側 t 分布表の再掲 | dropped-ok | 9-75 と同じ表. 再計算した本文の表を検定の節から参照. | `#one-sided-t-table` |
| 10-41 | t 分布と標準正規分布の密度比較の再掲 | dropped-ok | 9-67 の図の再掲. student-t-densities-and-tails.png | `#t-distribution` |
| 10-47 | 自由度別の t 分布の右裾と臨界値表の再掲 | dropped-ok | 9-73 と同じ比較. student-t-densities-and-tails.png と本文の表. | `#t-quantiles` |
| 10-60 | 自由度別のカイ二乗密度の比較 | kept | chi-square-densities.png | `#chi-square` |
| 10-62 | ガンマ密度の形とカイ二乗分布との関係 | merged | prob-continuous/gamma-shapes.png, chi-square-densities.png, distribution-relationships.png. | `#distribution-relationships` |

## inf-population

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 9-1 | 標本と母集団・区間推定の回の表紙の写真 | dropped-ok | 表紙の挿絵. | - |
| 9-16 | 記述統計・推測統計・統計作成を並べた図 | kept | statistics-roles.png | `#population-and-sampling` |
| 9-18 | 母集団から標本へ抽出し, 標本から母集団を推測する図 | kept | sampling-and-inference.png | `#population-and-sampling` |
| 9-19 | パラメトリックな方法に焦点を当てる吹き出し | dropped-ok | 同じ説明の注釈. モデルを仮定するかの違いは本文にある. | `#population-and-sampling` |
| 9-21 | 母集団と標本の大きさ, 母数と統計量を対比する図 | merged | population-and-sample-statistics.png と sampling-and-inference.png. | `#population-and-sampling` |
| 9-23 | - | giant | - | `#population-and-sampling` |
| 9-24 | コインの表の相対度数が 1/2 に近づく図 | kept | coin-relative-frequency.png | `#law-of-large-numbers` |
| 9-25 | 標本サイズを増やしたときの標本平均の分布 | kept | sample-mean-concentration.png | `#law-of-large-numbers` |

## inf-point

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 9-30 | 母集団の母数, 標本, 推定量の関係と推定量の分布 | merged | parameter-estimator-and-estimate.png と mean-and-variance-sampling-distributions.png. | `#unbiased-estimation` |
| 9-31 | 母平均と標本平均を結ぶ抽出・推定の図 | kept | population-and-sample-means.png | `#unbiased-estimation` |
| 9-32 | 母分散・標本分散・不偏分散の関係 | kept | variance-denominators.png | `#unbiased-estimation` |
| 9-34 | 繰り返し抽出と平均・分散の推定量の分布 | merged | mean-and-variance-sampling-distributions.png と variance-denominators.png. 不偏分散の確率分布は prob-sampling の説明に接続. | `#unbiased-estimation` |
| 9-35 | 標本サイズによる一致性と分散による効率性の比較 | kept | consistency-and-efficiency.png. 一致性は推定量の密度の集中で表す. | `#unbiased-estimation` |
| 9-36 | 観測値から平均・分散を計算する演習表 | dropped-ok | 観測値を本文の問題文と計算表に掲載. | `#exercise-inf-point-1` |
| 9-37 | 同じ観測値の偏差と偏差の 2 乗を載せた解答表 | dropped-ok | 本文の解答表に置換. | `#exercise-inf-point-1` |
| 9-39 | 点推定と区間推定の定義に添えた吹き出し | dropped-ok | 式と定義の注釈. 区間の模式図は inf-interval/confidence-limits.png. | `#unbiased-estimation` |

## inf-interval

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 9-17 | 母集団の正規性, 母分散の既知・未知, 標本サイズによる選択図 | dropped-ok | 9-61 と同じ選択図の予告. 描き直しは 9-61 に集約. | `#mean-methods` |
| 9-48 | 下側・上側信頼限界と両裾の確率の図 | merged | confidence-limits.png と standard-normal-and-confidence-limits.png に分けて掲載. | `#confidence-interval` |
| 9-49 | 母集団と標本平均の分布を比べる曲線 | kept | observation-and-sample-mean-densities.png | `#mean-known-variance` |
| 9-50 | 標準化した中央の面積と元の尺度の区間を対応させる図 | kept | standard-normal-and-confidence-limits.png | `#mean-known-variance` |
| 9-51 | 右側の 0.475 と 0.025 を分け, 数値表から 1.96 を探す図 | dropped-redraw | 標準正規曲線の 0 から 1.96 と右裾を別の色で塗り, 0.4750 を探す表のセルと行 1.9・列 0.06 を線で結ぶ. | `#mean-known-variance` |
| 9-52 | 固定された母平均を含む区間と含まない区間の並び | kept | repeated-confidence-intervals.png | `#confidence-interval` |
| 9-53 | 母平均の区間推定の区切りのタイトルと装飾線 | dropped-ok | 区切りの装飾. | - |
| 9-55 | 同じ母集団から標本確率変数 X₁, …, Xₙ を得る抽出図 | merged | inf-population/sampling-and-inference.png と inf-population/three-observations.png. 独立同分布の条件は区間推定の本文にある. | `#mean-known-variance` |
| 9-56 | 標本を抽出し, 標本平均の分布が狭くなることを示す図 | merged | observation-and-sample-mean-densities.png と prob-clt/waiting-time-sample-means.png. | `#mean-known-variance` |
| 9-58 | 同じ正規母集団からの標本平均が正規分布に従う図 | kept | observation-and-sample-mean-densities.png. 再生性は図の直前で説明. | `#mean-known-variance` |
| 9-59 | 中心極限定理による近似と正規分布の再生性を並べた図 | dropped-redraw | 左に非正規母集団からの標本平均の近似, 右に正規母集団からの標本平均の厳密な正規分布を, n とともに対比する. | `#mean-methods` |
| 9-60 | 標本平均の性質と推定・検定への接続を記す吹き出し | dropped-ok | 同じ性質の再掲. 抽出と分布は 9-55, 9-56 に対応する図がある. | `#mean-known-variance` |
| 9-61 | 母平均の区間推定の手法を選ぶ分岐図 | dropped-redraw | 正規性, 母分散の既知・未知, 標本サイズを分岐にし, 厳密な Z・t, 正規近似, この表で扱えない場合への経路を示す. | `#mean-methods` |
| 9-62 | 標準正規分布数値表 | dropped-ok | prob-normal の再計算した本文表を参照. | `#mean-known-variance` |
| 9-63 | 表の 0.4750 から臨界値を探す注釈付き数値表 | dropped-ok | 読み取りは 9-51 と同じ. prob-normal に本文表があり, セルと面積の作図案は 9-51 に記載. | `#mean-known-variance` |
| 9-76 | 未知の母分散で t 区間を出す式と片側 t 分布表 | dropped-ok | prob-sampling の本文表と, 区間推定の数式・例に置換. | `#mean-unknown-normal` |
| 9-78 | 木材の例題の数式解答を画像化したもの | dropped-ok | 解答の画像. 本文の木材例に計算を掲載. | `#mean-unknown-normal` |
| 9-90 | 身長の区間推定の数式解答の画像 | dropped-ok | 元の解答画像を省き, 本文では正規近似と t 区間の計算を比較. | `#exercise-inf-interval-3` |

## inf-testing

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 10-1 | 仮説検定の回の表紙の写真と飾り | dropped-ok | 表紙の挿絵. | - |
| 10-11 | 前回の推定と今回の検定を指す吹き出し | dropped-ok | 授業の進行を示す区切り. 推定と検定の接続は本文冒頭にある. | `#hypotheses` |
| 10-12 | 紅茶の逸話を導入するフィッシャーの肖像 | dropped-ok | 外部の人物画像. | - |
| 10-13 | 仮説検定の歴史に添えた人物写真 | dropped-ok | 外部の人物画像. | - |
| 10-14 | 紅茶を味わう人物の挿絵 | dropped-ok | 逸話の外部画像. 実験の内容は tea-experiment.png に掲載. | `#hypotheses` |
| 10-15 | 母集団から抽出した標本で仮説を判断する概念図 | merged | tea-experiment.png の仮説と標本結果, inf-population/sampling-and-inference.png の抽出と推測に分けて掲載. | `#hypotheses` |
| 10-16 | 母平均について帰無仮説と対立仮説で考える分布を対比する図 | dropped-redraw | 同じ統計量の軸と棄却境界を使い, 帰無仮説の下の分布と一つの対立仮説の下の分布を重ね, 二つの過誤を塗り分ける. | `#errors-and-rejection` |
| 10-18 | 仮説の真偽と判断を交差させた 2 種類の過誤の表 | dropped-ok | 真の母数と判断を交差させた本文の表に置換. | `#errors-and-rejection` |
| 10-20 | 紅茶の正解数の確率表とグラフで両側の棄却域を示す図 | merged | binomial-rejection-regions.png の両側パネルと本文の二項確率. | `#binomial-test` |
| 10-21 | 二項分布の両側棄却域と右片側棄却域の比較 | kept | binomial-rejection-regions.png | `#binomial-test` |
| 10-22 | 仮説の設定から結果判断までの手順を並べた図 | dropped-redraw | 仮説と方向, 統計量とその分布, 有意水準と棄却域, 標本と観測値, 判断の順を矢印で結ぶ. | `#p-value` |
| 10-23 | 連続分布で棄却域と非棄却域を示す模式図 | kept | continuous-rejection-regions.png | `#p-value` |
| 10-24 | 背理法と仮説検定の手順を並べた図 | kept | contradiction-and-testing.png | `#errors-and-rejection` |
| 10-30 | 紅茶の正解数で観測値以上の棒を塗る p 値の図 | dropped-redraw | 横軸 0 から 10 の正解数, 縦軸を二項確率とし, 7 から 10 の棒を塗って和 0.171875 を示す. | `#p-value` |
| 10-31 | 連続分布で観測値からの右裾を 0.05 と比べる図 | kept | right-sided-p-value.png | `#p-value` |
| 10-32 | p 値の定義と両側の場合の計算を指す吹き出し | dropped-ok | 数式の注釈. 左右対称な場合に両裾を足す計算と条件は本文にある. | `#p-value` |

## inf-mean-variance-tests

| 回-スライド | スライドの図の内容 (1 行) | 区分 | 本文の図か描く内容 | 本文の挿入位置 (節の見出し id) |
| --- | --- | --- | --- | --- |
| 10-25 | 検定全般の選択フローチャートと一覧の外部図版 | dropped-ok | 外部図版. 本文の範囲で手法を選ぶ図は 10-33, 10-55 を参照. | `#mean-test-methods` |
| 10-27 | 母集団, 標本平均, 標準化した統計量の分布を結ぶ図 | merged | standardizing-sample-mean.png と inf-interval/observation-and-sample-mean-densities.png. | `#one-sample-z` |
| 10-28 | 正規分布表と中央 0.95・両裾 0.025 の図 | merged | two-sided-z-test-decisions.png と prob-normal の本文表. 表とセルの対応は 9-51 の案を参照. | `#one-sample-z` |
| 10-29 | 観測値で棄却・非棄却を分け, 対立仮説での中心も示す図 | dropped-redraw | 棄却・非棄却には two-sided-z-test-decisions.png を使い, 対立仮説で中心が右に移る部分は 10-16 の曲線と共通化する. | `#one-sample-z` |
| 10-33 | 群数・対応・母分散の条件で母平均検定を選ぶ分岐図 | dropped-redraw | 1 標本と 2 標本から分け, 対応, 母分散の既知・未知, 共通分散の仮定, 近似条件をたどって本文の検定に結ぶ. | `#mean-test-methods` |
| 10-35 | 両側, 左片側, 右片側の Z 検定の棄却域を並べた図 | dropped-redraw | 有意水準 0.05 の標準正規密度を 3 枚並べ, ±1.960 の両裾, -1.645 の左裾, 1.645 の右裾を塗る. | `#one-sample-z` |
| 10-36 | 標準正規分布数値表の全体 | dropped-ok | prob-normal の再計算した本文表を参照. | `#one-sample-z` |
| 10-38 | 片側 Z 検定の解答で臨界値と観測値を示す密度図 | dropped-redraw | 照度の自作例に合わせ, 標準正規密度上の臨界値 1.645 と観測値 1.8 を引き, 右の棄却域と p 値の面積を区別する. | `#one-sample-z` |
| 10-55 | 母平均検定の分岐を 2 標本の導入で再掲 | dropped-ok | 10-33 と同じ分岐. 2 標本の条件も 10-33 の作図案に含める. | `#mean-test-methods` |
| 10-56 | 2 標本の比較で対応する場合と対応しない場合を示す説明枠 | merged | paired-and-independent-observations.png の 2 パネル. | `#two-sample-design` |
| 10-57 | 対応・非対応の説明枠と動物の挿絵 | kept | paired-and-independent-observations.png. 処理群と対照群を観測配置で示し, 挿絵を省略. | `#two-sample-design` |
| 10-63 | 1 標本の母分散の検定式に添えた背景と吹き出し | dropped-ok | 区切りの装飾と式の注釈. 検定統計量と棄却域は本文にある. | `#population-variance-test` |
| 10-65 | 母分散の比の検定式に添えた吹き出し | dropped-ok | 同じ式に添えた補足の目印. 検定統計量と棄却域は本文にある. | `#variance-ratio-test` |
| 10-66 | 既知の共通分散を使う 2 標本検定の式と吹き出し | dropped-ok | 条件と式を本文に掲載. 吹き出しは補足の目印. | `#independent-z-test` |
| 10-67 | Student の t 検定の表題背景と式の吹き出し | dropped-ok | 区切りの装飾と式の注釈. 統計量の作り方は本文にある. | `#student-t-test` |
| 10-68 | Welch の t 検定の表題背景と式の吹き出し | dropped-ok | 区切りの装飾と式の注釈. 統計量の作り方は本文にある. | `#welch-t-test` |
| 10-69 | 大標本の 2 標本 Z 検定の見出し帯と吹き出し | dropped-ok | 区切りの装飾と式の注釈. 正規近似の条件は本文にある. | `#independent-z-test` |
| 10-70 | 未知の共通分散を使う 2 標本の式の見出し帯と吹き出し | dropped-ok | 式は 10-67 の検定を再掲. 合併分散の定義は本文にある. | `#student-t-test` |

## 判定が分かれうる箇所

- 7-27 は公開前点検で「中央値の式の画像」とされているが, レンダリングでは対称・非対称の曲線に平均・中央値・最頻値を引いた図がある. 本文にこの比較図がないため `dropped-redraw` とした.
- 8-48〜50 と 8-51〜52 は本文にそれぞれ得点の範囲の図と点の移動の図がある. 元スライドが分布の形や曲線の変化を使って説明している分を `dropped-redraw` とした. 数値は現本文の仮定に合わせる.
- 8-75 は 1 人分の待ち時間の分布と標本平均の分布の比較に近い. 学生が 1 組の標本内の値の分布と標本平均の分布を区別するため, 1 組の観測値を足す作図を候補にした. 8-65 の `giant` がその区別を示せば共用できる.
- 8-94 と 9-51 は, 区間の確率を示す既存図や本文の式だけでは, 半分から引く操作や数値表のセルとの対応を一目で追えないため `dropped-redraw` とした.
- 9-77 の画像オブジェクトは 7〜40 ピクセルの小さな部品で, ページには木材の設問文だけが表示される. 9-78 と 9-90 には数式の解答画像がある. 9-82 は代替要素の画像参照先が欠け, 現物のレンダリングでは番号以外が表示されない. 9-77 と 9-82 は候補数に含めていない.
- 10-26 は公開前点検で 10-25 と同じ範囲に含まれているが, レンダリングでは文章の箇条書きだけが表示される. 外部のフローチャートと表は 10-25 にある.
- 9-61 と 10-33 は条件が本文表にある. スライドの分岐は学生が自分の例をどこに当てはめるかを一段ずつ追えるため, 現本文の条件での `dropped-redraw` とした. 9-17 と 10-55 は同じ経路の再掲として扱った.
- 10-29 は棄却・非棄却の比較図が既にある. 元の図にある対立仮説の下での分布の移動は, 10-16 の作図案に含めた. 10-35, 10-38 は片側の棄却域や具体例の観測値を描く候補とした.

## 経緯の記録: 図への本文中の言及が欠けた件 (2026-11-27)

確率の図を足す委譲の brief で, 編集の範囲を注釈の行の置き換えだけに限ったため, 図 20 枚が本文で言及されないまま land した. 第8回の図を担当した codex が STOP で指摘して判明した. 以後, 図を足す委譲の brief には, 図の前後の段落に図への言及と読み取る要点の文を足すことを範囲に含める (方針は memory の作図の規則に残し, 経緯はこの節に移した. 2026-12-07).
