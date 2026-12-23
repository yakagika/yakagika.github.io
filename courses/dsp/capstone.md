---
title: 総合実習
---

# 総合実習の要綱 {#総合実習の要綱}

第 11 回から第 13 回では, これまでに学んだ手法を使ってデータを分析し, データと分析内容を発表します. このページは, その進め方をまとめた要綱です.

## 3 回の流れ {#回の流れ}

| 回 | 内容 |
|---|---|
| 第 11 回 | 題材を選び, 作業手順に沿って分析を実施する |
| 第 12 回 | 分析を仕上げ, 発表資料を作る |
| 第 13 回 | 発表と質疑応答 |

履修人数が多いときは, グループで取り組むことがあります.

## 題材 {#題材}

次の 3 つから 1 つを選びます.

- クラスタリング ([第 7 回](/courses/dsp/7/ml-clustering.html)): [図書館の利用者を分ける](#capstone-cluster)
- 自然言語処理 ([第 9 回](/courses/dsp/9/nlp-processing.html)): [ニュース記事のカテゴリを当てる](#capstone-nlp)
- 画像認識 ([第 10 回](/courses/dsp/10/img-recognition.html)): [花の写真の種類を当てる](#capstone-image)

各題材では, 該当する回の事例からデータや条件を少し変えた課題を用意します. 作業手順が示してあるので, 手順に沿って分析を進めます. 基本的な処理は指示だけが書いてあり, 具体的な分析は, 資料のどの節のコードを参照し, どこを変えるかのヒントが書いてあります. また, 分析の判断 (パラメータや手法の選択とその理由, 結果の解釈) を書く箇所があります.

## 発表資料に書くこと {#発表資料に書くこと}

1 ページ目には, 氏名と学籍番号を書きます. グループで取り組んだ場合は, 全員分を書きます.

2 ページ目以降は, 次の構成で書きます.

- **目的**
- **手法**
    - 使用したデータ
    - 使った手法
- **結果**
    - 結果の提示 (グラフ, 数値など)
    - 結果の解釈
- **考察**
    - 結果の限界
- **AI の利用方法の工夫**: AI を使うときに工夫した点. 特に, ハーネス ([コーディングエージェントの利用](/lectures/agent.html)で扱った `AGENTS.md` や skill など) の設計で, 何を新しく加えたか. その結果, どのような学びがあったか.

## 提出方法 {#提出方法}

教員が指定する締切までに, 教員が指定する方法で, 次の 2 つを提出します.

1. **発表資料の PDF**: PDF のスライドを提出します. ファイル名は `dsp_2026_氏名_学籍番号.pdf` にします. スライドは AI で生成してもかまいません.
2. **分析用のコードとデータをまとめた ZIP ファイル**: 分析に使ったコードとデータを 1 つの ZIP ファイルにまとめて提出します. データのライセンスで再配布が制限される題材では, 題材の指示に従ってデータの代わりにデータを作るコードを入れます.

## AI の利用 {#ai-の利用}

AI は全面的に使ってかまいません. ただし, AI を使って作ったものの内容には, 使った本人が責任を持ちます. 分析の手順, 手法を選んだ理由, 結果の解釈は, AI を使った場合でも自分で説明できる必要があります.

## 質疑応答と採点 {#質疑応答と採点}

発表のあとに質疑応答を行います. 質疑応答では, 資料や AI を見ずに答えてもらいます. 質問は, 発表資料に書いた内容から出します. 手法を選んだ理由, 結果の解釈, 条件を変えたときに結果がどう変わると考えるか, などです.

**質疑応答で何も見ずに答えられなかった部分は, 採点の対象に数えません.** 不正として扱うことはありません. グループで取り組んだ場合も, 質疑応答に答えた個人ごとに採点の対象を判断します.

手法は, 講義資料にあるものを優先して使ってください. 講義資料にない別の手法を選んだ場合は, その手法の利点と詳細を, 自分で他人に説明できるように準備しておいてください.

採点基準は別資料で説明します.

# 題材 1: 図書館の利用者を分ける (クラスタリング) {#capstone-cluster}

[第 7 回](/courses/dsp/7/ml-clustering.html)の売店の購買記録を, 大学図書館の貸出記録に替えて, 利用者をクラスタリングします. 各手順の指示に従ってコードを書き, 「判断」と書かれた箇所には自分の考えを文章で書きます. 具体的な分析のコードは, 手順に書かれた資料の節のコードを参照して実装します. 判断は発表資料の各項目に使うので, 書いたものは発表資料の下書きとして残してください. 質疑応答では, 判断の理由を尋ねます.

## 場面とデータ {#場面とデータ}

大学の図書館では, 利用者の層に合わせた企画 (資格の勉強向けの棚の拡充, 返却の案内の文面の変更など) を考えています. 企画の材料にするために, 貸出の仕方で利用者をいくつかの層に分けます.

[こちら](https://github.com/yakagika/yakagika.github.io/blob/main/slds_data/dsp12/library_loans.csv)のデータは, ある大学の図書館の 4 月から 7 月の貸出記録です (練習用に作成した架空のデータです). 1 行が 1 冊の貸出を表します. 貸出期間は 14 日で, 返却までの日数が 14 日を超えると期限超過になります.

| 列 | 内容 |
|---|---|
| `loan_id` | 貸出番号 |
| `user_id` | 利用者番号 |
| `date` | 貸出日 |
| `genre` | ジャンル (文学, 理工, 社会, 語学, 資格, 趣味) |
| `loan_days` | 返却までの日数 |
| `overdue` | 期限超過なら 1, そうでなければ 0 |

ファイルを `data/library_loans.csv` として保存します. ライブラリは第 7 回と同じです.

~~~ sh
uv add pandas matplotlib matplotlib-fontja scikit-learn
~~~

## 売店の事例との違い {#売店の事例との違い}

- 場面が売店から図書館に替わります.
- 見る項目が 3 つ (貸出冊数, 平均貸出日数, 延滞率) になります. 散布図には描けないので, クラスタ数はエルボー法とシルエット係数で決めます.
- 指標だけではクラスタ数が決まらない箇所があります. 結果を見て, 自分の判断で選びます.

## 作業手順 {#作業手順}

### 手順 1: データの読み込みと確認 {#手順-1-データの読み込みと確認}

データを読み込み, 行数と利用者の数など, データの基礎的な情報を集計してください.

### 手順 2: 利用者ごとの集計 {#手順-2-利用者ごとの集計}

利用者ごとに, 貸出冊数, 平均貸出日数, 延滞率を求めてください. 延滞率は, 貸出のうち期限超過だったものの割合です.

### 手順 3: 標準化 {#手順-3-標準化}

利用者ごとの 3 項目を標準化してください.

- 参照: [第 7 回](/courses/dsp/7/ml-clustering.html)の[クラスタリング](block:ml-clustering#クラスタリング)の標準化のコード.
- ヒント: 項目名を, 売店の来店回数と 1 回あたりの購入額から, この課題の 3 項目に変えます.

**判断 1**: 標準化が必要な理由を 1 文で書いてください. (発表資料の「使った手法」に使います.)

### 手順 4: クラスタ数の選択 {#手順-4-クラスタ数の選択}

クラスタ数を 2 から 8 まで変えて, エルボー法とシルエット係数で, クラスタ数の候補を挙げてください.

- 参照: [第 7 回](/courses/dsp/7/ml-clustering.html)の[クラスタリング結果の評価: エルボー法とシルエット係数](block:ml-clustering#クラスタリング結果の評価-エルボー法とシルエット係数)のコード.
- ヒント: 入力を 3 項目に変えます. 第 7 回の図は 2 つの指標を別々に描いているので, 1 枚に 2 つ並べると見比べやすくなります.

指標が候補を 1 つに絞れない場合は, 候補ごとにクラスタの平均を求め (手順 5, 手順 7), 特徴を言葉で説明できる分け方を選びます.

**判断 2**: クラスタ数をいくつにしたか, 2 つの指標のどこを根拠にしたかを書いてください. (発表資料の「使った手法」に使います.)

### 手順 5: k-means 法の実行と読み取り {#手順-5-k-means-法の実行と読み取り}

手順 4 で決めたクラスタ数で k-means 法を実行し, クラスタごとの 3 項目の平均と, ジャンル別の貸出の割合を求めて, クラスタの特徴を読み取ってください. 貸出冊数と平均貸出日数の散布図を, クラスタごとに色分けしてください.

- 参照: [第 7 回](/courses/dsp/7/ml-clustering.html)の[scikit-learn による k-means 法](block:ml-clustering#scikit-learn-による-k-means-法)のコード.
- ヒント: クラスタ数と入力を変えます. 会員ごとのカテゴリ別の購入額の割合を求めている部分は, 利用者ごとのジャンル別の貸出件数の割合に変えます. 購入額を合計していた集計を, 件数を数える集計にします.

クラスタの番号は, 実行する環境によって入れ替わることがあります. 番号ではなく平均を見て, どのクラスタかを判断してください.

### 手順 6: クラスタの命名と施策 {#手順-6-クラスタの命名と施策}

**判断 3**: 各クラスタに名前を付け, 図書館が取れる施策を 1 つずつ書いてください. 名前と施策の根拠として, 手順 5 の結果のどの値を見たかも書いてください. (発表資料の「結果の解釈」に使います.)

### 手順 7: 結果の確かめ {#手順-7-結果の確かめ}

次の 3 点を調べてください.

- 乱数の種を変えて初期値を 1 通りだけ試す実行を 5 回行い, クラスタ内誤差平方和を比べる.
- クラスタ数を 1 つ増やした場合と減らした場合の結果 (クラスタごとの人数と平均) を求める.
- 3 項目の間の相関係数を求める.

- 参照: [第 7 回](/courses/dsp/7/ml-clustering.html)の[初期値への依存](block:ml-clustering#初期値への依存)のコード.
- ヒント: `n_init=1` で `random_state` を変えます. クラスタ数を変える部分は, 手順 5 のコードを再利用します.

**判断 4**: この分析の限界を 2 つ書いてください. (発表資料の「結果の限界」に使います.)

## 発表資料との対応 {#発表資料との対応}

| 発表資料の項目 | 使うもの |
|---|---|
| 目的 | 場面の説明 (図書館の企画の材料にするために, 利用者を分ける) |
| 使用したデータ | 手順 1, 2 |
| 使った手法 | 手順 3, 4, 5 と判断 1, 判断 2 |
| 結果の提示 | 手順 5 のクラスタごとの平均, ジャンル別の割合, 散布図 |
| 結果の解釈 | 判断 3 |
| 結果の限界 | 手順 7 と判断 4 |
| AI の利用方法の工夫 | 作業中の AI の使い方の記録 |

<details class="protected" data-pass="yakagika">
    <summary> 回答例 </summary>

~~~ py
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib_fontja
from sklearn.cluster import KMeans
from sklearn.metrics import silhouette_score

# 手順 1: 読み込みと確認
log = pd.read_csv('data/library_loans.csv', encoding='utf-8-sig')
print(log.head())
print(len(log), log['user_id'].nunique())

# 手順 2: 利用者ごとの集計
g = log.groupby('user_id')
user = pd.DataFrame({
    'loans': g['loan_id'].count(),          # 貸出冊数
    'mean_days': g['loan_days'].mean(),     # 平均貸出日数
    'overdue_rate': g['overdue'].mean(),    # 延滞率 (0/1 の平均)
})
print(user.describe().round(2))

# 手順 3: 標準化
z = (user - user.mean()) / user.std(ddof=0)

# 手順 4: クラスタ数の選択
ks = range(2, 9)
inertias, scores = [], []
for k in ks:
    km = KMeans(n_clusters=k, random_state=0, n_init=10).fit(z)
    inertias.append(km.inertia_)
    scores.append(silhouette_score(z, km.labels_))
print(pd.DataFrame({'W': inertias, 'silhouette': scores}, index=ks).round(3))

fig, axes = plt.subplots(1, 2, figsize=(9, 3.5))
axes[0].plot(ks, inertias, marker='o')
axes[0].set_xlabel('クラスタ数 k')
axes[0].set_ylabel('クラスタ内誤差平方和')
axes[1].plot(ks, scores, marker='o')
axes[1].set_xlabel('クラスタ数 k')
axes[1].set_ylabel('シルエット係数の平均')
plt.tight_layout()
plt.show()

# 手順 5: k-means 法の実行と読み取り
K = 4
km = KMeans(n_clusters=K, random_state=0, n_init=10)
user['cluster'] = km.fit_predict(z)
print(user['cluster'].value_counts().sort_index())
print(user.groupby('cluster')[['loans', 'mean_days', 'overdue_rate']].mean().round(2))

share = log.pivot_table(index='user_id', columns='genre', values='loan_id',
                        aggfunc='count', fill_value=0)
share = share.div(share.sum(axis=1), axis=0)
print(share.join(user['cluster']).groupby('cluster').mean().round(2))

plt.scatter(user['loans'], user['mean_days'], c=user['cluster'], cmap='viridis', s=15)
plt.xlabel('貸出冊数')
plt.ylabel('平均貸出日数')
plt.show()

# 手順 7: 結果の確かめ
for seed in range(5):  # 初期値を 1 通りだけ試す実行を, 乱数の種を変えて 5 回行う
    w = KMeans(n_clusters=K, random_state=seed, n_init=1).fit(z).inertia_
    print(seed, round(w, 1))
for k in (K - 1, K + 1):
    labels = KMeans(n_clusters=k, random_state=0, n_init=10).fit_predict(z)
    print(k, pd.Series(labels).value_counts().sort_index().tolist())
    print(user[['loans', 'mean_days', 'overdue_rate']].groupby(labels).mean().round(2))
print(user[['loans', 'mean_days', 'overdue_rate']].corr().round(2))
~~~

~~~ sh
   loan_id  user_id        date genre  loan_days  overdue
0        1     1004  2026-04-13    資格         13        0
1        2     1008  2026-04-13    理工          5        0
2        3     1018  2026-04-13    語学          6        0
3        4     1023  2026-04-13    資格         14        0
4        5     1030  2026-04-13    資格         14        0
2373 180
        loans  mean_days  overdue_rate
count  180.00     180.00        180.00
mean    13.18      11.14          0.24
std      8.64       4.00          0.29
min      2.00       4.29          0.00
25%      6.00       8.16          0.00
50%     10.00      10.90          0.12
75%     19.00      13.50          0.39
max     37.00      21.12          1.00
         W  silhouette
2  253.790       0.505
3  128.164       0.523
4   79.387       0.523
5   61.994       0.489
6   52.890       0.437
7   47.675       0.407
8   43.967       0.404
cluster
0    46
1    40
2    44
3    50
Name: count, dtype: int64
         loans  mean_days  overdue_rate
cluster                                
0        12.09      12.04          0.22
1         6.85      16.91          0.72
2        26.50      10.25          0.10
3         7.54       6.46          0.00
           文学    理工    社会    語学    資格    趣味
cluster                                    
0        0.10  0.11  0.08  0.10  0.53  0.08
1        0.19  0.10  0.20  0.08  0.15  0.28
2        0.29  0.05  0.11  0.09  0.08  0.39
3        0.03  0.48  0.29  0.12  0.07  0.00
0 80.1
1 79.4
2 80.1
3 80.1
4 80.1
3 [49, 57, 74]
   loans  mean_days  overdue_rate
0   7.67      16.33          0.67
1  24.28      10.62          0.12
2   8.28       8.09          0.05
5 [44, 41, 50, 23, 22]
   loans  mean_days  overdue_rate
0  26.50      10.25          0.10
1  12.22      11.74          0.20
2   7.54       6.46          0.00
3   8.91      15.17          0.56
4   5.64      18.18          0.83
              loans  mean_days  overdue_rate
loans          1.00      -0.14         -0.31
mean_days     -0.14       1.00          0.92
overdue_rate  -0.31       0.92          1.00
~~~

判断の回答例を示します. 次の内容と同じである必要はなく, 根拠を説明できれば別の判断でもかまいません.

- **判断 1**: 貸出冊数 (冊), 平均貸出日数 (日), 延滞率 (0 から 1) は単位も散らばりも違い, 標準化しないと値の大きい貸出冊数が距離をほぼ決めてしまうためです.
- **判断 2**: $K = 4$ にしました. クラスタ内誤差平方和は $K = 4$ まで大きく減り (128 → 79), $K = 5$ 以降は緩やかです. 一方, シルエット係数の平均は $K = 3$ と $K = 4$ のどちらも 0.523 で, 指標だけでは決まりません. $K = 4$ では「資格の勉強をする利用者」のクラスタが独立して取り出せ, 特徴を説明できるので $K = 4$ を選びました. ($K = 3$ を選ぶ場合は, 3 つの層で説明が足りることを根拠に書きます.)
- **判断 3**: クラスタ 2 は「常連の読書家」で, 貸出冊数が約 27 冊と多く, 文学と趣味が多いので, 新着図書の案内を貸出履歴に合わせて送ります. クラスタ 0 は「資格の勉強をする利用者」で, 資格の割合が 0.53 と高いので, 資格の棚の拡充と, 試験前の貸出期間の延長を検討します. クラスタ 3 は「レポートを書く利用者」で, 理工と社会が多く, 平均貸出日数が約 6.5 日と短く延滞もないので, 参考図書の案内を出します. クラスタ 1 は「返却が遅れがちな利用者」で, 延滞率が 0.72, 平均貸出日数が約 17 日なので, 返却期限の事前の案内を送ります.
- **判断 4**: (1) $K$ の選び方で分け方が変わります. シルエット係数が $K = 3$ と $K = 4$ で同じなので, 分け方は 1 つに決まりません. (2) 平均貸出日数と延滞率の相関が 0.92 と高く, 延滞は返却まで 14 日を超えたかどうかで決まるので, 3 項目は実質 2 項目に近いです. このほかに, 1 学期分の架空のデータであり, 実際の図書館に一般化できないことも限界です. 乱数の種を変えた誤差平方和は 79.4 から 80.1 で, 初期値の影響は小さいことが確かめられました.

</details>

# 題材 2: ニュース記事のカテゴリを当てる (自然言語処理) {#capstone-nlp}

[第 9 回](/courses/dsp/9/nlp-processing.html)の有価証券報告書の文のネガポジ分類を, ニュース記事のカテゴリの分類に替えて, BERT のファインチューニングを行います. コードは第 9 回の[マルチラベル分類](block:nlp-bert#マルチラベル分類)のものをほぼそのまま使います. 各手順の指示に従ってコードを書き, 「判断」と書かれた箇所には自分の考えを文章で書きます. 判断は発表資料の各項目に使うので, 書いたものは発表資料の下書きとして残してください. 質疑応答では, 判断の理由を尋ねます.

## 場面とデータ {#場面とデータ-1}

ニュースサイトで, 記事を見出しと書き出しからカテゴリに自動で振り分けることを考えます. 少ない学習でどこまで振り分けられるかを調べ, 学習の規模 (エポック数, 1 記事から読み込む長さ, 学習に使う記事の数) を決めます.

データは, 株式会社ロンウイットが公開している livedoor ニュースコーパスです. ニュースサイトの livedoor ニュースの 9 つのカテゴリ (配信元のサイト) の記事, 約 7400 件が入っています. 次の URL からダウンロードします (約 9 MB).

~~~ sh
https://www.rondhuit.com/download/ldcc-20140209.tar.gz
~~~

ダウンロードしたファイルを, プログラムを置くディレクトリに移して展開します. macOS ではファイルをダブルクリックします. Windows ではターミナルでそのディレクトリに移動し, `tar -xzf ldcc-20140209.tar.gz` を実行します. 展開すると `text` フォルダができ, その中にカテゴリごとのフォルダがあります. 1 つの記事が 1 つのテキストファイルで, 1 行目が記事の URL, 2 行目が日付, 3 行目が見出し, 4 行目以降が本文です. カテゴリごとのフォルダには, 記事のファイルのほかに `LICENSE.txt` が 1 つ入っています.

記事は, クリエイティブ・コモンズの「表示 - 改変禁止」(CC BY-ND 2.1) のライセンスで公開されています. 発表資料に記事の見出しや本文を載せるときは, 文章を書き換えずに載せ, `LICENSE.txt` に書かれている提供元 (各カテゴリのサイト名) を表示してください. 提出する ZIP ファイルには記事のデータ (展開した `text` フォルダと, 手順 2 で作る CSV) を入れず, 記事を読み込んで CSV を作るコードを入れてください.

ライブラリは第 9 回のものに, 混同行列を描くための `scikit-learn`, `matplotlib`, `matplotlib-fontja` を加えます.

~~~ sh
uv add torch transformers fugashi unidic-lite pandas scikit-learn matplotlib matplotlib-fontja
~~~

::: warn

学習の時間は, 学習の規模で大きく変わります. Apple M5 Max の PC では, 第 9 回と同じ規模 (手順 5 の表の「小」) が GPU (MPS) で約 10 秒, CPU だけで約 1 分, 手順 5 の「中」が GPU で約 40 秒, CPU だけで約 4 分半でした. 「大」は GPU でも約 3 分, CPU だけでは約 20 分かかりました. 一般的な PC の CPU では, これより長くかかります. GPU を使えない PC で時間がかかりすぎるときは, 共通資料の[Google Colaboratory による GPU 計算](/lectures/colab.html)の手順で, Colab の GPU を使ってください.

:::

## 第 9 回の事例との違い {#第9章の事例との違い}

- 有価証券報告書の文に付いたネガポジの評価 (3 つのラベル) が, ニュース記事のカテゴリ (自分で選んだ 4 つか 5 つ) に替わります.
- 1 つの記事に付くカテゴリは 1 つです. 第 9 回のコードをそのまま使うために, ラベルは選んだカテゴリごとの 0/1 の列にし, 記事ごとに 1 つの列だけを 1 にします.
- 学習の規模を決める 3 つの値 (`EPOCHS`, `MAX_LENGTH`, `N_TRAIN`) を, 結果を比べて自分で決めます. 取り違えの多いカテゴリの組をどう扱うかも判断します.

## 作業手順 {#作業手順-1}

### 手順 1: データの取得と確認 {#手順-1-データの取得と確認}

データをダウンロードして展開し, カテゴリの数, 各カテゴリの記事の数, 本文の長さなど, データの基礎的な情報を集計してください. 各カテゴリの記事のファイルをいくつか開き, 見出しと本文がどのように書かれているかを確かめてください.

### 手順 2: カテゴリの選択と CSV の作成 {#手順-2-カテゴリの選択と-csv-の作成}

カテゴリを 4 つか 5 つ選び, 記事ごとに, 見出しと本文をつないだ文章 (`text` の列) と, 選んだカテゴリの 0/1 の列を持つ表を作って, `data/news.csv` に保存してください.

- 参照: [第 9 回](/courses/dsp/9/nlp-processing.html)の[マルチラベル分類](block:nlp-bert#マルチラベル分類)で読み込む `chABSA.csv` の形 (`text` の列と, 3 つのラベルの 0/1 の列).
- ヒント: 3 つのラベルの列を, 選んだカテゴリの列に替えます. 記事のカテゴリは, 記事のファイルが入っているフォルダの名前で分かります. カテゴリの名前の列から 0/1 の列を作るには, `pd.get_dummies` が使えます.

**判断 1**: どのカテゴリを選んだか, その理由を書いてください. 選ぶカテゴリによって, 分類の難しさが変わります. (発表資料の「使用したデータ」に使います.)

### 手順 3: 学習 {#手順-3-学習}

第 9 回と同じ規模 (`EPOCHS = 2`, `MAX_LENGTH = 64`, `N_TRAIN = 640`) で BERT をファインチューニングし, テストデータの正解率を求めてください. `MAX_LENGTH` が 64 のとき, モデルが読み込むのは記事の見出しと本文の書き出しまでです.

- 参照: [第 9 回](/courses/dsp/9/nlp-processing.html)の[マルチラベル分類](block:nlp-bert#マルチラベル分類)の, 学習の設定からテストデータの正解率までのコード.
- ヒント: 読み込むファイルを `data/news.csv` に, ラベルの列名の一覧 `['negative', 'neutral', 'positive']` を手順 2 で選んだカテゴリの列名の一覧に, `num_labels=3` を選んだカテゴリの数に替えます.

### 手順 4: 混同行列と取り違えの読み取り {#手順-4-混同行列と取り違えの読み取り}

テストデータについて混同行列を作り, 取り違えの多いカテゴリの組を探してください.

- 参照: [第 10 回](/courses/dsp/10/img-recognition.html)の[混同行列と誤認識した画像](block:img-recognition#digits-errors)のコード.
- ヒント: 1 つの記事のカテゴリは 1 つなので, 予測にはスコアが最大のカテゴリ (`argmax(dim=1)`) を使い, 正解には 0/1 の列で 1 になっているカテゴリ (`argmax(axis=1)`) を使います. テストデータをモデルに入力する部分は, 第 9 回の `evaluate` 関数と同じ書き方で書けます.

手順 3 の正解率は, カテゴリごとの 0/1 の判定が, 1 つの記事のすべてのカテゴリで正解と一致した割合です. 0/1 の判定では, 1 が 2 つ付いた記事や, 1 が 1 つも付かなかった記事は誤りに数えます. 混同行列はスコアが最大のカテゴリを予測とするので, 混同行列から求めた正解率は, 手順 3 の正解率より高くなることがあります. 発表資料では, どちらの正解率かを明記してください.

**判断 2**: 取り違えの多いカテゴリの組を挙げ, 取り違えた理由を, 記事の見出しや本文を読んで推測してください. そのうえで, その組をそのまま受け入れるか, 分類を変える (カテゴリを統合する, 一方を外すなど) かを決め, 理由を書いてください. (発表資料の「結果の解釈」に使います.)

### 手順 5: 学習の規模を変えて比べる {#手順-5-学習の規模を変えて比べる}

学習の規模を変えて, 正解率, 混同行列, 学習の時間を手順 3 の結果と比べてください. 次の表の 3 つが目安です. 「小」は手順 3 と同じです.

| 規模 | `EPOCHS` | `MAX_LENGTH` | `N_TRAIN` |
|---|---:|---:|---:|
| 小 | 2 | 64 | 640 |
| 中 | 4 | 64 | 1500 |
| 大 | 5 | 128 | 学習用の全件 |

- ヒント: 3 つの値は, プログラムの冒頭で変えます. `N_TRAIN` に学習用の記事の数より大きな値を入れると, 学習用の記事をすべて使います. エポックごとに出力される検証用データの損失 (`val_loss`) も記録します.

**判断 3**: 採用する学習の規模を決め, 根拠を書いてください. 根拠には, 正解率, 検証用データの損失の推移, 学習にかかった時間を使います. (発表資料の「使った手法」に使います.)

### 手順 6: 結果の確かめ {#手順-6-結果の確かめ}

手順 5 で採用した規模で, 乱数シードを変えて 2 回以上学習し直し, 正解率と混同行列を比べてください.

- 参照: [第 9 回](/courses/dsp/9/nlp-processing.html)の[マルチラベル分類](block:nlp-bert#マルチラベル分類)のコードの `torch.manual_seed(0)`.
- ヒント: `torch.manual_seed` の値だけを変えます. このシードは, BERT の出力をカテゴリのスコアに変える線形変換の初期値など, 学習に使う乱数を決めています. `random.seed(0)` の値を変えると, 学習用, 検証用, テスト用への分け方が変わり, テストデータそのものが替わります.

**判断 4**: この分析の限界を 2 つ書いてください. (発表資料の「結果の限界」に使います.)

## 発表資料との対応 {#発表資料との対応-1}

| 発表資料の項目 | 使うもの |
|---|---|
| 目的 | 場面の説明 (ニュースサイトで, 少ない学習でどこまで記事をカテゴリに振り分けられるかを調べる) |
| 使用したデータ | 手順 1, 2 と判断 1 (提供元の表示を含む) |
| 使った手法 | 手順 3, 5 と判断 3 |
| 結果の提示 | 手順 3, 5 の正解率と学習の時間, 手順 4 の混同行列 |
| 結果の解釈 | 判断 2 |
| 結果の限界 | 手順 6 と判断 4 |
| AI の利用方法の工夫 | 作業中の AI の使い方の記録 |

<details class="protected" data-pass="yakagika">
    <summary> 回答例 </summary>

手順 1 と手順 2 のコードの例です. 展開した `text` フォルダを, プログラムと同じディレクトリに置いています.

~~~ py
import pathlib

import pandas as pd

# 手順 1: カテゴリの数と記事の数
text_dir = pathlib.Path('text')
all_categories = sorted(p.name for p in text_dir.iterdir() if p.is_dir())
rows = []
for c in all_categories:
    for f in sorted((text_dir / c).glob(f'{c}-*.txt')):
        lines = f.read_text(encoding='utf-8').splitlines()
        # 1 行目は URL, 2 行目は日付, 3 行目は見出し, 4 行目以降は本文
        rows.append({'category': c, 'title': lines[2], 'body': ' '.join(lines[3:])})
articles = pd.DataFrame(rows)
print(len(all_categories), len(articles))
print(articles['category'].value_counts().sort_index())
print(articles.groupby('category')['body'].apply(lambda s: s.str.len().median()))

# 手順 2: 使うカテゴリを選び, text と 0/1 の列を持つ CSV を作る
categories = ['dokujo-tsushin', 'it-life-hack', 'smax', 'sports-watch', 'movie-enter']
news = articles[articles['category'].isin(categories)].reset_index(drop=True)
news['text'] = news['title'] + ' ' + news['body']
onehot = pd.get_dummies(news['category']).astype(int)[categories]
out = pd.concat([news['text'], onehot], axis=1)
pathlib.Path('data').mkdir(exist_ok=True)
out.to_csv('data/news.csv', index=False, encoding='utf-8')
print(out.shape)
print(out[categories].sum())
~~~

~~~ sh
9 7367
category
dokujo-tsushin    870
it-life-hack      870
kaden-channel     864
livedoor-homme    511
movie-enter       870
peachy            842
smax              870
sports-watch      900
topic-news        770
Name: count, dtype: int64
category
dokujo-tsushin    1531.5
it-life-hack      1167.0
kaden-channel      700.5
livedoor-homme    1380.0
movie-enter       1237.0
peachy            1170.5
smax              1427.0
sports-watch       614.0
topic-news         673.5
Name: body, dtype: float64
(4380, 6)
dokujo-tsushin    870
it-life-hack      870
smax              870
sports-watch      900
movie-enter       870
dtype: int64
~~~

本文の長さ (文字数) の中央値は, カテゴリによって 600 字から 1500 字です. `MAX_LENGTH` が 64 のとき, モデルが読み込むのは見出しを含めて先頭の 100 字前後で, 128 のときは 200 字前後です.

手順 3 は, 第 9 回のコードを次の 3 か所だけ替えて実行します.

~~~ py
model = BertForMultiLabel(MODEL_NAME, num_labels=5).to(device)  # 3 を 5 に替える

# データの読み込み. ラベルは手順 2 で選んだ 5 つのカテゴリ
df = pd.read_csv('data/news.csv')
texts = df['text'].tolist()
categories = ['dokujo-tsushin', 'it-life-hack', 'smax', 'sports-watch', 'movie-enter']
labels = df[categories].values.astype(np.float32)
~~~

~~~ sh
Using device: mps
学習: 640 文, 検証: 876 文, テスト: 876 文
Epoch 1/2 val_loss: 0.303 val_accuracy: 0.568
Epoch 2/2 val_loss: 0.135 val_accuracy: 0.846
学習時間: 11 秒
Accuracy: 0.82
~~~

手順 4 の混同行列のコードです. 手順 3 のコードの後に続けて実行します.

~~~ py
import matplotlib.pyplot as plt
import matplotlib_fontja
from sklearn.metrics import confusion_matrix, ConfusionMatrixDisplay

model.eval()
pred = []
with torch.no_grad():
    for i in range(0, len(test_index), 128):
        encoding, y = make_batch(test_index[i : i + 128])
        pred += model(**encoding).argmax(dim=1).cpu().tolist()  # スコアが最大のカテゴリ
true = labels[test_index].argmax(axis=1)  # 1 が立っているカテゴリ
cm = confusion_matrix(true, pred)
print(pd.DataFrame(cm, index=categories, columns=categories))
print(f'argmax の正解率: {(np.array(pred) == true).mean():.3f}')

ConfusionMatrixDisplay(cm, display_labels=categories).plot(cmap='Blues', colorbar=False)
plt.xlabel('予測')
plt.ylabel('正解')
plt.xticks(rotation=45)
plt.tight_layout()
plt.show()
plt.close()
~~~

小の規模の結果です. 行が正解のカテゴリ, 列が予測したカテゴリです.

~~~ sh
                dokujo-tsushin  it-life-hack  smax  sports-watch  movie-enter
dokujo-tsushin             156            14     1             2           20
it-life-hack                 4           137    38             1            1
smax                         0            27   135             0            0
sports-watch                 0             0     0           168            1
movie-enter                  1             2     0             1          167
argmax の正解率: 0.871
~~~

手順 5 の結果です. Apple M5 Max の GPU (MPS) で実行しました. 学習の時間は, 同じ設定でも実行のたびに数割変わります. 同じ PC の CPU だけで実行すると, 学習の時間は小が 62 秒, 中が 274 秒, 大が 1184 秒で, 正解率 (argmax) は小が 0.872, 中が 0.951, 大が 0.978 と, GPU の結果から少し変わりました. CPU で実行した大では, 検証用データの損失は 0.089, 0.050, 0.046, 0.049, 0.040 で, 5 エポック目に最も小さくなりました.

| 規模 | 検証用データの損失 (エポックごと) | 正解率 (すべて一致) | 正解率 (argmax) | 学習の時間 |
|---|---|---:|---:|---:|
| 小 | 0.303, 0.135 | 0.82 | 0.871 | 11 秒 |
| 中 | 0.105, 0.068, 0.060, 0.058 | 0.96 | 0.973 | 38 秒 |
| 大 (学習用の 2628 件) | 0.093, 0.046, 0.042, 0.043, 0.049 | 0.97 | 0.970 | 173 秒 |

中と大の混同行列です.

~~~ sh
中
                dokujo-tsushin  it-life-hack  smax  sports-watch  movie-enter
dokujo-tsushin             179             6     1             2            5
it-life-hack                 3           177     1             0            0
smax                         0             5   157             0            0
sports-watch                 0             0     0           169            0
movie-enter                  0             0     0             1          170
大
                dokujo-tsushin  it-life-hack  smax  sports-watch  movie-enter
dokujo-tsushin             185             3     1             1            3
it-life-hack                 1           165    14             0            1
smax                         0             0   162             0            0
sports-watch                 0             0     0           169            0
movie-enter                  0             0     1             1          169
~~~

手順 6 で, 中の規模のまま `torch.manual_seed` の値を 0, 1, 2 と変えた結果です.

| シード | 正解率 (すべて一致) | 正解率 (argmax) | it-life-hack と smax の取り違え | dokujo-tsushin を it-life-hack と予測 |
|---:|---:|---:|---:|---:|
| 0 | 0.96 | 0.973 | 6 件 | 6 件 |
| 1 | 0.96 | 0.966 | 5 件 | 9 件 |
| 2 | 0.96 | 0.960 | 6 件 | 9 件 |

判断の回答例を示します. 次の内容と同じである必要はなく, 根拠を説明できれば別の判断でもかまいません.

- **判断 1**: dokujo-tsushin (独女通信, 働く女性向けの話題), it-life-hack (IT ライフハック, パソコンやネットサービス), smax (エスマックス, スマートフォンやアプリ), sports-watch (スポーツ), movie-enter (映画) の 5 つを選びました. 記事の数が 870 件から 900 件でそろっています. 内容の近い it-life-hack と smax をあえて両方入れ, 近いカテゴリをどこまで区別できるかを確かめることにしました.
- **判断 2**: 小の規模では, it-life-hack と smax の取り違えが最も多く (it-life-hack を smax と予測したものが 38 件, 逆が 27 件), 次に dokujo-tsushin を movie-enter と予測したもの (20 件) が多いです. it-life-hack と smax は, どちらも iPhone や Android のアプリ, 新しい機種を扱う記事が多いためと推測します. dokujo-tsushin には映画を紹介する連載 (見出しに【オトナ女子映画部】と付く記事が 56 件) があり, 内容は映画の記事です. 2 つの組とも, 分類は変えずに受け入れます. 中の規模では it-life-hack と smax の取り違えが合わせて 6 件, dokujo-tsushin を movie-enter と予測したものが 5 件に減り, 学習を増やせば区別できるからです. it-life-hack と smax を統合すると, パソコン全般の記事とスマートフォンの記事を分けたいという目的に合わなくなります.
- **判断 3**: 中の規模を採用します. 中と大の正解率 (argmax) は 0.973 と 0.970 でほぼ同じで, シードを変えたときの幅 (0.960 から 0.973) に収まります. GPU で実行した大は, 検証用データの損失が 3 エポック目の 0.042 から 5 エポック目の 0.049 へ上がっていて, 過学習の兆候があります (CPU で実行した大では 5 エポック目に下がったので, 兆候は実行によって出たり出なかったりします). 学習の時間は大が中の約 4.5 倍 (GPU で 38 秒と 173 秒) で, CPU だけの PC では約 20 分かかります. 小は時間が短いものの, 正解率が 0.871 で, it-life-hack と smax の取り違えが合わせて 65 件あります.
- **判断 4**: (1) 記事に, カテゴリを表す決まった語句が含まれています. sports-watch の見出しの 900 件中 487 件に【Sports Watch】が付いていて, 見出しは文章の先頭にあるので, モデルは必ずこの語句を読みます. モデルが内容でなくこの語句で判定している可能性があり, 語句の無い他のサイトの記事に同じ正解率が出るとは限りません. なお, smax の記事も 870 件中 862 件が本文の末尾の関連リンクにエスマックスの名前を含みますが, この課題の規模 (先頭の 100 字から 200 字を読む) では, この部分は読まれません. (2) 記事は 2012 年 9 月ごろまでの 1 つのニュースサイトのもので, 機種名などの話題が今の記事と違います. テストデータは 1 つの分け方の 876 件だけで, シードを変えるだけで正解率 (argmax) が 0.013 動くので, 0.01 程度の差で規模の優劣は決められないことも限界です.

</details>

# 題材 3: 花の写真の種類を当てる (画像認識) {#capstone-image}

[第 10 回](/courses/dsp/10/img-recognition.html)の顔の年代の識別を, 花の写真の種類の識別に替えて, 画像認識を行います. コードは第 10 回のものをほぼそのまま使います. 各手順の指示に従ってコードを書き, 「判断」と書かれた箇所には自分の考えを文章で書きます. 判断は発表資料の各項目に使うので, 書いたものは発表資料の下書きとして残してください. 質疑応答では, 判断の理由を尋ねます.

## 場面とデータ {#場面とデータ-2}

公園の植物案内アプリで, 花の写真から種類を当てることを考えます. 少ない画像と短い学習でどこまで当てられるかを調べ, 学習の条件 (エポック数, 画像の枚数) を決めます.

データは, TensorFlow が公開している花の写真です. daisy (ヒナギク), dandelion (タンポポ), roses (バラ), sunflowers (ヒマワリ), tulips (チューリップ) の 5 種類, 3670 枚の写真が, 種類ごとのフォルダに入っています. 次の URL からダウンロードします (約 218 MB).

~~~ sh
http://download.tensorflow.org/example_images/flower_photos.tgz
~~~

展開すると, `flower_photos` フォルダの中に種類ごとのフォルダ (`daisy`, `dandelion`, `roses`, `sunflowers`, `tulips`) と, 写真の作者の一覧 `LICENSE.txt` が入っています. 写真は作者を表示すれば利用できる CC-BY 2.0 のライセンスで公開されています. 発表資料に写真を載せるときは, `LICENSE.txt` を見て作者を表示してください.

ライブラリは第 10 回と同じです. 第 10 回の[顔による年齢識別](block:img-age#age-classification)の `uv add` の一覧 (`torch`, `torchvision`, `pillow` など) を参照してください.

::: warn

学習には時間がかかります. 次の条件 (各種類 50 枚, 3 エポック) で, Apple M5 Max の GPU (MPS) では約 10 秒, 同じ PC の CPU だけでは, PyTorch 2.16 で約 1 分, 2.15 で約 4 分でした. GPU を使えない PC では, さらに時間がかかることがあります. 学習を始めたら, ほかの不要なアプリを閉じ, 待っている間に発表資料の下書きを進めてください. 時間がかかりすぎるときは, 共通資料の[Google Colaboratory による GPU 計算](/lectures/colab.html)の手順で, Colab の GPU を使うこともできます.

:::

## 第 10 回の事例との違い {#第11章の事例との違い}

- 顔の年代 (6 クラス) が, 花の種類 (5 クラス) に替わります.
- 画像は各種類 50 枚 (訓練 40 枚, テスト 10 枚) を基準にします. 第 10 回の各 200 枚より少ないので, 学習の条件を自分で決めます.
- 学習の条件 (エポック数, 画像の枚数) を変えた結果を比べ, どの条件を採るかを判断します.

## 作業手順 {#作業手順-2}

### 手順 1: データの取得と確認 {#手順-1-データの取得と確認-1}

データをダウンロードして展開し, 種類の数と各種類の枚数など, データの基礎的な情報を集計してください. 画像を数枚表示してください.

### 手順 2: 画像の抽出と分割 {#手順-2-画像の抽出と分割}

各種類から 50 枚をランダムに選び, 訓練用 (40 枚) とテスト用 (10 枚) に分けて, フォルダに保存してください.

- 参照: [第 10 回](/courses/dsp/10/img-recognition.html)の[顔による年齢識別](block:img-age#age-classification)の, 年代別のフォルダへのコピーと, 訓練用とテスト用への分割のコード.
- ヒント: 年代のフォルダ名を花の種類のフォルダ名に, 200 枚を 50 枚に替えます. 第 10 回はラベルの表から画像を選んでいますが, 花の写真は種類ごとのフォルダに入っているので, フォルダの中のファイルの一覧から選びます.

### 手順 3: 学習 {#手順-3-学習-1}

ConvNeXt を学習し, エポックごとの損失と正解率のグラフと, 混同行列を出力してください.

- 参照: [第 10 回](/courses/dsp/10/img-recognition.html)の[画像認識の実施](block:img-age#run-convnext)と, [画像の分類のコード全体](block:img-age-code#age-full-code)の, 学習から混同行列までのコード.
- ヒント: クラス数 `num_classes` を 5 に替えます. 混同行列を作る部分の `np.arange(6)` も 5 に替えます. データのフォルダを手順 2 で作ったものに替えます. 特徴量の抽出と, PCA, t-SNE 以降のコードは使いません.

### 手順 4: 結果を読む {#手順-4-結果を読む}

損失と正解率のグラフと, 混同行列から, 結果を読み取ってください.

- 参照: 第 10 回の[画像認識の実施](block:img-age#run-convnext)の結果の読み方.

**判断 1**: どの花とどの花を取り違えたか, その理由を見た目の特徴から推測して書いてください. (発表資料の「結果の解釈」に使います.)

### 手順 5: 学習の条件を変えて比べる {#手順-5-学習の条件を変えて比べる}

学習の条件を 1 つ以上変え, 手順 3 の結果と比べてください. 変える条件は次のどちらかです. 両方を試してもかまいません.

- エポック数を 3 から 6 に増やす.
- 各種類の画像の枚数を 50 から 100 に増やす (訓練 80 枚, テスト 20 枚).

- ヒント: エポック数は `num_epochs` で, 画像の枚数は手順 2 のコードで変えます.

::: warn

[画像の分類のコード全体](block:img-age-code#age-full-code)は, 学習した重みを `data/result/trained_model_weights.pth` に保存し, このファイルがあるときは学習をせずに重みを読み込みます. 条件や乱数シードを変えて学習し直す前に, このファイルを削除してください. 画像の枚数を変えるときは, 手順 2 で作った保存先のフォルダも削除してから作り直してください. 前に作った画像が残っていると, 同じ画像が訓練用とテスト用の両方に入ることがあります.

:::

**判断 2**: 採用する学習の条件 (エポック数と画像の枚数) を決め, 根拠を書いてください. 根拠には, 正解率, 損失の推移, 学習にかかった時間を使います. (発表資料の「使った手法」に使います.)

### 手順 6: 結果の確かめ {#手順-6-結果の確かめ-1}

乱数シードを変えて, 同じ条件で学習し直してください.

- 参照: [ランダムシード](block:img-age#ランダムシード-random-seed)の説明 (`set_seed`).

**判断 3**: この分析の限界を 2 つ書いてください. (発表資料の「結果の限界」に使います.)

## 発表資料との対応 {#発表資料との対応-2}

| 発表資料の項目 | 使うもの |
|---|---|
| 目的 | 場面の説明 (植物案内アプリで, 少ない画像と短い学習でどこまで当てられるかを調べる) |
| 使用したデータ | 手順 1, 2 (写真の作者の表示を含む) |
| 使った手法 | 手順 3, 5 と判断 2 |
| 結果の提示 | 手順 3 のグラフと混同行列, 手順 5 の比較 |
| 結果の解釈 | 判断 1 |
| 結果の限界 | 手順 6 と判断 3 |
| AI の利用方法の工夫 | 作業中の AI の使い方の記録 |

<details class="protected" data-pass="yakagika">
    <summary> 回答例 </summary>

手順 2 のコードの例です. 第 10 回のコードを, 年代を花の種類に, 200 枚を 50 枚に替え, ラベルの表の代わりにフォルダの中のファイル一覧を使っています.

~~~ py
import os
import random
import shutil
from sklearn.model_selection import train_test_split

src_dir = 'flower_photos'
output_dir = 'data/sorted_images_split'
classes = sorted(d for d in os.listdir(src_dir)
                 if os.path.isdir(os.path.join(src_dir, d)))

for c in classes:
    images = sorted(f for f in os.listdir(os.path.join(src_dir, c)) if f.endswith('.jpg'))
    images = random.Random(42).sample(images, 50)  # 乱数の種を固定して 50 枚を選ぶ
    train_images, val_images = train_test_split(images, test_size=0.2, random_state=42)
    for phase, files in (('train', train_images), ('val', val_images)):
        dst = os.path.join(output_dir, phase, c)
        os.makedirs(dst, exist_ok=True)
        for f in files:
            shutil.copy(os.path.join(src_dir, c, f), os.path.join(dst, f))
    print(c, len(train_images), len(val_images))
~~~

手順 3 は, 第 10 回の `main()` の学習から混同行列までを, 次の 2 か所だけ替えて実行します. (`data_dir` は手順 2 の出力先と同じです.)

~~~ py
    num_classes = 5  # 10代, 20代, ..., 60代 を 花の種類 に替える
    ...
    result_heatmap = pd.DataFrame(index=np.arange(5)
                                 ,columns=np.arange(5)
                                 ,data=0)
~~~

実行結果の例です. 実行する PC によって, 数値は多少変わります. 次は Apple M5 Max の GPU (MPS) で実行したときの, テストデータの正解率と所要時間です.

| 条件 | 1 エポック目 | 3 エポック目 | 6 エポック目 | 所要時間 |
|---|---|---|---|---|
| 各 50 枚, 3 エポック | 0.80 | 0.88 | | 約 13 秒 |
| 各 50 枚, 6 エポック | 0.80 | 0.88 | 0.88 | 約 23 秒 |
| 各 100 枚, 3 エポック | 0.78 | 0.88 | | 約 25 秒 |

各 50 枚, 3 エポックの混同行列 (行が実際の種類, 列が予測した種類. 順に daisy, dandelion, roses, sunflowers, tulips) は次のとおりです.

~~~ sh
         daisy  dandelion  roses  sunflowers  tulips
daisy        9          0      0           0       1
dandelion    1          8      0           1       0
roses        0          0      9           0       1
sunflowers   0          0      0          10       0
tulips       0          0      1           1       8
~~~

判断の回答例を示します. 次の内容と同じである必要はなく, 根拠を説明できれば別の判断でもかまいません.

- **判断 1**: tulips を roses や sunflowers と, dandelion を daisy や sunflowers と取り違えています. sunflowers は 10 枚すべて正解でした. tulips と roses は花びらが重なった丸い形が似ていて, dandelion と daisy は小さな花が黄色や白の中心を持つ点が似ているためと推測します.
- **判断 2**: 各 50 枚で 6 エポックを採用します. テストデータの正解率は 3 つの条件とも 0.88 で差がつかないので, テストデータの損失で比べます. 6 エポックでは訓練データの正解率が 1.0 に達していますが, テストデータの損失は 3 エポック目の 0.46 から 6 エポック目の 0.30 へまだ下がり続けていて, 過学習の兆候は見えません. 所要時間は 13 秒から 23 秒に増えるだけです. 各 100 枚, 3 エポックも, 損失 (0.29) と時間 (25 秒) がほぼ同じなので, 画像を準備する手間をかけられるなら, こちらを選ぶこともできます.
- **判断 3**: (1) テストデータが 1 種類 10 枚 (計 50 枚) だけなので, 1 枚の違いで正解率が 0.02 動きます. 3 つの条件がどれも 0.88 だったことから, 条件に差が無いとは言えません. (2) 5 種類の花だけを, 撮影条件の違う写真から選んでいて, アプリで実際に撮られる写真 (ピンぼけ, 複数の花など) には一般化できません. 乱数シードを変えると結果が多少変わることも, 限界として挙げられます.

</details>
