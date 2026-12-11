---
title: 共通資料 LaTeX による原稿作成
description: TeX Live と VSCode で学会発表の原稿を LaTeX で書き, GitHub で教員と共有する
tags:
    - programming
    - lecture
featured: false
date: 2026-10-08
open: true
tableOfContents: true
katex: true
previousChapter: agent.html
---

本資料は複数の講義で共通に使う資料です. 学会発表の原稿を LaTeX で書き, GitHub の private リポジトリで教員と共有するまでを扱います. 原稿の様式には, 計測自動制御学会 (SICE) のシステム・情報部門 学術講演会 (SSI) のテンプレートを使います.

前提として[共通資料 プログラミング用の設定](setup.html)で VSCode を, [共通資料 バージョン管理とGitHub](git.html)で git と GitHub CLI を導入しておいてください. TeX Live のインストールには数時間かかることがあるので, この資料を使う回の前の週に始めておいてください ([TeX Live のインストール](#tex-live-のインストール)).

TeX Live の導入とビルドの設定は, コーディングエージェントに「LaTeX の環境を作って」と頼んでも行えます. それでも本資料では一度は手で行い, 設定ファイルの中身を読みます. 投稿先が変わって設定を変えるときに, エージェントが加えた変更を読んで, 正しいかを自分で判断できるようにするためです.

::: warn

**この資料の情報は, 短い期間で古くなります.** TeX Live の版, 学会のテンプレートの配布場所, VSCode の拡張機能の画面は変わります. 資料と実際の画面が食い違ったら, 配布元の最新の情報を確かめてください.

:::

# LaTeX で原稿を書く理由

LaTeX は, テキストファイルに書いた原稿から PDF を組版する仕組みです. 原稿は, 役割の違う 3 種類のファイルに分かれます. 次の図は, それぞれのファイルが受け持つ内容と, ビルド (ファイルから PDF を作る処理) の流れを示す模式図です.

![LaTeX の原稿を作るファイルの役割. 様式 (.cls, .sty, .bst), 本文 (.tex), 文献 (.bib) の 3 種類をビルドすると PDF ができる. 本文は \cite で文献を引く](/images/common/latex/file-roles.png){.wide}

- **様式**: 余白, 文字の大きさ, 題目や参考文献の書式を決めるファイルです. 論文の基本の書式を決める**クラスファイル** (`.cls`) に, 学会ごとの設定を書いた**スタイルファイル** (`.sty`) を重ねます. 参考文献の一覧の書式は `.bst` で決めます. 多くの学会がこれらを配布しています.
- **本文**: 書き手が書く `.tex` のファイルです. 文章と, 「ここに図を置く」「ここで文献を引く」という指示だけを書き, 見た目は書きません.
- **文献**: 引用する文献の書誌 (著者, 題名, 年など) を 1 件ずつ書く `.bib` のファイルです. 本文からは `\cite{名前}` で引きます.

見た目を様式のファイルに分けてあるので, 投稿先を変えるときは様式のファイルを替えれば, 本文はそのままで全体の体裁が変わります. このほかに, Word と比べて次の 4 つの利点があります.

- **差分を読める**: 原稿がテキストなので, git で何を書き換えたかを行単位で確認でき, 前の版にも戻せます. 教員の添削も差分として残ります.
- **エージェントに編集させやすい**: Word の `.docx` は, 段落ごとに書式の指定を含む XML のファイルをまとめたものです. エージェントに編集させると, 読む量が増え, 文章の変更と書式の変更が混ざります. LaTeX の本文は文章と最小限の指示だけなので, 読む量が少なく, 変更を差分で確かめられます.
- **番号と参照を自動で振れる**: 図, 表, 数式, 参考文献の番号は LaTeX が振ります. 図を 1 枚足しても, 本文中の「Fig. 2」を手で直す必要はありません. 参考文献の番号と一覧の書式も, `.bib` の書誌から作られます.
- **数式をきれいに組める**: LaTeX の元になった TeX は, 数式を美しく組版するために作られました. そのため, 数式を多く使う理工系や情報系の論文は, LaTeX で書くのが一般的です.

図のビルドの箱にある 3 つのプログラムが, 原稿から PDF を作ります. 日本語を扱えるプログラムの組み合わせは複数あり (pLaTeX, upLaTeX, LuaLaTeX など), どれを使うかで設定が変わるため, 環境を作るときに迷いやすいところです. 本資料では日本語に対応した **pLaTeX** で原稿を組版して `.dvi` という中間ファイルを作り, **dvipdfmx** で `.dvi` を PDF に変換します. 参考文献の一覧は, **pbibtex** が `.bib` の書誌と `.bst` の書式から作ります. SSI のテンプレートは pLaTeX 用に作られているので, それに合わせます.

~~~ text
paper.tex  --(platex)-->  paper.dvi  --(dvipdfmx)-->  paper.pdf
~~~

図や数式の番号を確定させるには, pLaTeX を 2 回以上動かし, 間に pbibtex も動かす必要があります. この手順は **latexmk** というプログラムが必要な順に必要な回数だけ自動で動かすので, 書き手が回数を数える必要はありません.

# TeX Live のインストール

**TeX Live** は, pLaTeX, dvipdfmx, latexmk と日本語のフォントをまとめた配布です. 容量が約 10 GB あり, インストールには数時間かかることがあります. 時間に余裕のあるときに, 電源とネットワークにつないだ状態で始めてください.

## macOS

[共通資料 プログラミング用の設定](setup.html)で入れた Homebrew で, TeX Live の macOS 版 (MacTeX) を入れます. `-no-gui` は, 付属のエディタなどを除いた版です. エディタには VSCode を使うので, こちらで足ります.

~~~ bash
brew install --cask mactex-no-gui
~~~

途中で macOS のパスワードを求められたら入力します. 終わったらターミナルを開き直します.

## Windows

winget には TeX Live がありません. TeX Live の公式サイトからインストーラ [install-tl-windows.exe](https://mirror.ctan.org/systems/texlive/tlnet/install-tl-windows.exe) をダウンロードし, ダブルクリックで実行します. 警告が出たら「詳細情報」から「実行」を選びます.

最初に開く画面で **Install** を押します.

![最初に開く TeX Live installer の画面. 右下に Install のボタンがある](/images/common/latex/texlive-win-start.png)

しばらくすると, TeX Live 2026 インストーラの画面が開きます. インストール先と用紙の大きさ (A4) は, 設定を変えずに **インストール** を押します. 必要なディスク容量は約 10 GB です. 空き容量が足りるかを, この画面で確かめてください.

![TeX Live 2026 インストーラの画面. インストール先は C:/texlive/2026, 必要なディスク容量は 10213 MB, 用紙は A4](/images/common/latex/texlive-win-settings.png)

インストールが始まると, 入れたパッケージが 1 行ずつ表示されます. 5,000 を超えるパッケージを 1 つずつダウンロードするので, 回線によっては終わるまで数時間かかります. 途中でウィンドウを閉じたり, パソコンをスリープさせたりしないでください. 右下の「閉じる」が押せるようになったら完了です. 閉じたら PowerShell を開き直します.

![インストール中の画面. Installing [0014/5187, ...] のように, パッケージの番号と経過時間, 予想の合計時間が表示される](/images/common/latex/texlive-win-progress.png)

::: warn

インストール先のパスに日本語などの ASCII 以外の文字が含まれると, インストールに失敗することがあります. 既定のインストール先 (`C:\texlive\2026` のような場所) から変えないでください.

:::

::: note

Windows には MiKTeX という別の配布もあり, winget で入れられます. MiKTeX は, 足りないパッケージをビルドのたびに取りに行く仕組みで, latexmk の実行には別途 Perl が必要です. 本資料の設定は TeX Live を前提にしているので, TeX Live を使ってください.

:::

## インストールの確認

ターミナル (Windows は PowerShell) で次の 3 つを実行し, いずれもバージョンが表示されることを確認します.

~~~ bash
platex --version
dvipdfmx --version
latexmk --version
~~~

`platex` が見つからないと表示された場合は, ターミナルを開き直してからもう一度試します. それでも見つからない場合は, パソコンを再起動します.

TeX Live を入れる前から VSCode を開いていた場合は, VSCode もすべて終了して起動し直します (macOS はウィンドウを閉じるだけでは終了しないので, `Cmd + Q` で終了します). 起動中の VSCode は, TeX Live を入れる前のコマンドの探し場所 (環境変数 `PATH`) を持ち続けるので, ターミナルで確認できても VSCode からのビルドでは `latexmk` が見つからないことがあります.

# VSCode の LaTeX Workshop

VSCode では, 拡張機能 **LaTeX Workshop** で LaTeX の原稿を編集します. [共通資料 プログラミング用の設定](setup.html)の拡張機能の手順と同じく, 左の拡張機能のアイコンを押し, 検索窓に `latex` と入力して `LaTeX Workshop` の `install` を押します. すでに入れていれば, この手順は不要です.

LaTeX Workshop は, 既定では `.tex` を書き換えるたびに pdfLaTeX という英語向けのプログラムでビルドしようとします. 日本語の原稿は pdfLaTeX では組版できません. 次に作る原稿のリポジトリには, pLaTeX でビルドする設定のファイルが入っています ([ビルドの設定ファイル](#ビルドの設定ファイル)).

# 原稿のリポジトリを作る

原稿は, 講義の進捗を記録するリポジトリとは別のリポジトリで管理します. 共著者である教員と共有する範囲を, 原稿だけに限るためです.

## テンプレートから作る

原稿のリポジトリは, 教員が用意した**テンプレートリポジトリ** [yakagika/ssi-paper-template](https://github.com/yakagika/ssi-paper-template) から作ります. SSI の配布するテンプレートに, 本資料の設定 (ビルドの設定, 参考文献の書式, 記録しないファイルの指定) を加えたものです. 何を変えてあるかは[テンプレートの中身](#テンプレートの中身)で説明します.

1. ブラウザで GitHub にログインした状態で, テンプレートリポジトリのページを開きます.
2. 右上の緑のボタン **Use this template** を押し, **Create a new repository** を選びます.

    ![テンプレートリポジトリのページ. 右上の Use this template を押すと, Create a new repository と Open in a codespace の 2 つが出る](/images/common/latex/use-template.png)

3. 入力画面で次のようにします.
    - **Owner**: 自分のアカウント
    - **Repository name**: 原稿だと分かる名前 (例: `ssi2026-paper`)
    - **visibility**: **Private** を選びます
    - **Include all branches**: チェックを入れないままにします
4. **Create repository** を押します.

自分のアカウントに, テンプレートと同じファイルを持つ private のリポジトリができます. このリポジトリは中身を複写した別のリポジトリで, テンプレートの変更の履歴も, テンプレートとのつながりも持ちません. 自分のリポジトリなので, 自由に commit して push できます.

作成したら, [教員を Collaborator に招待する](git.html#教員を-collaborator-に招待する)の手順で教員を招待し, 作業用のディレクトリへ `clone` します. clone するのは, いま作った**自分のリポジトリ**です.

~~~ bash
cd ~/work
git clone https://github.com/<自分のユーザ名>/ssi2026-paper.git
cd ssi2026-paper
git remote -v
~~~

`git remote -v` は, push の送り先 (`origin`) を表示します. 自分のユーザ名のリポジトリが表示されていれば, そのまま使えます.

::: warn

テンプレートリポジトリ (`yakagika/ssi-paper-template`) を直接 clone しないでください. 送り先が教員のテンプレートになり, push は権限がないので拒否されます. `git remote -v` に `yakagika/ssi-paper-template` と表示されたら, そのディレクトリは削除し, 自分のリポジトリを clone し直します.

:::

# テンプレートの中身

## 入っているファイル

clone したリポジトリには, 次のファイルが入っています.

~~~ text
ssi2026-paper/
├── .gitignore
├── .latexmkrc
├── .vscode/
│   └── settings.json
├── README.md
├── SICE-SSI.sty
├── figure/
│   └── count.png
├── literature/
│   ├── README.md
│   └── TEMPLATE.md
├── paper.tex
├── references.bib
├── sice-ssi.bst
└── tools/
    └── check_refs.py
~~~

ファイルを, [LaTeX で原稿を書く理由](#latex-で原稿を書く理由)の図の区分の順に並べると, 次のようになります.

| 区分 | ファイル | 内容 |
|---|---|---|
| 様式 | `SICE-SSI.sty` | 余白, 文字の大きさ, 題目の書式などを決める SSI の様式のファイル. 配布元のまま. クラスファイルには TeX Live に入っている `jarticle` を使う |
| 様式 | `sice-ssi.bst` | 参考文献を SSI の推奨する形式に整える設定 |
| 本文 | `paper.tex` | 原稿. はじめは見本の骨組みが書いてあり, これを書き換えて自分の原稿にする |
| 本文 | `figure/` | 原稿に載せる図を置くディレクトリ. 見本の図が 1 枚入っている |
| 文献 | `references.bib` | 参考文献の書誌の一覧 ([references.bib に書誌を書く](#references.bib-に書誌を書く)) |
| 文献 | `literature/` | 文献の本文の PDF と, 本文を読んで確かめた記録を置くディレクトリ ([参考文献を集めて管理する](#参考文献を集めて管理する)) |
| 文献 | `tools/check_refs.py` | 引用した文献ごとに, 本文と確かめた記録がそろっているかを検査するプログラム ([検査のプログラムで確かめる](#検査のプログラムで確かめる)) |
| 設定 | `.latexmkrc`, `.vscode/settings.json` | 保存したら pLaTeX でビルドする設定 ([ビルドの設定ファイル](#ビルドの設定ファイル)) |
| 設定 | `.gitignore` | 記録の対象から外すファイルの指定 ([記録するもの](#記録するもの)) |

SSI の様式そのもの (`SICE-SSI.sty`) は, 大会のページの発表要領で配布されています. 2026 年の大会では[SSI2026 の発表要領](https://www.sice.or.jp/org/SSI2026/presentation.html)にあり, 原稿の分量などの決まりもそこに書かれています. 投稿の前に, その年の発表要領を読んでください.

## SSI の配布版から変えたところ

SSI の配布する見本 (`sample.tex`) から, 次の 4 点を変えてあります.

**図を読み込む指定**. 配布版は, 図を読み込むパッケージを `\usepackage[dvips]{graphicx}` と指定しています. `dvips` は, `.dvi` を PDF でなく PostScript という形式に変換するプログラムです. この指定のまま Python で作った PNG の図を読み込むと, 図の大きさを読み取れず, `Cannot determine size of graphic` というエラーでビルドが止まります. 本資料では dvipdfmx で PDF を作るので, テンプレートでは `\usepackage[dvipdfmx]{graphicx}` に変えてあります. 他の学会のテンプレートを使うときも, この指定を確かめてください.

**参考文献**. 配布版は参考文献を原稿の末尾に手で書く方式です. テンプレートでは, 文献の情報を `references.bib` にまとめて書き, 番号と書式は自動で整える方式に変えてあります. 書式を決める `sice-ssi.bst` は, 配布版の見本が推奨する形式に合わせて作ったものです.

**ビルドと記録の設定**. `.latexmkrc`, `.vscode/settings.json`, `.gitignore` を加えてあります. 中身は次の節で説明します.

**文献の管理**. 文献の本文と, 本文を読んで確かめた記録を置く `literature/` と, それを検査するプログラム `tools/check_refs.py` を加えてあります. 使い方は[参考文献を集めて管理する](#参考文献を集めて管理する)で説明します.

## ビルドの設定ファイル

ビルドの設定は 2 つのファイルにあります. どちらもリポジトリに記録されているので, 教員が clone したときも同じ設定でビルドできます.

1 つ目は, latexmk の設定ファイル `.latexmkrc` です. ファイル名は `.` から始まります.

~~~ perl
$latex = 'platex -synctex=1 -interaction=nonstopmode -file-line-error %O %S';
$bibtex = 'pbibtex %O %B';
$dvipdf = 'dvipdfmx %O -o %D %S';
$pdf_mode = 3;
~~~

1 行目は, 組版に `platex` を使う指定です. 後ろの 3 つのオプションは, PDF と原稿の行を対応づける情報を作ること, エラーで止まらず最後まで処理すること, エラーの位置をファイル名と行番号で表示することを指定します. 2 行目は, 参考文献の一覧を作るのに日本語に対応した `pbibtex` を使う指定です. 3 行目は, `.dvi` から PDF への変換に `dvipdfmx` を使う指定です. 4 行目の `$pdf_mode = 3` は, latexmk に「`.dvi` を作り, dvipdfmx で PDF にする」という手順を選ばせます.

2 つ目は, VSCode の設定ファイル `.vscode/settings.json` です.

~~~ json
{
    "latex-workshop.latex.recipe.default": "latexmk (latexmkrc)",
    "latex-workshop.latex.autoBuild.run": "onSave"
}
~~~

1 行目は, LaTeX Workshop に `.latexmkrc` の設定どおりに latexmk を動かす手順 (recipe) を選ばせます. 2 行目は, ファイルを保存したときにビルドする指定です. このファイルはこのリポジトリを開いたときだけ効くので, 他のリポジトリの VSCode の設定は変わりません.

## 保存でビルドされることの確認

VSCode でリポジトリのディレクトリを開き, `paper.tex` を開きます. 何か 1 文字書き足して消し, `Ctrl + S` (macOS は `Cmd + S`) で保存します.

保存するとビルドが始まり, 画面の下端のステータスバーに進み具合が表示されます. 終わると `paper.tex` と同じディレクトリに `paper.pdf` ができます. エディタの右上にある View LaTeX PDF のアイコンを押すか, `Ctrl + Alt + V` (macOS は `Cmd + Option + V`) を押すと, PDF がエディタの右側に開きます. 開いた PDF は, 保存してビルドし直すたびに更新されます.

![Windows でビルドした後の画面. 左のエクスプローラーに paper.pdf と, ビルドの途中で作られた paper.aux などのファイルが並び, 中央に paper.tex, 右に paper.pdf が開いている](/images/common/latex/build-result-win.png){.wide}

左のエクスプローラーには, `paper.pdf` のほかに `paper.aux` や `paper.log` などのファイルが増えます. これらはビルドの途中で作られるファイルで, 記録の対象から外してあります ([記録するもの](#記録するもの)).

ビルドに失敗すると, 画面の下の「問題」(Problems) の欄にエラーが表示されます. エラーの読み方は[エラーが出たとき](#エラーが出たとき)で扱います.

# 原稿の書き方

テンプレートの `paper.tex` には, はじめから原稿の骨組みが書いてあります. この節では骨組みを例に書き方を説明します. 自分の原稿は, `paper.tex` の中身を書き換えて作ります.

## 原稿の骨組み

次がテンプレートの `paper.tex` です. SSI の原稿に必要な要素をひととおり含みます. 研究の内容は架空のもので, 参考文献のうち日本語の 2 件も実在しません.

~~~ latex
\documentclass{jarticle}
\usepackage{SICE-SSI}
\usepackage[dvipdfmx]{graphicx}
\usepackage{amsmath}
\usepackage{url}

\begin{document}

\title{大学図書館の貸出記録による利用者の類型化}
\author{○千葉太郎\ \ 商科花子\ （千葉商科大学）}
\abstract{
  大学図書館の貸出記録から利用者の行動を類型化した．
  （ここに 3〜5 行で目的，方法，結果を書く．）
}
\keyword{クラスタリング，図書館，貸出記録}

\maketitle\thispagestyle{empty}
\pagestyle{empty}

\section{はじめに}

大学図書館の利用者は，目的によって借りる本の分野と期間が異なる\cite{tanaka2020}．
本研究では，貸出記録をクラスタリングして利用者を類型化する\footnote{データは匿名化されたものを用いた．}．

\section{方法}

\subsection{データ}

2025 年度の貸出記録 1,200 件を，分野ごとに集計して用いた\cite{suzuki2018}．記録の内訳を Table~\ref{tab:data} に示す．

\begin{table}[t]
  \centering
  \caption{Number of loans by field.}
  \label{tab:data}
  \begin{tabular}{lr}
    \hline
    Field & Loans \\
    \hline
    Literature & 480 \\
    Science & 420 \\
    Qualification & 300 \\
    \hline
  \end{tabular}
\end{table}

\subsection{分析の手法}

利用者 $i$ の特徴量を $\boldsymbol{x}_i$，クラスタ $k$ の中心を $\boldsymbol{\mu}_k$ とし，
式 \eqref{eq:kmeans} の $J$ を最小にする k-means 法\cite{macqueen1967}を用いた．
\begin{equation}
  J = \sum_{k=1}^{K} \sum_{i \in C_k} \| \boldsymbol{x}_i - \boldsymbol{\mu}_k \|^2
  \label{eq:kmeans}
\end{equation}

\section{結果}

週ごとの貸出件数を Fig.~\ref{fig:count} に示す．

\begin{figure}[t]
  \centering
  \includegraphics[width=0.9\linewidth]{figure/count.png}
  \caption{Number of loans per week.}
  \label{fig:count}
\end{figure}

\section{おわりに}

（ここに結論を書く．）

\small
\bibliographystyle{sice-ssi}
\bibliography{references}
\normalsize

\end{document}
~~~

VSCode 上で保存すると, 次の PDF ができます. 表と図は `[t]` の指定によりページの上端に置かれ, 本文は 2 段組になります.

![骨組みをビルドした結果. 題目からキーワードまでが 1 段組, 本文と参考文献が 2 段組になり, 図, 表, 数式, 脚注, 参考文献に番号が振られている](/images/common/latex/paper-skeleton.png)

LaTeX の原稿は, `\` で始まる**コマンド**と, `\begin{...}` から `\end{...}` までで範囲を指定する**環境**で書式を指示します. `\begin{document}` より前を**プリアンブル**といい, 使う様式とパッケージを宣言します. 骨組みの 1〜5 行目は, `jarticle` (日本語の論文の基本の書式) に SSI の様式 `SICE-SSI` を重ね, 図を読み込む `graphicx`, 数式を書く `amsmath`, 参考文献の URL を書く `url` を使う宣言です.

本文の `\cite{...}` は文献を引く指示です. 引く文献の集め方と書誌の書き方は, [参考文献を集めて管理する](#参考文献を集めて管理する)で扱います.

::: note

SSI の見本は, 句読点に全角の「，」と「．」を使っています. 骨組みもそれに合わせています. どちらに揃えるかは, 投稿先の見本と共著者の指示に従ってください.

:::

## 題目, 著者, 概要, キーワード

`\title`, `\author`, `\abstract`, `\keyword` に書いた内容は, `\maketitle` の位置に 1 段組で組まれます. SSI の様式では次の点に従います.

- **著者**: 発表する人 (登壇者) の名前の前に `○` を付けます. 名前の間は `\ \ ` で空白を空け, 最後に所属を全角の括弧で書きます
- **概要**: 目的, 方法, 結果を 3〜5 行にまとめます
- **キーワード**: 3〜5 語を `，` で区切ります

`\maketitle` の後の `\thispagestyle{empty}` と `\pagestyle{empty}` は, ページ番号を付けない指定です. SSI の見本のとおりに残してください.

## 節と小節

`\section{...}` で節, `\subsection{...}` で小節を作ります. 番号 (1, 2.1 など) は LaTeX が振ります. 番号を付けたくない見出しには `\section*{...}` と `*` を付けます.

本文の段落は, 空行で区切ります. 1 行の改行だけでは段落は変わりません. 原稿のテキストでは 1 文ごとに改行しておくと, git の差分が文単位で表示され, 教員の添削がどの文に入ったかを読みやすくなります.

## 数式

文中の数式は `$` で囲みます. `$\boldsymbol{x}_i$` は太字のベクトル $\boldsymbol{x}_i$ に, `_` は下付き, `^` は上付きになります.

番号を付けて別の行に置く数式は `equation` 環境で書き, `\label{...}` で名前を付けます. 本文からは `\eqref{...}` で参照すると, 括弧つきの番号 (1) が入ります.

~~~ latex
\begin{equation}
  J = \sum_{k=1}^{K} \sum_{i \in C_k} \| \boldsymbol{x}_i - \boldsymbol{\mu}_k \|^2
  \label{eq:kmeans}
\end{equation}
~~~

`\sum_{k=1}^{K}` は $\sum_{k=1}^{K}$ に, `\in` は $\in$ に, `\|` はノルムの記号 $\|$ になります. 記号の書き方が分からないときは, 「LaTeX 記号名」で検索するか, 書きたい数式をコーディングエージェントに伝えて LaTeX の書き方を尋ねてください. 尋ねた結果は, ビルドした PDF で意図した数式になっているかを必ず確認します.

## 図

図のファイルは, リポジトリの `figure` というディレクトリに置きます. Python で作った図は, `savefig` で解像度を指定して PNG で保存します.

~~~ python
fig.savefig("figure/count.png", dpi=300)
~~~

`dpi=300` は, 1 インチあたり 300 画素で保存する指定です. 2 段組の原稿では図が小さく印刷されるので, 既定の解像度では文字がにじみます.

原稿では `figure` 環境の中で `\includegraphics` を使って読み込みます. `width=0.9\linewidth` は, 図の幅を段の幅の 9 割にする指定です. 段をまたいで横いっぱいに置きたい図は, `figure` を `figure*` に変えます.

~~~ latex
\begin{figure}[t]
  \centering
  \includegraphics[width=0.9\linewidth]{figure/count.png}
  \caption{Number of loans per week.}
  \label{fig:count}
\end{figure}
~~~

SSI の様式では, 図の説明文 (`\caption`) と図の中の文字を英語で書き, 本文からは「Fig.~\ref{fig:count} に示す」のように `Fig.` を付けて参照します. `~` は改行しない空白で, 「Fig.」と番号が行をまたいで分かれるのを防ぎます. Python で図を作るときも, 軸の名前などを英語にしておきます.

## 表

表は `table` 環境の中に `tabular` 環境で書きます. `{lr}` は列ごとの文字の寄せ方で, `l` は左寄せ, `r` は右寄せ, `c` は中央です. 列は `&` で区切り, 行の終わりに `\\` を書きます. `\hline` は横線です.

~~~ latex
\begin{table}[t]
  \centering
  \caption{Number of loans by field.}
  \label{tab:data}
  \begin{tabular}{lr}
    \hline
    Field & Loans \\
    \hline
    Literature & 480 \\
    \hline
  \end{tabular}
\end{table}
~~~

表の説明文は表の上に置くので, `\caption` を `tabular` より前に書きます. 本文からは `Table~\ref{tab:data}` で参照します.

## 脚注

`\footnote{...}` を書いた位置に番号が入り, 内容は段の下に置かれます. 題目に付ける注 (他の学会で発表済みであることの断り書きなど) は, `\title` の中で `\thanks{...}` を使います.

## エラーが出たとき

ビルドに失敗すると, 「問題」(Problems) の欄にエラーの内容と行番号が出ます. 行番号の位置か, その少し前に原因があります. 初めのうちによく出るエラーと警告は次の 4 つです.

| エラーの表示 | よくある原因 |
|---|---|
| `Undefined control sequence` | コマンドの綴りの誤り, またはそのコマンドを含むパッケージを `\usepackage` していない |
| `Missing $ inserted` | `_` や `^` を `$` の外で使った. 文中で記号として書くときは `\_` と書く |
| `File 'figure/count.png' not found` | 図のファイルの名前か置き場所の誤り. `.tex` からの相対パスで書く |
| `Citation 'tanaka2020' on page 1 undefined` | `\cite` の名前が `references.bib` の文献の名前と一致しない, または `references.bib` を保存していない |

`%` から行末まではコメントとして無視されます. 本文で `%` を記号として書くときは `\%` と書きます.

PDF の参照が `??` と表示される場合は, 番号がまだ確定していません. もう一度保存すると latexmk が組版を繰り返し, 番号が入ります. それでも `??` のままなら, `\label` と `\ref` の名前が一致しているかを確認します.

# 参考文献を集めて管理する

論文の主張は, 先行研究の文献か, 自分の分析の結果を根拠にします. 文献を根拠にできるのは, その文献に実際に書かれている内容だけです. 本節では, 文献の本文を集めてから原稿で引用するまでを, テンプレートのファイルに沿って扱います.

## 文献を使うときの 3 つの決まり

本資料では, 文献を次の 3 つの決まりで扱います.

1. **本文を手元に保存した文献だけを使う**: 文献の本文の PDF を, リポジトリの `literature/` に保存します.
2. **保存した文献の書誌を `references.bib` に書く**: 本文からは, そこに書いた名前で引用します.
3. **引用する前に本文を読み, 引く主張が書かれていることを確かめる**: 該当する箇所をエージェントに探させても構いませんが, 示された箇所は自分で開いて確かめます. 確かめたことを `literature/` に記録します.

1 つ目の決まりは, エージェントに文献を調べさせるときのためのものです. 論文を公開しているサイトの多くは, AI のプログラムからの読み込みを止めています. そのためエージェントが読めるのは, 検索結果に出る題名や要旨 (論文の冒頭の短い要約) だけのことがよくあります. それでもエージェントは, 本文を読んだかのように内容を書くことがあります. その内容は記憶や推測から作られているので, 文献に書かれていない主張を文献のものとして書くことになります. 書かれていない内容を文献の主張として論文に載せれば, 意図していなくても捏造です. 本文を保存した文献だけを使うと決めておけば, 本文を読める状態にあったかどうかを, ファイルの有無で確かめられます.

文献の探し方と, 文献が実在するかの確かめ方は, データサイエンスプロジェクトの[先行研究を探し, 本文を確かめる](/courses/dsproj/llm.html#literature)にあります.

## 文献の本文を保存する

文献の PDF は, `literature/<名前>.pdf` というファイル名で保存します. `<名前>` は, `references.bib` に書く文献の名前 (`\cite{...}` に書く名前) と同じにします (例: `tanaka2020.pdf`). 名前をそろえておくと, 文献ごとに本文があるかを, プログラムで確かめられます ([検査のプログラムで確かめる](#検査のプログラムで確かめる)). 名前はファイル名にもなるので, 英数字だけで付けます. 検索サイトから写した書誌の名前に `:` などが入っていたら, 書き換えます.

PDF は, 論文を公開している出版社や学会のサイト, J-STAGE, 大学の図書館のサービスから, 自分のブラウザでダウンロードします. エージェントはこれらのサイトから読み込めないことが多いので, ダウンロードは人が行い, 保存した PDF をエージェントに読ませます. 本文を入手できない文献は引用しません.

`literature/` の PDF は, git の記録の対象から外してあります (`.gitignore` の `literature/*.pdf`). 論文の PDF をリポジトリに記録すると, 他人の著作物を配り直すことになり, リポジトリの容量も増えるためです. 教員は, [本文を確かめた記録を書く](#本文を確かめた記録を書く)で書く記録の書誌から本文をたどります.

::: note

テンプレートに `literature/` と `tools/` が加わる前に原稿のリポジトリを作った場合は, [テンプレートリポジトリ](https://github.com/yakagika/ssi-paper-template)のページから `literature/README.md`, `literature/TEMPLATE.md`, `tools/check_refs.py` を開いてダウンロードし, 自分のリポジトリの同じ場所に置きます. `.gitignore` の末尾には `literature/*.pdf` の 1 行を足します. 置いたら, 教員の手元にも検査のプログラムが届くように, `git add .gitignore tools/ literature/` で記録して commit します.

:::

## references.bib に書誌を書く

文献の書誌は `references.bib` に 1 件ずつ書きます. 本文の番号と参考文献の一覧の書式は, ビルドのときに自動で整います. 次がテンプレートの `references.bib` です.

~~~ bibtex
@article{tanaka2020,
  author  = {田中 一郎},
  title   = {大学図書館の利用実態},
  journal = {図書館学研究},
  volume  = {12},
  number  = {3},
  pages   = {45--56},
  year    = {2020}
}

@book{suzuki2018,
  author    = {鈴木 次郎 and 佐藤 花子},
  title     = {データ分析入門},
  publisher = {商科出版},
  year      = {2018}
}

@inproceedings{macqueen1967,
  author    = {MacQueen, J.},
  title     = {Some methods for classification and analysis of multivariate observations},
  booktitle = {Proceedings of the Fifth Berkeley Symposium on Mathematical Statistics and Probability},
  volume    = {1},
  pages     = {281--297},
  year      = {1967}
}

@misc{ssi2026,
  author = {{計測自動制御学会 システム・情報部門}},
  title  = {SSI2026 発表要領},
  url    = {https://www.sice.or.jp/org/SSI2026/presentation.html},
  note   = {2026 年 10 月 9 日参照}
}
~~~

1 件は `@種類{名前, 項目 = {値}, ...}` の形です. `名前` は本文の `\cite{...}` に書く名前で, 著者と年を組み合わせると覚えやすくなります. よく使う種類は次の 4 つです.

| 種類 | 文献 | 主な項目 |
|---|---|---|
| `article` | 学術雑誌の論文 | `author`, `title`, `journal`, `volume`, `number`, `pages`, `year` |
| `inproceedings` | 学会の予稿集の論文 (SSI の原稿もこれ) | `author`, `title`, `booktitle`, `pages`, `year` |
| `book` | 書籍 | `author`, `title`, `publisher`, `year` |
| `misc` | Web のページなど | `author`, `title`, `url`, `note` |

項目の書き方は次のとおりです.

- **著者**: 複数の著者は ` and ` でつなぎます. 日本語の名前は姓と名の間に空白を入れます. 学会や組織のように姓と名に分けない名前は, `{{...}}` と二重の括弧で囲みます
- **ページ**: `45--56` のように `-` を 2 つ続けます. 書式の指定により `45/56` と表示されます
- **Web のページ**: `url` にアドレスを, `note` に参照した日を書きます

論文の検索サイト (Google Scholar, CiNii Research など) では, 文献の情報を BibTeX の形式で書き出せます. 書き出したものを `references.bib` に貼り付け, `名前` を分かりやすいものに変えて使えます. ただし書き出した情報は, 項目が欠けていたり, 日本語の著者名が崩れていたりすることがあります. ビルドした PDF で, 著者, 題目, 巻, ページ, 年を元の文献と見比べてください.

保存した PDF から, エージェントに書誌を書かせても構いません. ただし, 著者名, 巻, ページ, 年を誤ることがあり, 書誌の誤りはそのまま引用の誤りになります. 書かせた書誌は, PDF の冒頭の書誌の欄と見比べて確かめます. DOI (論文ごとに振られた識別子) が分かる文献は, 書誌を返すサービス (Crossref の API など) から書誌を取り出して照らし合わせることもできます.

## 本文を確かめた記録を書く

`\cite` で引く前に, 文献ごとに `literature/<名前>.md` に記録を書きます. `literature/TEMPLATE.md` を写して名前を変え, 括弧の欄をすべて書き換えます. 欄は次の 5 つです.

- **書誌**: 著者, 年, 題名, 掲載誌か書名, DOI か URL
- **読んだ箇所**: 節の名前かページ. 少なくとも序論と結論, 引用したい主張が書かれた節を読みます
- **内容の要約**: 1〜3 文
- **原稿のどこで, 何の根拠として引用するか**: 例えば「はじめにの 2 段落目で, 貸出の期間が分野で異なることの根拠」
- **確かめた人と日付**: エージェントに該当箇所を探させたときも, 示された箇所を自分で開いて確かめ, そのことを書きます

要旨だけを読んで引用してはいけない理由は, [先行研究を探し, 本文を確かめる](/courses/dsproj/llm.html#literature)にあります. エージェントにこの記録を書かせる手順の例は, 共通資料の[skill: 繰り返す手順を切り出す](agent.html#skill-繰り返す手順を切り出す)の 2 つ目の例 (文献の本文確認) です. その skill の例は記録のファイル名を著者と年にしていますが, このリポジトリでは `references.bib` の名前にそろえます.

## 本文から引用する

記録を書いた文献は, 本文の中で, その文献に依拠する文の位置に `\cite{名前}` を書いて引用します. 骨組みの `paper.tex` では「借りる本の分野と期間が異なる\cite{tanaka2020}」のように書いています. 参考文献の一覧を置く位置 (本文の最後) には, 次の 4 行を書きます.

~~~ latex
\small
\bibliographystyle{sice-ssi}
\bibliography{references}
\normalsize
~~~

`\bibliographystyle{sice-ssi}` は書式の指定で, `sice-ssi.bst` を使います. `\bibliography{references}` は文献の一覧のファイル `references.bib` の指定で, 拡張子は付けません. 前後の `\small` と `\normalsize` は, 参考文献の文字を本文より一段小さくする指定です.

ビルドすると, 本文で引用した文献だけが, 引用した順に番号つきで並びます. 引用した箇所には上付きの番号 `1)` が入ります. テンプレートの `references.bib` には 4 件ありますが, 本文で引用していない `ssi2026` は一覧に載りません. 書式は SSI の見本が推奨する次の形で, 英語の文献は句読点が半角になります.

~~~ text
雑誌論文: 田中一郎：大学図書館の利用実態，図書館学研究，12-3，45/56（2020）
単行本:   鈴木次郎，佐藤花子：データ分析入門，商科出版（2018）
予稿集:   J. MacQueen: Some methods for classification ..., Proceedings of ..., 1, 281/297 (1967)
Web:      計測自動制御学会 システム・情報部門：SSI2026 発表要領，https://...（2026 年 10 月 9 日参照）
~~~

巻の番号 (`12`, `1`) は太字で表示されます.

`references.bib` を書き換えても PDF に反映されないときは, `paper.tex` を開いて保存し直します.

## 検査のプログラムで確かめる

3 つの決まりは, 書いておくだけでは守られないことがあります. 書き手が忘れることもあり, エージェントも, 会話で指示した決まりを次の session では守らないことがあります. そこで, テンプレートの `tools/check_refs.py` で機械的に確かめます. このプログラムは, 原稿 (`paper.tex` と, そこから `\input` で読み込むファイル) の `\cite` から文献の名前を集め, 名前ごとに次の 3 つを確かめます.

- `references.bib` にその名前の文献がある
- `literature/<名前>.pdf` があり, 空のファイルでない
- `literature/<名前>.md` があり, 5 つの欄がすべて書かれていて, 書き換えていない括弧の欄が残っていない

プログラムが確かめるのはファイルと欄がそろっているかまでで, 記録の内容が本文と合っているかは確かめられません. それは自分で本文と見比べます.

リポジトリの一番上のディレクトリで次を実行します. Python の標準ライブラリだけを使うので, [共通資料 Python の環境構築](python1.html)で入れた `uv` があれば動きます.

~~~ bash
uv run tools/check_refs.py
~~~

テンプレートの見本の原稿は, 本文も記録も無い文献を引いているので, そのままでは次のように表示されます.

~~~ text
NG tanaka2020
   - literature/tanaka2020.pdf がありません (本文の PDF を保存してください)
   - literature/tanaka2020.md がありません (literature/TEMPLATE.md を写して記録を書いてください)
...
引用した文献 3 件のうち, そろっていないもの 3 件
~~~

見本の引用を自分の文献に置き換え, 3 つがそろうと, 文献ごとに `OK` と表示されます. そろっていない文献があると, プログラムは終了コード 1 で終わります. 終了コードは, エージェントや hook がプログラムの成否を判定するのに使います.

エージェントに原稿を書かせるときは, リポジトリの `AGENTS.md` に次のような決まりを書き足すと, 引用を加えるたびに検査を実行させられます.

~~~ markdown
## 文献

- 文献は literature/<名前>.pdf に本文が保存されたものだけを使う. PDF が無い文献は引用しない.
- 引用を加える前に本文を読み, literature/<名前>.md に記録を書く (literature/TEMPLATE.md を写す).
- paper.tex に \cite を加えたら uv run tools/check_refs.py を実行し, NG が無いことを確かめてから作業を終える.
~~~

`AGENTS.md` に書いた決まりも, エージェントが毎回守るとは限りません. 決まりを守らせる仕組みの強さの違いと, ファイルを書き換えるたびに検査を自動で実行する hook は, 共通資料の[決まりを守らせる仕組みの強さ](agent.html#決まりを守らせる仕組みの強さ)で扱います. push の前には, 自分でも検査を実行します.

# GitHub で教員と共有する

## 記録するもの

リポジトリには, 原稿を組版し直すのに必要なファイルだけを記録します. テンプレートから作ったリポジトリには, 次のファイルがはじめから記録されています.

| 記録するもの | 理由 |
|---|---|
| `paper.tex`, `references.bib` | 原稿と参考文献の一覧 |
| `figure/` の図 | 原稿が読み込む |
| `literature/` の記録 (`.md`) と `tools/check_refs.py` | 文献の本文を確かめた記録と, その検査のプログラム |
| `SICE-SSI.sty`, `sice-ssi.bst` | 原稿と参考文献の様式 |
| `.latexmkrc`, `.vscode/settings.json` | 誰が clone しても同じ設定でビルドするため |
| `.gitignore` | 誰が clone しても同じものを記録の対象から外すため |

組版した `paper.pdf` は記録しません. PDF は中身が文字でないので, git は行に分けて合わせられません. 教員と自分の両方が PDF を記録すると, 本文の別々の箇所を直していても, `git pull` のたびに PDF がコンフリクトになります. PDF は原稿からいつでも作り直せるので, 記録するのは原稿だけにし, PDF は各自の手元でビルドします.

テンプレートの `.gitignore` は, `.aux`, `.log`, `.dvi`, `.bbl`, `.synctex.gz` などの中間ファイルと, リポジトリの一番上にある PDF (`paper.pdf`) を記録の対象から外します. PDF の指定は `/*.pdf` で, 先頭の `/` があるので `figure/` に置いた PDF の図は外れません. `literature/` の文献の PDF も, 同じ `.gitignore` の `literature/*.pdf` で外してあります ([文献の本文を保存する](#文献の本文を保存する)). ビルドした後に `git status` を実行し, 中間ファイル, `paper.pdf`, 文献の PDF が出てこないことを確認してください.

## 記録して送る

[共通資料 バージョン管理とGitHub](git.html)の日常的に使うコマンドで, 原稿の変更を記録して送ります.

~~~ bash
git status
git diff paper.tex
git add paper.tex references.bib figure/ literature/
git commit -m "結果の節に貸出件数の図を加える"
git push
~~~

変更の確認は `paper.tex` の差分で行い, 紙面はビルドした PDF を目で確かめます.

## 教員の添削を取り込む

教員は, 原稿を手元に取り込んでビルドした PDF を読み, 原稿を直接直して commit することがあります. 教員が push した変更は `git pull` で手元に取り込み, 自分の変更と合わせます. `pull` と `merge` の使い方, 最初に一度だけ行う設定, コンフリクトの解決の手順は, [共通資料 バージョン管理とGitHub](git.html)の[pull: GitHub 側の変更を取り込む](git.html#pull-github-側の変更を取り込む)と[merge: 2 つの変更を合わせる](git.html#merge-2-つの変更を合わせる)で扱います.

原稿のリポジトリでは, 作業を始める前に毎回 `git pull` します. 取り込んだ後に `git log` を実行すると, 教員の commit が履歴に並んでいます. どこを直されたかは, `git show <commit の識別子>` で差分として確認できます.

手元の `paper.pdf` は記録していないので, `git pull` では更新されません. 取り込んだ後に VSCode で `paper.tex` を開いて保存し, PDF を作り直してから, 教員の添削が紙面に入っていることを確かめます.

教員と自分が `paper.tex` の同じ行を直していると, `git pull` はコンフリクトで止まります. そのときは[コンフリクトの解決](git.html#コンフリクトの解決)の手順で印を消して書き直し, 保存して PDF を作り直し, 紙面を確かめてから commit します. どちらを残すか判断できないときは, `git merge --abort` で合流を始める前の状態に戻し, 教員に相談してください.

# 演習

::: note

### Exercise LATEX-1

**テンプレートから原稿のリポジトリを作り, 保存でビルドする**

1. `platex --version`, `dvipdfmx --version`, `latexmk --version` がすべて表示されることを確認する.
2. テンプレートリポジトリから, 自分のアカウントに原稿用の private のリポジトリを作る.
3. 教員を Collaborator に招待し, 自分のリポジトリを手元に clone する.
4. `git remote -v` で, 送り先が自分のリポジトリになっていることを確認する.
5. VSCode で `paper.tex` を開いて保存し, `paper.pdf` ができることを確かめる.

次の 2 つを説明できるようにしてください.

- テンプレートリポジトリを直接 clone してはいけない理由
- テンプレートの `paper.tex` で, `graphicx` の指定を `dvips` から `dvipdfmx` に変えてある理由

<details class="protected" data-pass="yakagika">
<summary>回答例</summary>

5 で, 題目から参考文献までが 1 ページに収まり, 右の段の上端に図, 末尾に参考文献が 3 件入った PDF ができれば成功です.

テンプレートリポジトリを直接 clone すると, 送り先 (`origin`) が教員のテンプレートになります. 学生には書き込む権限がないので push が拒否され, 教員と原稿を共有できません. Use this template で作ったリポジトリは自分のものなので, それを clone すれば送り先も自分のリポジトリになります.

`dvips` の指定のままだと, PNG の図の大きさを読み取れず, `Cannot determine size of graphic` というエラーでビルドが止まります. 本資料は dvipdfmx で PDF を作るので, `graphicx` にもそれを伝えます.

</details>

:::

::: note

### Exercise LATEX-2

**自分の原稿の骨組みを作る**

自分の研究の題目で `paper.tex` を作ります. 次をすべて含めてください.

- 題目, 著者 (自分に `○`), 概要, キーワード
- 「はじめに」「方法」「結果」「おわりに」の 4 つの節
- 番号つきの数式を 1 つと, 本文からのその参照
- Python で作った図を 1 枚 (説明文は英語) と, 本文からのその参照
- 表を 1 つと, 本文からのその参照
- 本文からの参考文献の引用

中身はまだ仮の文章で構いません. 参考文献は, 見本の文献のまま引用して構いません. 自分の文献に置き換えるのは, 本文を確かめる手順を学んだ後の Exercise LATEX-4 です. ビルドした PDF で, 図, 表, 数式, 参考文献の番号が `??` でなく数字になっていることを確認してください.

<details class="protected" data-pass="yakagika">
<summary>回答例</summary>

[原稿の骨組み](#原稿の骨組み)の `paper.tex` が 1 つの回答例です. 参考文献は `references.bib` の見本の文献を, 本文で `\cite` します. `references.bib` に書いても, 本文で引用しない文献は一覧に載りません.

番号が `??` のまま残る場合は, `\label{...}` と `\ref{...}` (`\eqref{...}`, `\cite{...}`) の名前の綴りが一致しているかを確認します. `\label` は `\caption` より後に書きます. 前に書くと, 図や表でなく節の番号を指します.

</details>

:::

::: note

### Exercise LATEX-3

**原稿を push して教員と共有する**

1. Exercise LATEX-2 で書いた原稿をビルドした後, `git status` で, 中間ファイル (`.aux`, `.log`, `.dvi` など) と `paper.pdf` が出てこないことを確認する.
2. `paper.tex`, `references.bib`, `figure/` の変更を commit して push する.
3. GitHub のリポジトリのページで `paper.tex` を開き, 書き換えた原稿になっていること, `paper.pdf` と中間ファイルが無いことを確認する.
4. リポジトリの Settings の Collaborators で, 教員が招待を受け取ったか (Pending のままでないか) を確認する.

<details class="protected" data-pass="yakagika">
<summary>回答例</summary>

~~~ bash
git status
git add paper.tex references.bib figure/
git diff --staged --stat
git commit -m "SSI の原稿の骨組みを作る"
git push
~~~

`git diff --staged --stat` は, 記録するファイルの一覧と変更した行数だけを表示します. 中間ファイルと `paper.pdf` が一覧に入っていないことを, commit の前にもう一度確かめられます.

4 で Pending のままなら, 教員がまだ招待を受け取っていません. 招待は 7 日で失効するので, 失効していたら招待し直します.

</details>

:::

::: note

### Exercise LATEX-4

**文献を 3 件集め, 本文を確かめて引用する**

1. 自分の研究に関係する文献を 3 件探し, 本文の PDF を `literature/<名前>.pdf` に保存する.
2. 3 件の書誌を `references.bib` に書く. エージェントに書かせた場合は, PDF の冒頭の書誌の欄と見比べて確かめる.
3. 3 件それぞれの本文を読み, 引用する主張が書かれた箇所を自分で開いて確かめ, `literature/<名前>.md` に記録を書く.
4. Exercise LATEX-2 の原稿で, 見本の文献 (`tanaka2020`, `suzuki2018`, `macqueen1967`) の引用を 3 件の引用に置き換える. 見本の文献を根拠にして書いた仮の文章は, 自分の文献に合わせて書き直す.
5. `uv run tools/check_refs.py` で 3 件すべてが `OK` になることを確かめ, ビルドした PDF の参考文献の一覧を確かめる.
6. `git status` で文献の PDF が出てこないことを確かめてから, `paper.tex`, `references.bib`, `literature/` を commit して push する.

次の 2 つを説明できるようにしてください.

- エージェントに文献を調べさせるとき, 本文を保存した文献だけを使う理由
- 文献の PDF をリポジトリに記録しない理由

<details class="protected" data-pass="yakagika">
<summary>回答例</summary>

5 で 3 件すべてが `OK` になり, 最後の行が「そろっていないもの 0 件」になれば成功です. `NG` の文献は, 表示された欠け (書誌, PDF, 記録, 書き換えていない欄) を補います. 6 の `git status` に `literature/` の `.md` が出て, `.pdf` が出なければ, 記録の対象の指定は正しく働いています.

本文を保存した文献だけを使うのは, エージェントが本文を読めないまま, 題名や要旨から内容を推測して書くことがあるためです. 推測で書いた内容を文献の主張として論文に載せると, 文献に書かれていないことを根拠にすることになります. 本文のファイルがあれば, 読める状態にあったことをファイルの有無で確かめられ, 引く主張を本文で確かめることもできます.

文献の PDF を記録しないのは, 他人の著作物である論文を, リポジトリを通して配り直すことになるためと, リポジトリの容量が増えるためです. 教員は記録 (`.md`) の書誌から本文をたどれます.

</details>

:::

# この資料を使う講義

この資料は, 次の講義から参照されます. 講義ごとの扱いは, それぞれの講義の資料で案内します.

- [データサイエンスプロジェクト](/courses/dsproj/index.html)
- [特別講義DS](slds1.html)
- [データサイエンス実践](/courses/dsp/index.html)
