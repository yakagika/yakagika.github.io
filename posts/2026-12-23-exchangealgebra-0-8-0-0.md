---
title: exchangealgebra 0.8.0.0 と exchangealgebra-simulation 0.1.0.0 を公開しました
description: 交換代数を扱う Haskell ライブラリ exchangealgebra の 0.8.0.0 を公開し, シミュレーション機能を別 package に分けました. 生産モデルの実行例と 0.7 からの移行手順を紹介します.
tags:
    - haskell
    - hackage
    - exchangealgebra
    - accounting
    - simulation
    - release
featured: false
category: research
date: 2026-12-23
tableOfContents: true
open: true
---

2026-12-22 に [exchangealgebra 0.8.0.0](https://hackage.haskell.org/package/exchangealgebra-0.8.0.0) と [exchangealgebra-simulation 0.1.0.0](https://hackage.haskell.org/package/exchangealgebra-simulation-0.1.0.0) を Hackage に公開しました. 仕訳や振替を交換代数で扱う本体からシミュレーション機能を分け, モデルの記述と実行を担う package を新設しました. [GitHub Release](https://github.com/yakagika/ExchangeAlgebra/releases/tag/v0.8.0.0)も公開しています.

# 仕訳帳を使ったシミュレーション

`exchangealgebra-simulation` では, エージェントが各期に行う取引や生産を, 仕訳帳に記録するモデルを書けます. モデルは 1 期の処理を複数の段階に分け, 各段階を **イベント** (モデルが定義する型の値) で識別します. 実行時には期ごとに段階を順に処理し, 各記録に期とイベントを付けます.

簿記の仕訳は **会計の仕訳帳** に記録します. 未履行の注文など, モデルが簿記の外で追跡する数量は **契約の仕訳帳** に記録します. 実行時に借方と貸方の合計が一致するかは検査しません. 一致を要件とするモデルでは, 期末など, 貸借が一致すべき時点をテストします.

価格を固定して部門間の投入と産出を扱う産業連関モデルのテンプレートと, 取引ネットワークや投入係数を組み立てる部品が入っています. 最適化には, 焼きなまし法と実数値遺伝的アルゴリズムを使えます.

# 2 期の生産モデルを実行する

原材料 4 単位から始め, 2 期にわたって毎期 2 単位の原材料を製品に変える例です. `Event` 型の値 `Produce` が生産の段階を表し, `stageOf` がその段階の記録を定義します. 数量はどちらも非負で, 原材料の減少を `Hat`, 製品の増加を `Not` で表します.

Stack では resolver を `lts-24.65` (GHC 9.10) にし, `extra-deps` に `exchangealgebra-0.8.0.0` と `exchangealgebra-simulation-0.1.0.0` を追加します. 例を実行するコンポーネントの `dependencies` には `exchangealgebra`, `exchangealgebra-simulation`, `base`, `binary`, `containers`, `deepseq`, `hashable` を指定します. [シミュレーション package の使用例](https://github.com/yakagika/ExchangeAlgebra/tree/v0.8.0.0/exchangealgebra-simulation#run-a-production-stage)に設定例があります.

```haskell
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import qualified Data.Map.Strict as Map
import GHC.Generics (Generic)

import ExchangeAlgebra.Accounting.Account (AccountTitles(Products, RawMaterials))
import ExchangeAlgebra.Algebra.Base (CountUnit(Amount))
import ExchangeAlgebra.Simulation.Context
  (Side(..), Sided((:<)), atStart, balance, post, stage, (.+), (.@))
import ExchangeAlgebra.Simulation.Eval (Run(..), Setup(..))
import ExchangeAlgebra.Simulation.Model
  (ModelSig(..), Obs(..), Report(..), When(TermEnd), observeAgents, runModel)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
  (AccountBase, AccountKey, Good(..), Owner(..), SectorId(..))
import ExchangeAlgebra.Simulation.Types (mkTerm, unTerm)

data Factory

data Event = Produce
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (Binary, Hashable, NFData)

products, materials :: AccountKey
products  = (Products,     Good 1, Owner 1, Amount)
materials = (RawMaterials, Good 1, Owner 1, Amount)

instance ModelSig Factory where
  type EventT Factory = Event
  type KeyT   Factory = SectorId
  type BaseT  Factory = AccountBase
  stageOf _ Produce = stage $ post $
    2 .@ Not :< products .+
    2 .@ Hat :< materials

opening :: Setup Factory
opening = Setup
  { setupParams    = ()
  , setupAgents    = Map.singleton (SectorId 1) ()
  , setupShared    = ()
  , setupAccounts  = atStart [4 .@ Not :< materials]
  , setupContracts = atStart []
  }

main :: IO ()
main = do
  first <- either (fail . show) pure (mkTerm 1)
  lastTerm <- either (fail . show) pure (mkTerm 2)
  let run = Run (first, lastTerm) 42
      stock = observeAgents TermEnd "products" $ \_ _ book ->
        balance book products
  report <- either (fail . show) pure (runModel @Factory opening run stock)
  mapM_ (\row -> print (unTerm (obsTerm row), obsValue row)) (reportRows report)
```

`opening` で原材料の期首数量を設定し, `runModel` に実行期間と観測方法を渡します. `observeAgents` に指定した `TermEnd` は観測の時点で, 各期末に会計の仕訳帳から製品の残高を読み取ります. プロジェクトのルートで `stack build` を実行し, 保存したプログラムを `stack runghc` に渡すと, (期, 期末の製品残高) が 1 行ずつ出ます.

```text
(1,2.0)
(2,4.0)
```

# exchangealgebra 0.8.0.0 の API と性能

本体には `ExchangeAlgebra.Algebra.Stream` と `ExchangeAlgebra.Journal.Stream` を加えました. `sigma` と同じ入力と生成関数を渡し, 合計, 残高, 元の項のうち必要なものを 1 回の走査で取得できます.

`ExBaseClass` の `getAccountTitle` と `setAccountTitle` に既定の実装を加えました. `AccountTitles` 型のフィールドを直接 1 つ持つタプルや `Generic` なレコードでは, 空のインスタンス宣言で既定の実装を使えます. 勘定科目には, 費用科目の **棚卸資産廃棄損** (`LossOnAbandonmentOfInventories`) を `AccountTitles` と `JcciTitles` に追加しました. 取り込み時には「商品廃棄損」と「原材料廃棄損」も同じ科目に解決します.

項の順序が変わる操作もあります. `toList` は同じ基底かつ同じ `Hat` または `Not` の項を加えた順に返します. `map` も基底と `Hat` または `Not` の区別が変わらない項についてこの順序を保ちます. `vals` と `bases` はともに `toList` と同じ順序で返るので, そのまま `zip` して値と基底を対応づけられます.

処理時間は, 選択される項が多い元帳の振替, 決算仕訳を作る `closingEntries`, 仕訳帳の `norm` で短くなりました. 0.7.0.1 との比較で時間が増えた操作もあります. 変更履歴の計測では, 摘要が 32 種ある仕訳帳の `bar` は基底数と項数に応じて 1.1〜2.6 倍の時間がかかりました. 4 つの基底に分かれた 1,000 項または 10,000 項から `sigma` や `fromList` で代数を作る処理は約 1.3 倍でした. [0.8.0.0 の変更履歴](https://hackage.haskell.org/package/exchangealgebra-0.8.0.0/changelog)に他の変更と操作ごとの計測結果を載せています.

# 0.7 からの移行

行列による分析, CSV 出力, 取引ネットワーク, 最適化を使うコンポーネントには `exchangealgebra-simulation` を依存に加えます. `ExchangeAlgebra.Simulation.Analysis`, `ExchangeAlgebra.Simulation.Output`, `ExchangeAlgebra.Simulation.Network` 系, `ExchangeAlgebra.Simulation.Optimize` 系の既存の import 名はそのまま使えます. 削除した名前からは次のように移行します.

| 0.7 までのモジュール | 0.8 で使うモジュール |
| --- | --- |
| `ExchangeAlgebra.Simulate` と `Engine`, `Lite` | `ExchangeAlgebra.Simulation.Model` と `ExchangeAlgebra.Simulation.Eval` でモデルを書き直します. |
| `ExchangeAlgebra.Simulate` 配下の `Policy`, `Random`, `Spill` | 履歴の保持は `ExchangeAlgebra.Simulation.Ledger`, 名前付きの乱数は `ExchangeAlgebra.Simulation.Random`, 履歴の退避と復元は `ExchangeAlgebra.Simulation.Spill` を使います. |
| `ExchangeAlgebra.Simulate.Analysis` | `ExchangeAlgebra.Simulation.Analysis` |
| `ExchangeAlgebra.Simulate.Network` | `ExchangeAlgebra.Simulation.Network` |
| `ExchangeAlgebra.Optimize` とその `Annealing`, `GA` | import の接頭辞を `ExchangeAlgebra.Simulation.Optimize` に変えます. |
| `ExchangeAlgebra.Render.Simulation` | `ExchangeAlgebra.Simulation.Output` |
| `ExchangeAlgebra.Simulate.Visualize` | CSV を出力し, Python で描画します. ビルド設定から `visualize` フラグを外します. |

旧 `Spill` が書き出したファイルは, 書き出しに使った版で読みます. `writeFuncResults` と `writeFuncResultsWithContext` では, 期間の両端を組にして渡していた引数を, 時刻列の整形関数と, 出力順に並べた期のリストの 2 引数に置き換えます.

`toList` や `map` が返す同一基底・同一サイド内の逆順を補うために入れた `reverse` は外します. `vals` と `bases` を組み合わせる前に並べ替えていた箇所も見直し, 同一基底・同一サイドに複数の項がある CSV の期待行を更新します. [0.8 への移行ガイド](https://github.com/yakagika/ExchangeAlgebra/tree/v0.8.0.0#migrating-to-08)に import と CSV 出力の変更手順があります.

[利用者向けマニュアル](https://yakagika.github.io/ExchangeAlgebra/)は 2026-12-23 に英語版と日本語版を 0.8.0.0 の内容へ更新しました. シミュレーションはマニュアルの対象外です. 同日に `exchangealgebra-einvoice` 0.1.0.0 の Hackage メタデータを改訂し, 本体への依存範囲を `>=0.7 && <0.9` に広げました. 版とソースコードは同じままで, 本体の 0.8 と組み合わせられます.
