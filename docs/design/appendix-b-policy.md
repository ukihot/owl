# 付録B 既定会計方針 `owl-jp-ifrs-oriented@1`

| 項目 | 内容 |
| --- | --- |
| 参照基準 | Full IFRS（DEC-012）。準拠の主張：なし |
| 処理区分ごとの参照 | 認識・測定一般：概念フレームワーク／表示：IAS 1／方針・見積り・誤謬：IAS 8／有形固定資産・減価償却・処分：IAS 16／収益（単純な引渡し時点の認識に限る）：IFRS 15 |
| 機能通貨 | JPY（最小単位 1 円） |
| 会計処理の基礎 | 発生主義（DEC-011） |
| 測定基礎 | 取得原価（DEC-011）。公正価値等による測定は手動判断 |
| 端数処理 | 円未満切捨て（`Down`） |
| 資産計上の重要性基準 | 100,000 円。これ以上の資源取得は `CapitalizePPE` を検討対象として提示する（判断は利用者） |
| 減価償却 | 定額法、使用可能日の属する月から月割、残存価額 0 を既定値とする（DEC-013） |
| 証憑要求 | 確定した手動記録の事実、期首残高、手動仕訳 |
| 判断規則 | なし（利用者が版を改訂して追加する。P1） |
| 対応する処理区分 | Expense, CapitalizePPE, RecognizePayable, RecognizeReceivable, RecognizeRevenue, SettleOpenItem, TransferFunds, OwnerEquity, Borrow, Repay, NoEntry, Depreciate, Dispose |
| 未対応（手動判断・制約表示） | 減損、再評価、構成部分別償却、定額法以外の償却、リース、外貨換算、棚卸資産評価、複雑な収益認識、引当金、税効果、公正価値測定 |
