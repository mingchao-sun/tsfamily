# tsfamily：jamovi の計量時系列分析モジュール

系列の確認、単位根検定、時系列回帰、中断時系列分析、ベクトル自己回帰、共和分分析を行う jamovi モジュールです。推定は base R で実装しています。

| 分析（メニュー：時系列） | 内容 |
|---|---|
| 系列の確認 | 時間変数の確認、変換、Ljung-Box、ACF・PACF |
| 単位根検定 | ADF、DF-GLS、Phillips-Perron、KPSS、Zivot-Andrews |
| 時系列回帰 | 分布ラグ・ADL モデル、Newey-West 標準誤差、長期乗数、残差診断 |
| 中断時系列分析 | 水準と傾きの変化、対照系列、反事実プロット |
| ベクトル自己回帰（VAR） | ラグ選択、グレンジャー因果性、インパルス応答、分散分解 |
| 共和分 | Engle-Granger、Johansen と VECM、ARDL バウンズ検定 |

詳しい説明は [docs/ja/](docs/ja/README.md) にあります。英語版は [README.md](README.md) です。
