# 単位根検定と定常性検定

## サンプルデータ

*Nelson and Plosser macroeconomic series*。

| 項目 | 設定 |
|---|---|
| 系列 | realgnp, unemploy |
| 時間変数 | year |

既定の設定で期待される結果：`realgnp` の ADF は水準で −0.138（p = .945）、1 階差で −6.159（p < .001）。`unemploy` の ADF は −3.951（p = .002）。要約は `realgnp` が I(1)、`unemploy` が I(0) です。

## 検定

| 検定 | 帰無仮説 | p 値 | 臨界値 |
|---|---|---|---|
| 拡張 Dickey-Fuller（ADF） | 単位根あり | MacKinnon | MacKinnon |
| DF-GLS（Elliott, Rothenberg, Stock） | 単位根あり | なし | 応答曲面（定数項）、公表値の表（トレンド） |
| Phillips-Perron Z(t) | 単位根あり | MacKinnon | MacKinnon |
| KPSS | 定常 | 補間値（.01～.10 の範囲） | Kwiatkowski ら (1992) |
| Zivot-Andrews | 構造変化のない単位根 | なし | Zivot and Andrews (1992) |

## オプション

- **確定項**：なし、定数項、定数項とトレンド。DF-GLS、KPSS、Zivot-Andrews は確定項が必要です。トレンドを含める場合、1 階差は定数項のみで検定します。
- **1 階差も検定する**：I(1) と I(2) を区別するために必要です。
- **ラグ選択**（ADF、DF-GLS、Zivot-Andrews）：共通の標本で 0 から最大ラグまで AIC か BIC で選ぶか、固定します。最大ラグ 0 は 12(n/100)^0.25 です。
- **バンド幅**（PP、KPSS）：Bartlett カーネル。0 の場合は PP が 4(n/100)^(2/9)、KPSS が 4(n/100)^0.25 です。
- **Zivot-Andrews の変化点／端の除外割合**：切片、トレンド、両方の変化。両端で候補から除く観測の割合です。

## 結果の読み方

選んだ検定がすべて水準で定常を示せば I(0)、すべて水準で単位根、階差で定常を示せば I(1)、それ以外は検定結果が一致しないと表示します。Zivot-Andrews は数えません。短い系列では検出力が低く、構造変化があると単位根のように見えることがあります。
