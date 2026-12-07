# 单位根与平稳性检验

## 示例数据

*Nelson and Plosser macroeconomic series*。

| 项目 | 设置 |
|---|---|
| 序列 | realgnp, unemploy |
| 时间变量 | year |

默认设置下应得：`realgnp` 的 ADF 水平值为 −0.138（p = .945），一阶差分为 −6.159（p < .001）；`unemploy` 的 ADF 为 −3.951（p = .002）。汇总表中 `realgnp` 为 I(1)，`unemploy` 为 I(0)。

## 检验

| 检验 | 原假设 | p 值 | 临界值 |
|---|---|---|---|
| 增广 Dickey-Fuller（ADF） | 有单位根 | MacKinnon | MacKinnon |
| DF-GLS（Elliott、Rothenberg、Stock） | 有单位根 | 无 | 响应面（含常数项）、已发表临界值表（含趋势） |
| Phillips-Perron Z(t) | 有单位根 | MacKinnon | MacKinnon |
| KPSS | 平稳 | 插值，限定在 .01–.10 | Kwiatkowski 等 (1992) |
| Zivot-Andrews | 有单位根且无结构突变 | 无 | Zivot 和 Andrews (1992) |

## 选项

- **确定性项**：无、常数项、常数项和趋势。DF-GLS、KPSS、Zivot-Andrews 必须含确定性项。含趋势时，一阶差分只含常数项检验。
- **同时检验一阶差分**：区分 I(1) 和 I(2) 需要它。
- **滞后阶数选择**（ADF、DF-GLS、Zivot-Andrews）：在共同样本上从 0 到最大阶数按 AIC 或 BIC 选择，或固定。最大阶数 0 表示 12(n/100)^0.25。
- **带宽**（PP、KPSS）：Bartlett 核。0 表示 PP 取 4(n/100)^(2/9)，KPSS 取 4(n/100)^0.25。
- **Zivot-Andrews 突变形式／截尾比例**：截距、趋势或两者突变；两端各排除的观测比例。

## 结果解读

所选检验在水平值上全部指向平稳时记为 I(0)；水平值全部指向单位根且差分全部指向平稳时记为 I(1)；否则提示检验结论不一致。Zivot-Andrews 不计入。序列较短时检验功效低，结构突变也可能表现得像单位根。
