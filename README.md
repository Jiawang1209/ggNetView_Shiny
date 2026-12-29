
<!-- README.md and README.html are generated from README.Rmd. Edit this source file. -->

# ggNetView Shiny <img src="inst/app/www/ggnetview-logo-192.png" align="right" width="142" alt="ggNetView logo" />

**ggNetView Shiny** 是 [ggNetView](https://github.com/Jiawang1209/ggNetView) **v0.5.0** 的中文网络分析工作台。从丰度矩阵、边表或已有网络出发，检查模块和关键节点，比较不同样本组，再导出图形、统计表和可复算的 R 代码。

[快速启动](#快速启动) · [选择布局](#选择布局) · [绘图参数](#绘图参数) · [网络稳定性](#网络稳定性) · [网络比较](#网络比较) · [工作台指南](WORKBENCH.md) · [ggNetView 手册](https://jiawang1209.github.io/ggNetView-manual/) · [引用](#引用)

<figure>
<img src="man/figures/README-workbench.png" alt="交互工作台可切换布局、搜索节点和高亮模块" />
<figcaption aria-hidden="true">交互工作台可切换布局、搜索节点和高亮模块</figcaption>
</figure>

## 快速启动

已安装 ggNetView 0.5.0 和 Shiny 依赖时，在项目根目录运行下面一行。macOS 也可以双击 [run_app.command](run_app.command)。

``` r
shiny::runApp("inst/app", host = "127.0.0.1", launch.browser = TRUE)
```

| 想做什么 | 从哪里开始 |
|----|----|
| 看一个模块和其他模块如何连接 | [选择布局](#选择布局) → 选「中心模块环」→ 点模块高亮整组 |
| 查看高度数节点集中在哪里 | [绘图参数](#绘图参数) → 固定坐标 → 按度数绘制密度图 |
| 从数据构网 | [核对表格格式](WORKBENCH.md#输入表格) →「数据管理」→「网络构建」 |
| 检查边和节点排名是否稳定 | [网络稳定性](#网络稳定性) → 重采样或扫描相关阈值 |
| 判断连边、模块或节点角色是否变化 | [网络比较](#网络比较) → 选已有网络或特征矩阵 |
| 导出可复算的结果 | [结果导出](WORKBENCH.md#导出复现与恢复) → Word、完整结果 RDS 或含 `analysis.R` 与输入的 ZIP |

<details>

<summary>

首次使用时安装依赖
</summary>

使用 R 4.2 或更高版本。以下命令假定独立的 ggNetView 0.5.0 源码与工作台放在相邻目录。编译源码需要 C++ 工具链。已安装对应版本可跳过第二步。

``` r
packages <- c("shiny", "bslib", "DT", "shinycssloaders", "ggplot2", "igraph",
              "jsonlite", "tidygraph", "patchwork", "psych", "scales", "remotes")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing)) install.packages(missing)

src <- normalizePath("../ggNetView", mustWork = TRUE)
stopifnot(read.dcf(file.path(src, "DESCRIPTION"))[1, "Version"] == "0.5.0")
remotes::install_local(src, upgrade = "never", dependencies = NA)
```

首次安装后重启 R。工作台开发仓库根目录保留历史包源码，请勿从这里安装同名包。[独立库、可选分析包及导出依赖](WORKBENCH.md#启动)

</details>

## 选择布局

同一张微生物共现网络有 **262 个节点、701 条边**。前三幅图保留相同的模块配色。第四幅直接沿用第三幅的节点坐标，按度数加权。[演示数据生成脚本](tools/build_workbench_demo.R)

<img src="man/figures/README-layouts-1.png" alt="中心模块环、分组分列、核心–边缘及同坐标的度数加权密度" width="100%" style="display: block; margin: auto;" />

| 观察目标 | 工作台选项 | 对应的 R 参数 |
|----|----|----|
| 把指定模块放在中间，查看它与周围模块的连接 | 中心模块环 → 中心分组 | `circular_modules_centered` · `center_module` |
| 每个组排一列，按节点属性从上到下排序 | 分组分列 → 列内排序字段 | `multipartite_linear` · `node_order` |
| 让评分高的节点靠近圆心 | 核心–边缘 → 核心评分字段 | `core_periphery` · `core_by` |
| 看节点数量或权重在图中的集中位置 | 密度图 → 节点权重、带宽、每轴网格数 | `ggnetview_density()` · `weight` · `bandwidth` · `grid_size` |

首页可直接切换 **15 种布局**。点「编辑绘图」进入「网络绘图」，可搜索全部 **68 种布局**。[布局图册](man/figures/README-atlas.png) 按布局各列一次。选择缩略图就能逐步比较吸引、收缩、抖动和避让，再把参数套用到自己的网络。ForceAtlas2 等 6 种布局另有 1,951 个节点的大网络示例。

## 绘图参数

**1. 选择网络和布局。** 先点「预览」检查图形，满意后点「绘制并保存到工作区」。在「模块、轮廓与标签」下，可将模块名放在分组上方、按节点属性映射字号，或隐藏重叠文字。ForceAtlas2 的「示例参数」可直接复现包首页的力导向设置。

<figure>
<img src="man/figures/README-editor.png" alt="绘图页随所选布局切换参数，支持预览、保存与图形下载" />
<figcaption aria-hidden="true">绘图页随所选布局切换参数，支持预览、保存与图形下载</figcaption>
</figure>

**2. 沿用坐标绘制密度图。** 展开「共用节点坐标」，点「固定当前预览坐标」，切换到「密度图」，将权重设为 `Degree`。也可导入包含 `name`、`x`、`y` 的 CSV。颜色按每张图各自的峰值归一化，跨图对照时需留意带宽、权重与布局的影响。

**3. 在 R 中复现。** 展开「复现代码与参数」下载源网络、脚本、坐标或密度网格。下面用演示网络复现一对共用坐标的图。

``` r
source("tools/workbench_backend.R")
invisible(workbench_backend())
graph <- readRDS("inst/extdata/workbench_demo.rds")$graph
network <- ggNetView::ggNetView(
  graph, layout = "core_periphery", core_by = "Degree",
  layout_module = "order", return_layout = TRUE
)
heat <- ggNetView::ggnetview_density(
  network, weight = "Degree", grid_size = 256, return_layout = TRUE
)
```

``` r
patchwork::wrap_plots(network$plot, heat$plot)
write.csv(heat$density_data, "density-grid.csv", row.names = FALSE)
ggplot2::ggsave("network.pdf", network$plot, width = 9, height = 7, bg = "white")
```

## 网络稳定性

进入「网络稳定性」，点击「载入 NatureWater 示例」。工作台按样本总量计算相对丰度，保留平均相对丰度最高的 100 个 ASV。两种方法共用一张矩阵，便于区分样本变化和阈值变化的影响。

| 想了解什么 | 操作 | 示例结果 |
|----|----|----|
| 样本减少后还能找回哪些边 | 选择「重采样稳定性」，无放回抽取 80% 的样本，重复 100 次 | 每次抽取 948 个样本。原网络 309 条边中，258 条在至少 90% 的有效重采样中再次出现。 |
| 提高相关阈值会去掉多少边 | 选择「阈值敏感性」，从 0.25 到 0.50 每隔 0.05 扫描一次 | 连边数从 909 降到 39，非孤立节点从 100 减到 43。 |

<figure>
<img src="man/figures/README-stability.png" alt="网络稳定性页面按全样本相关系数展示边在重采样中的入选频率" />
<figcaption aria-hidden="true">网络稳定性页面按全样本相关系数展示边在重采样中的入选频率</figcaption>
</figure>

以上结果使用 WGCNA、Spearman 相关和 BH 校正，P 值阈值为 0.05，随机种子为 1115。重采样时固定 \|r\| 下限为 0.35。运行后可切换节点排名、节点数、模块数和连通分量，无需重新抽样。要检查 24 项拓扑指标的波动，运行前勾选对应选项。

## 网络比较

进入「网络比较」，先选数据来源，再点「载入比较示例」。已有网络用于描述结构变化，矩阵和分组表用于检验样本组差异。

| 数据来源 | 示例与操作 |
|----|----|
| 已有网络 | 从相同的 40 个候选 ASV 分别构建 WT、KO 和 OE 网络。可绘制多网络连线图，比较节点与边重叠、连边重排、模块保留和节点角色转换。可指定任意一个网络为参照。 |
| 特征矩阵 | 载入 WT 和 KO 各 6 个样本、20 个 ASV 与分组表。可按组构网，或比较 190 对特征的相关性差异和两组网络的拓扑差异。自己的数据可提供多个组、指定比较对和置换区组。 |

<figure>
<img src="man/figures/README-compare.png" alt="网络比较页用三组网络展示保留、新增和丢失的连边" />
<figcaption aria-hidden="true">网络比较页用三组网络展示保留、新增和丢失的连边</figcaption>
</figure>

例如，从 WT 到 KO，有 11 条边保留、81 条新增、87 条丢失。边的变化可能来自筛选阈值或节点集合的改变。要判断组间相关性差异是否显著，请用原始样本进行差异检验。

要评估失去某类节点的影响，在「扰动分析」选择「逐组移除」。[查看数据准备、比较顺序和结果说明](WORKBENCH.md#比较稳定性和扰动分析)

单图可导出 PNG、PDF 和 SVG。要从原始表格重跑整个流程，下载「结果导出」中的「R 代码与输入 ZIP」，完整解压后在该目录运行 `Rscript --vanilla analysis.R`。分享前请核对输入数据。

## 引用

Liu, Y., & Wang, C. (2026). ggNetView: An R package for reproducible biological network analysis and visualization. *Methods in Ecology and Evolution*, 17, 3405–3417. <https://doi.org/10.1111/2041-210x.70446>

使用 `citation("ggNetView")` 获取参考文献及 BibTeX。[包源码与更多示例](https://github.com/Jiawang1209/ggNetView) · [软件存档](https://doi.org/10.5281/zenodo.20175075) · [测试和打包](WORKBENCH.md#验证)
