# 复现包：数据、代码与样本流程

配套：`01-正文/22-manuscript-JBEE-revised.md` 的 Data availability 声明（`Tables 2–7, Table A1, Figures 1–2`）。

> **状态**：代码按论文描述写就，但**未在作者真实导出数据上执行过**。
> 先用 `R/99_simulate.R` 生成一份结构相同的模拟导出，跑通 `run_all.R`，再换成真实数据。

---

## 1. 目录

```
06-数据与代码/
  README.md            本文件
  codebook.csv         变量说明模板（填空后随数据一起上传）
  rename_map.csv       导出文件中文列名 → 代码变量名
  R/
    00_setup.R         依赖、路径、工具函数
    01_clean.R         剔除规则、样本流程（Table A1）、生成分析数据
    02_tables.R        Table 2–7 与 LPM 列、SMD 列
    03_robustness.R    五项稳健性 + 四项未跑的分析
    99_simulate.R      生成模拟导出（冒烟测试）
  run_all.R            一键运行
  data/                放匿名化导出（本项目承诺公开可复现，见 Data availability）
  output/              运行结果（csv）
```

## 2. 怎么跑

```bash
cd 06-数据与代码
Rscript run_all.R --simulate        # 先用模拟数据跑通
# 把 Credamo 导出另存为 data/cbm_export.csv，按 rename_map.csv 改列名
Rscript run_all.R                   # 再用真实数据
```

依赖：`sandwich`、`lmtest`、`quantreg`（`install.packages(c("sandwich","lmtest","quantreg"))`）。

**推荐的顺序**：`99_simulate.R` → `01_clean.R` → `02_tables.R` → `03_robustness.R`。
每步输出到 `output/`，文件名与论文表号对应（`table2.csv` 等）。

## 3. 与论文的对应关系

| 论文位置 | 代码 | 输出 |
|---|---|---|
| Table A1 样本流程 | `01_clean.R` | `output/tableA1.csv` |
| Table 2 平衡（含 SMD） | `02_tables.R` §2 | `output/table2.csv` |
| Table 3 主回归（3 列） | `02_tables.R` §3 | `output/table3.csv` |
| Table 4 Panel A/B/C | `02_tables.R` §4 | `output/table4abc.csv` |
| Table 5 信念 | `02_tables.R` §5 | `output/table5.csv` |
| Table 6 分位数 | `02_tables.R` §6 | `output/table6.csv` |
| Table 7 归因 | `02_tables.R` §7 | `output/table7.csv` |
| Figure 1 | `05-脚本/figure1*.py` 或 `03_robustness.R` 末尾导出 | — |
| Figure 2 分位图 | `05-脚本/make_figure2.py` 变体 | — |

## 4. 数据脱敏清单（公开仓库上传前逐项确认）

- [ ] 删除 Credamo 受访者 ID、IP、微信昵称、手机号
- [ ] 开始时间精确到日（保留时分会削弱匿名性）
- [ ] 开放题如有地名、单位名，删除或替换
- [ ] `rename_map.csv` 与实际列名一致，且不含个人信息字段
- [ ] `codebook.csv` 每个变量写明取值范围与缺失编码

## 5. 上传到 GitHub（再拿一个 Zenodo DOI）

期刊要的是**可长期引用的链接**，裸 GitHub URL 不算。标准做法是 GitHub + Zenodo：

```bash
cd 06-数据与代码
git init && git add . && git commit -m "replication package v1.0"
git branch -M main
git remote add origin https://github.com/<你的用户名>/<仓库名>.git
git push -u origin main
```

1. 在 GitHub 仓库页点 **Create a release**（版本号填 v1.0.0）。
2. 打开 <https://zenodo.org/account/settings/github/>，用 GitHub 登录，把该仓库的开关拨到 ON。
3. 回到 GitHub 重新发布一次 release（或编辑已有 release），Zenodo 会给一个 **DOI**。
4. 在仓库根目录 `CITATION.cff` 里填上 DOI 与仓库地址，并在 README 顶部加一个 DOI 徽章。
5. 把 DOI 发我，我替换正文里的 `[[repository DOI or URL]]` 与 `[[OSF URL]]`。

**两个提醒**

- **匿名评审**：如果期刊要求双盲，公开的 GitHub 用户名会暴露身份。此时先用 <https://anonymous.4open.science>（免费、匿名）或把仓库设为私有、等录用后再公开。
- **数据脱敏**：公开前照第 4 节清单过一遍，特别是 Credamo 的受访者 ID、IP、昵称、手机号；开始时间保留到日即可。

## 6. 已知的坑

1. **剔除规则 (v)** 用「总完成时长 < 139 秒 = 预调查中位数 417 秒的三分之一」。若预调查中位数改过，阈值要同步。
2. **「前 500 份」**按 `start_time` 排序；导出文件里若有多批，先按批次去重再排序。
3. **Q11 并列**：唯一最高项与并列项的定义写死在 `02_tables.R` §7，改规则会改 Table 7 的分组人数（112 / 126）。
4. **HC2 与聚类标准误**混用：Table 3 用 HC2，Table 4 Panel B 用按受访者聚类的 CR1（`vcovCL` + `G-1` 自由度）。
