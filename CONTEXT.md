# designplot2026 —— 冻结的旧分叉（非正源）

> **⚠️ 本仓库不是排布系统的正源。**
> **排布正源是 `~/GitHub/book_plot/shared/designplot/`，那才是现在跑着的那个。**
> 本仓库是 2026-04 从 book_plot 抽出去的独立软件，此后 **book_plot 侧自己长出了更完整的实现，
> 并于 2026-11-29 把「田间种植」功能合并回 book_plot**。本仓库自那以后再无任何开发。
>
> **本文件的作用只有一个：让接手的人知道"这个目录是什么、为什么它没在动、不要误用"。**
> **排布相关的问题不要在这里找答案** → 看 `~/GitHub/book_plot/CONTEXT.md` 与
> skill `book-plot-plan-storage-slimming`。

---

## 一、它是什么（历史事实）

**田间试验种植规划（排布）系统**，曾作为独立软件运行：

- 把种植参数（地块尺寸、观察道、水沟、保护行、材料清单、种植顺序）算成**排布图**
- 落库到 `data/designplot.sqlite`
- Shiny 界面，端口 3939（book_plot 是 3681）

**代码**（`R/`，共 4,130 行）：

- `R/app_server.R`（1,947）—— 主逻辑
- `R/sqlite_persistence.R`（1,146）—— 落库层
- `R/core_design.R`（463）—— 排布引擎（`designPlot()`）
- `R/app_ui.R`（208）、`R/parsers.R`（303）、`R/constants.R`（63）

**入口**：`run.sh` → `run_lan.R`；`run_local.R`（本机模式）；`designplot.R` 是源码装载器。
**排布引擎签名**：`designPlot(blocks, y, bridges, ww, w, protected_columns, protected_blocks, water_columns, lane_columns, p_a, design_from_left, plant_from_left, subg)`

- `blocks` 横向块数，`y` 总列数，`bridges` 观察道位置，`protected_columns` 保护列（观察道不能种），`water_columns` 水沟列，`lane_columns` 观察道列，`p_a` 种植位起止，`subg` 分组大小。
- 关键辅助：`normalizeMirroredColumns()`（镜像列归一）、`fillProtection()`（填充保护行）、`markBlockedAreas()`、`applySerpentineNumbering()`（蛇形编号）、`plantByGroup()`、`fillUnplantedWithMaterial()`。

**库**：`data/designplot.sqlite`（约 70 MB，**已 `.gitignore`，不入库**），12 张表：

- `plan_runs` —— 每次排布的**参数与元信息**
- `plan_slots` —— 排布**明细**：每行一个种植位（`plan_id` + `seq_no` + 行列号 + 行长/总长/间隔宽）
- `plant_assignments` —— **材料 → 位置**对应（比 `plan_slots` 小 1~2 个数量级）
- `field_models` —— 地块参数模型（按 `field_name`）
- `experiments` / `experiment_records` / `experiment_plant_runs` —— 试验、试验记录、种植执行
- `db_meta` —— 元信息（`schema_version = 2`；**book_plot 侧已到 v8**）

**⚠️ 每个地块会建一张以地块名命名的表**：`<地块名>.plant`（种植位）、`<地块名>.sow`（播种原始数据）。
**⇒ 地块名可以是中文，表名带点号**（如 `常规地块1.plant`）。查这类表要用双引号包起来：``SELECT * FROM "常规地块1.plant"``。

---

## 二、为什么它不是正源（三条独立证据）

**判「哪份是活的」看三条：谁 `source()` 它 / 库里最新数据到哪天 / pm2 里有没有它。**
不要凭「独立仓库 + 自己的库 + 零文档」判断正式性 —— **孤儿副本往往长得更像正式项目。**

### ① 谁在加载它

- **book_plot 侧**：`app.R` 第 52-57 行 `source()` 了全部 6 个文件，界面里挂着
  「田间种植」入口（田间规划 / 种植试验 / 种植展示 / 播种列表 / 田间布局图 五个子 tab）。
- **本仓库**：无人加载。`pm2` 里只有 `book-plot` 与 `soy-cross-lan`，**没有 designplot2026**；
  端口 3939 / 3838 均无监听。

### ② 数据还在长吗

- **book_plot 侧**：`plan_runs` 从 2026-04-21 一直到 **2026-11-29**（365 个 plan）。
- **本仓库**：`plan_runs` **全部停在 2026-04-17**（41 个 plan），此后 **8 个月零新增**。

### ③ 代码量对得上

**5 个同名文件内容全不相同**（md5 逐一比对），且 book_plot 侧明显更大更新：

- `sqlite_persistence.R`：book_plot 2,151 行 vs 本仓库 1,146 行
- `app_server.R`：book_plot 2,669 行 vs 本仓库 1,947 行

**⇒ 本仓库是 book_plot 的旧快照，不是镜像。**

---

## 三、时间线

- **2026-04-11** —— 本仓库 `Initial commit`（独立软件建库），4 月密集开发（建地块 / 删地块）
- **2026-04-17** —— 本仓库最后一次排布数据写入
- **2026-04-21 起** —— book_plot 侧开始自己产生排布数据
- **2026-10-28** —— book_plot 的「田间种植」入口被注释掉（混在 `7fbf8b6` 里，提交信息是「加通用分析模块」）
- **2026-11-29** —— **用户要求恢复，三处改动后 5 个子 tab 全部回来**（`feat: 恢复「田间种植」入口`）
  ⇒ **这就是"合并"——方向是合并回 book_plot**

**⇒ 用户问「bookplot 和 designplot2026 有什么区别」「我记得当时合并了」时：合并确实发生过（2026-11-29），方向是合并回 book_plot。用上面三条证据回答。**

---

## 四、⚠️ 已知问题（本仓库特有）

### 4.1 排布方向标志 `design_from_left` 不可信

**同源问题 book_plot 侧已于 2026-11-28 查明**（原始记录见
`~/GitHub/book_plot/shared/designplot/sqlite_persistence.R` 的注释）：

- `design_from_left` 列历史值不可靠 —— 用 `plant_slots` 反推，**dfl=0 与 dfl=1 的排布实际都是"从右"**（序号 1 在右端）。
- 同一天（4/27 与 5/15）出现 0/1 混合 ⇒ **历史上有多条写入路径**。
- **⇒ 复算排布必须以 `actual_direction` 为准，不能信 `design_from_left`。**

**本仓库的现状**：`plan_runs` 有 `design_from_left` 与 `plant_from_left` 两列，
**当前全部 41 行都是 1**，且**没有 `actual_direction` 列**（v8 那次加列只发生在 book_plot 侧）。
**⇒ 本仓库的库不具备可靠的方向记录**，任何"这个排布是从左还是从右"的问题都不要在这里查。

### 4.2 读库有坑：`immutable=1` + `PRAGMA table_info` 会导致后续查询报 "no such table"

**实测（2026-12-10）**：

- `immutable=1` + 直接 `SELECT COUNT(*) FROM plan_slots` → ✅ 正常（295,760 行）
- `immutable=1` + **先** `PRAGMA table_info('plan_slots')` **再** SELECT → ❌ **no such table**
- `mode=ro`（两种顺序）→ ✅ 正常

**⇒ 要么直接查，要么用 `mode=ro`；用了 `immutable=1` 就别在同一连接里跑 `PRAGMA table_info`。**
**⇒ 库本身是健康的**（`integrity_check` = ok，12 张表全部可查）—— 遇到 "no such table" 先怀疑读法，不是库坏了。

### 4.3 `ecosystem.config.js` 路径是错的

- 文件里 `cwd: "/Users/m4/Documents/GitHub/designplot2026"`，**但 `~/Documents/GitHub` 不存在**（项目实际在 `~/GitHub/designplot2026`）。
- 该文件**未被 git 跟踪**；**全局 pm2 配置 `~/GitHub/.pm2-config/ecosystem.config.js` 里也没有本项目**。
- **⇒ 本项目从未部署到 pm2，只能手工启动**：`./run.sh`（端口 3939）/ `Rscript run_local.R`（端口 3838）/ `Rscript run_lan.R`（局域网）。

### 4.4 测试当前是失败的（既有状态，非本契约引入）

```bash
cd ~/GitHub/designplot2026
Rscript -e 'testthat::test_dir("tests/testthat")'
```

**当前基线（2026-12-10 实测）：`FAIL 5 | WARN 1 | SKIP 0 | PASS 178`。**

5 个失败**都是既有的测试脚手架问题，不是排布逻辑坏了**：

- **`test-delete-plant-field.R` 4 项**：该文件**没有 `source("designplot.R")`**（`test-designplot-core.R` 有），
  所以 `deletePlantTable` 函数根本不存在 → 报「没有"deletePlantTable"这个函数」。
  **⇒ 修测试脚手架，不是修产品代码。**
- **`test-designplot-core.R:301` 1 项**：「重构后默认参数结果与基准一致」—— 报
  **Objects equal but not identical**（值相等但对象标识/属性不一致）。
  **⇒ 排布结果本身没变，是快照比对方式太严。**

**⇒ 动手前先跑一遍拿自己的基线数字再对比；不要为了让测试通过去改 `tests/fixtures/baseline-default.rds`。**

---

## 五、Git 纪律

- 分支：`main`（唯一分支），与 `origin/main` 同步。最后提交 2026-04-19。
- **工作区有两处未提交改动，不是本契约产生的，不要动**：
  - `M R/app_ui.R` —— 2026-10-28 改的，把导航栏标题从「田间设计」改成「田间试验种植规划系统」（一行）。
  - `?? ecosystem.config.js` —— 2026-04-19 的文件，路径是错的（见 4.3）。
  - **⇒ 提交时只 `git add` 自己新增的文件**，不要顺带提交这两处。
- **写前 `git pull --ff-only`，写完 `git push`**。
- **`data/designplot.sqlite` 已在 `.gitignore`，不要提交库文件。**

---

## 六、Do NOT

- ❌ **不把本仓库当排布正源**。日常排布、种植、撤销栈、库瘦身都在 book_plot 侧。
- ❌ **不改本仓库的排布代码**。它是冻结的历史快照，改了对当前系统没有任何作用。
- ❌ **不拿本仓库的 `design_from_left` 当事实**（见 4.1）。
- ❌ **不写 `data/designplot.sqlite`**。
- ❌ **不提交 `ecosystem.config.js` 的错误路径**（见 4.3）。
- ❌ **不说"排布数据在这里"** —— book_plot 排过的历史**一点都不在这个库里**。

---

## 七、数据纪律

**库在动，数字会过期** —— 行数、表数、plan 数量**一律现查现用**。

```bash
sqlite3 -readonly ~/GitHub/designplot2026/data/designplot.sqlite \
  "SELECT COUNT(*) FROM plan_runs;"
```

**⇒ 记事实时带查询日期与读法**（读法不同结果可能不同，见 4.2）。

---

## 八、相关契约与文档

- **排布正源（本仓库不是）**：`~/GitHub/book_plot/CONTEXT.md` + `~/GitHub/book_plot/shared/designplot/`
- **排布总纲 skill**：`book-plot-plan-storage-slimming`（含正源判定、库膨胀瘦身、种植撤销栈、"从左/从右"三层验证法）
- **方向问题的原始记录**：`~/GitHub/book_plot/shared/designplot/sqlite_persistence.R` 注释（2026-11-28 核查）
- **田间试验技术规范**：`~/GitHub/Obsidian/02wiki/03-工具方法/大豆育种试验技术指南.md`
