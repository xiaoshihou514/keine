# keine（上白泽慧音）

上白泽慧音是人间之里寺子屋的老师。这个程序每次运行为你备几课，课的方向从百科全书的十大部类里挑，难度按维果茨基的“最近发展区”定：比你独立能读懂的略难，又不超出借助锚点与旁批能读懂的范围。你读完后留下的反馈（难不难、喜不喜欢、想不想深入）会改变下一次的课。

它不是常驻服务：启动一次，备一次课，打开一个页面；页面关掉或点了“下课”就退出。什么时候运行由外部的调度决定。

它是[白泽](https://github.com/xiaoshihou514/baize)（模型接入）与[陆吾](https://github.com/xiaoshihou514/luwu)（智能体循环）的第二个使用者，结构上参考了同目录下的 aya。

## 一次运行的流程

1. **排课**（不经过模型，`src/Keine/Planner.hs`）：按学习者模型决定今天学哪几个方向、从什么角度、多难，并写下理由。
2. **备课**（每课一个陆吾智能体，`src/Keine/Curate.hs`）：在指定的分支与视角里选一个具体题目，用维基百科（多语种）与必应新闻检索、细读材料，写成一课，用 `submit_lesson` 交卷。交卷时检查结构、篇幅、中文比例、空话套话、标题是否与旧课重复；参考资料必须出自本次检索结果或读过的网页。没通过的退回重写，主模型没交卷时换备用模型。
3. **上课**（网页，`src/Keine/Web.hs`）：备完后打开页面。读正文与旁批，留下反馈，向慧音追问（`src/Keine/Mentor.hs`，必要时先检索再答）。
4. **复习**：每课附两到四张卡片，按莱特纳盒子排期。
5. **下课**：点页眉的“下课”，或者关掉页面 `idle_minutes` 分钟后，程序退出。页面开着时每分钟报到一次；还有答疑或备课在进行时会等它们做完。

## 最近发展区怎样落到程序里

维果茨基区分两种水平：学习者**独立**能解决问题的水平（实际发展水平），以及**在更有经验的人指导下**能解决问题的水平（潜在发展水平）。两者之间是最近发展区，教学应当落在这里。

程序在每个分支上记两个数（难度刻度 1 到 10）：

| 证据 | 说明 | 怎样移动估计 |
| --- | --- | --- |
| 反馈“太容易” | 不用帮助也懂 | 抬高独立水平与潜在水平 |
| 反馈“正好” | 有挑战，但读得懂 | 独立水平升到课程难度附近（学会了），潜在水平再往上推 |
| 反馈“吃力” | 靠旁批和锚点才跟上 | 这一课在区间上沿：压低独立水平、抬高潜在水平 |
| 反馈“太难” | 有了帮助也没懂 | 压低两个水平 |

估计只在与证据矛盾时移动，移动幅度由 `rate` 决定；分支、部类、总体三层同时更新（幅度递减）。没有记录的分支借用部类的估计，所以在「财政与税收」上的进步也会让「政治制度与政党」的起点更高。

课程的目标难度是 `独立水平 + stretch × (潜在水平 − 独立水平)`。持续的“正好”会让难度稳步上升，这是测试里的一条（`test/Main.hs`）。

课里的支架也按这个理论设计（`prompts/教学法.md`）：从已知出发的**锚点**、写在页边的**旁批**、读正文前的**先猜一猜**（文末揭晓）。正文在关键处先抛出问题再作答，最后把思路迁移到别的情境；读着冒出的问题可以直接问慧音。

## 方向与兴趣

方向按《不列颠百科全书》“知识纲要”的十大部类分（物质与能量、地球、地球上的生命、人类生命、人类社会、艺术、技术、宗教、人类历史、知识的分支），共 66 个分支，写在 `taxonomy.toml` 里，可以增改。另有六种**视角**：史实考据、机制原理、时事解读、人物轶事、比较争鸣、谜题悖论。

兴趣用贝塔分布记录，分支的先验取所属部类的均值，所以对一个分支的好恶会部分传到同部类的其他分支；证据按半衰期（默认 30 天）衰减，兴趣可以转移。一天的课按角色排：

- **深入**：你点过“想深入”的课，接着往下讲，难度至少高半级（一天不超过一半）；
- **拓展**：汤普森抽样，兴趣越明确越常被抽到，不确定的方向也有机会；
- **探索**：去你上得最少的部类，难度比平时稍低。

冷启动时所有兴趣都是均匀先验，课表在各部类间均匀随机，不预设任何偏好。

## 用法

需要 GHC 9.14.2（或 9.12.4）与 cabal 3.18。白泽和陆吾的 0.2.1 从 GitHub 引入；`v0.2.1` 标签之后的改进还没有打新标签，`cabal.project` 按两个库 README 的做法锁定到具体提交。

```sh
cabal build
cabal run keine                          # 备 lessons_per_day 课，然后用 Chromium 打开页面；下课后退出
cabal run keine -- -n 1                  # 这次只备一课
cabal run keine -- --no-prepare          # 不备课，只打开页面（看旧课、补反馈、复习）
cabal run keine -- --no-open             # 不打开浏览器，只打印网址
cabal run keine -- plan                  # 只排课、不备课：看看会学什么、为什么
cabal run keine -- smoke                 # 用一次工具调用检查模型接入
cabal run keine -- learner               # 打印学习者模型
cabal test
```

一课一般要一分半到十分钟，几课同时备。页面上还可以“再加一课”，或者“点一课”：写下想弄明白的题目，选好分支与视角，慧音按你在这个方向上的水平来讲。

### 交给外部调度

程序本身不定时。每天早上七点半用 systemd 的用户定时器运行 `just today`（即 `cabal run keine`）：

```ini
# ~/.config/systemd/user/keine.service
[Unit]
Description=上白泽慧音：备今天的课并打开页面
Wants=opencodex-proxy.service
After=opencodex-proxy.service

[Service]
# 备完课会等到点了“下课”或页面关掉 15 分钟才退出，所以不用 oneshot
Type=simple
WorkingDirectory=%h/Playground/github/agent-hs/keine
# systemd 不读 shell 的配置，要自己给出 just、cabal/ghc、xdg-open 所在的目录
Environment=PATH=%h/.local/bin:%h/.ghcup/bin:/usr/local/bin:/usr/bin:/bin
ExecStart=%h/.local/bin/just today
# 页面一直开着时进程不退出；最多跑 20 小时，免得第二天触发时上一次还没结束、这次被跳过
RuntimeMaxSec=20h

# ~/.config/systemd/user/keine.timer
[Unit]
Description=每天早上七点半备课

[Timer]
OnCalendar=*-*-* 07:30:00
Persistent=true

[Install]
WantedBy=timers.target
```

```sh
systemctl --user daemon-reload
systemctl --user enable --now keine.timer
systemctl --user list-timers keine.timer      # 看下次什么时候运行
systemctl --user start keine.service          # 现在就手动跑一次
journalctl --user -u keine -f                 # 看备课日志
```

七点半时还没登录桌面也不要紧（开着机但没登录，或者开机后由 `Persistent=true` 补跑）：课照样先备好，程序一直等到 KDE 登录（systemd 的 `graphical-session.target` 激活、用户实例里有了 `WAYLAND_DISPLAY`），再用 Chromium 打开页面。等待期间不算空闲，空闲从页面打开时才开始计时。这由配置里的两项决定：

```toml
open_command = "systemd-run --user --collect --quiet chromium-browser --new-window"
wait_for_desktop = true
```

浏览器经 `systemd-run --user` 启动，放在单独的单元里，有两个好处：它用的是 systemd 用户实例的环境，登录后自然带着图形会话变量；keine 下课退出、服务停止时，systemd 只清理 keine 服务里的进程，不会把浏览器一起关掉。

## 网页

页面由 `templates/` 里的 Mustache 模板生成（[stache](https://hackage.haskell.org/package/stache)），每次请求时重新读入，改模板只需刷新；样式在 `static/keine.css`。所有表单都用 POST 提交后重定向，不依赖脚本；`static/keine.js` 只做两件事：页面开着时每分钟报到一次，以及在答疑、备课进行时定时刷新（正在输入时不刷新）。

| 页面 | 内容 |
| --- | --- |
| 今日 | 今天的课表，每课附理由与最近发展区标尺；备课进度；再加一课、点一课 |
| 一课 | 正文与旁批、关键概念、反馈、问慧音、延伸方向与参考资料 |
| 复习 | 今天到期的卡片，一次一张 |
| 认知地图 | 每个分支的最近发展区与兴趣，以及视角偏好 |
| 往日 | 全部课程 |

## 数据

全部在 `data/`（不进 git）：

- `lessons/<日期-序号>.json`：每课一个文件，写好后不再改动，含排课时的计划与估计；
- `events.jsonl`：全部反馈，一行一条，只追加。种类有 `feedback`（同一课以最后一次为准）、`asked`、`replied`、`review`；
- `keine.log`：运行日志。

学习者模型不保存，每次由课程与记录推导（`src/Keine/Learner.hs`），改了参数或算法后，历史反馈会按新算法重新计算。

## 配置

`keine.toml`（键用下划线风格，写错或多余的键直接报错）：

| 键 | 含义 |
| --- | --- |
| `data_dir`、`templates_dir`、`static_dir`、`taxonomy_file`、`pedagogy_file` | 各类文件的位置 |
| `listen_host`、`listen_port` | 网页地址，默认只监听本机；端口被占用时改用空闲端口，写 0 则每次都用空闲端口 |
| `lessons_per_day` | 每次启动备几课 |
| `open_command` | 打开网页的命令，网址作为最后一个参数；写空字符串只打印网址。默认经 `systemd-run --user` 启动 Chromium |
| `wait_for_desktop` | 打开网页前先等桌面会话起来（`graphical-session.target`）；没有 systemd 时不等 |
| `idle_minutes` | 页面关掉这么多分钟后退出 |
| `[llm]` | 主模型与备用模型（“提供商:模型”）、思考强度、输出上限、超时、重试，以及 OpenAI 兼容的反代 `[[llm.proxies]]`。白泽的内置提供商都可以直接用，密钥按白泽的规则从环境变量读取 |
| `[lesson]` | 正文字数范围、检索与细读的次数上限、维基百科语种、新闻地区、轮数与时限、并发数 |
| `[mentor]` | 答疑的模型、思考强度、轮数、时限、检索次数 |
| `[learner]` | 初始的两个水平、`stretch`、`rate`、兴趣半衰期 |
