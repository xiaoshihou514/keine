# 用 systemd 每天定时备课

keine 自己不定时，也不常驻。这里的两个文件让 systemd 的**用户实例**每天早上七点半运行一次 `just today`（即 `cabal run keine`）：先备课，等登录了桌面再用 Chromium 打开页面，读完点“下课”后退出。

| 文件 | 作用 |
| --- | --- |
| `keine.timer` | 定时器：什么时候运行 |
| `keine.service` | 服务：运行什么、在哪个目录、用什么环境 |

## 安装

前提：`just`、`cabal`、`ghc` 已装好，在仓库里跑过一次 `cabal build`，`keine.toml` 里的模型可用（`cabal run keine -- smoke`）。

```sh
mkdir -p ~/.config/systemd/user
cp systemd/keine.service systemd/keine.timer ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now keine.timer
```

装之前按自己的机器核对 `keine.service` 里的三处（见下一节）：仓库的位置、`PATH`、反代服务的名字。

## keine.service 逐项说明

| 配置 | 含义 | 什么时候要改 |
| --- | --- | --- |
| `Wants=`、`After=opencodex-proxy.service` | 备课要用本机 10100 端口的模型反代。`Wants` 让 systemd 顺带把它拉起来，`After` 保证先后顺序。反代没起来时 keine 照常启动，只是备课会失败 | 反代的服务名不同就改名；不用本机反代（例如直接用白泽内置的提供商）就删掉这两行 |
| `Type=simple` | 进程启动就算服务已启动。keine 备完课要等到“下课”才退出，可能运行几个小时，所以不能用 `oneshot`（那样 systemd 会一直认为它“正在启动”，还要另设启动时限） | 一般不改 |
| `WorkingDirectory=%h/Playground/github/agent-hs/keine` | 运行目录。`keine.toml`、模板、样式、数据目录都按当前目录找，必须是仓库根目录。`%h` 是家目录 | 仓库放在别处时改 |
| `Environment=PATH=…` | systemd 不读 shell 的配置文件，`PATH` 要自己给全：`just` 所在的 `~/.local/bin`，`cabal` 与 `ghc` 所在的 `~/.ghcup/bin`，以及 `systemd-run`、`chromium-browser` 所在的 `/usr/bin` | 这些命令装在别处时改。用 `which just cabal ghc systemd-run chromium-browser` 核对 |
| `ExecStart=%h/.local/bin/just today` | 要运行的命令，必须写绝对路径。`today` 是仓库 `justfile` 里的配方 | 想每天只备一课，可改成 `%h/.ghcup/bin/cabal run keine -- -n 1` |
| `RuntimeMaxSec=20h` | 最长运行 20 小时，到时由 systemd 结束。页面一直开着时 keine 不会自己退出；如果第二天七点半上一次还在运行，定时器这次触发会被跳过。20 小时保证它在下一次触发前结束 | 改了定时器的间隔时相应调整，要小于两次触发的间隔 |

服务里没有写 `WAYLAND_DISPLAY` 这类图形会话变量，这是有意的：keine 用 `systemd-run --user` 启动浏览器（`keine.toml` 的 `open_command`），浏览器拿到的是 systemd 用户实例的环境，登录 KDE 之后这些变量自然就在。keine 自己会等桌面会话起来再打开页面（`wait_for_desktop = true`），所以七点半时还没登录也没关系。

## keine.timer 逐项说明

| 配置 | 含义 | 什么时候要改 |
| --- | --- | --- |
| `OnCalendar=*-*-* 07:30:00` | 每天 7:30（本机时区）触发 | 换时间就改这里，例如工作日早八点写 `Mon..Fri 08:00`。写完用 `systemd-analyze calendar "Mon..Fri 08:00"` 检查下次触发时间 |
| `Persistent=true` | 到点时没开机，下次开机后补跑一次。补跑发生在用户实例启动时，这时通常还没登录桌面，课会先备好，登录后页面才打开 | 不想补跑就删掉 |
| `WantedBy=timers.target` | `enable` 之后，用户实例一启动就让定时器生效 | 不改 |

定时器没有写 `Unit=`，默认触发同名的 `keine.service`。

### 关机、注销时还跑不跑

用户实例默认在你第一次登录时启动、最后一个会话注销后停止。想让它在开机后、登录前就运行（这样课在登录前就备好了），需要打开驻留：

```sh
loginctl enable-linger $USER      # 查看：loginctl show-user $USER -p Linger
```

## 日常使用

```sh
systemctl --user list-timers keine.timer     # 下次什么时候运行、上次什么时候运行过
systemctl --user start keine.service         # 现在就手动跑一次
systemctl --user status keine.service        # 当前状态
journalctl --user -u keine -f                # 跟着看备课日志
journalctl --user -u keine --since today     # 今天这一次的日志
systemctl --user stop keine.service          # 中途停下
systemctl --user disable --now keine.timer   # 不再每天运行
```

改了这两个文件之后，要重新复制过去并执行 `systemctl --user daemon-reload` 才生效。

## 排查

| 现象 | 多半的原因 | 怎么查 |
| --- | --- | --- |
| 服务启动失败，日志里说找不到 `just`、`cabal` 或 `ghc` | `PATH` 没给全，或 `ExecStart` 的路径不对 | 对照 `which` 的结果改 `Environment=PATH=` |
| 日志里说找不到 `keine.toml`、`justfile` 或模板 | `WorkingDirectory` 不是仓库根目录 | 改路径 |
| 课没备成，日志里每一轮都是“模型出错” | 模型反代没起来，或配置里的模型不可用 | `systemctl --user status opencodex-proxy.service`，再跑 `cabal run keine -- smoke` |
| 课备好了，页面没有弹出来 | 还没登录桌面（日志里有“还没有登录桌面，等桌面会话起来再打开页面”），或 `open_command` 里的浏览器命令不对 | 登录后会自动打开；也可以手动运行 `cabal run keine -- --no-prepare` |
| 今天没有运行 | 上一次还没退出（页面一直开着），这次触发被跳过 | `systemctl --user status keine.service`；点“下课”或 `stop` 后再 `start` |
| 定时器没有触发 | 没有 `enable`，或用户实例没在运行 | `systemctl --user is-enabled keine.timer`、`loginctl show-user $USER -p Linger` |
