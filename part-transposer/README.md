# 分谱移调服务 (part-transposer)

城市交响管乐团谱务工具：输入按**音乐会音高**记写的总谱片段，按每件乐器的
移调关系输出演奏者实际要看的分谱。

用 Scala 3 实现，**零运行时第三方依赖**（HTTP 用 JDK 内置 `httpserver`，
JSON 为自带的小型解析/序列化器），测试用 MUnit。

## 为什么不能只按半音数平移

按半音平移会丢失「这个音在五线谱上属于哪个音级」的信息。同一个三半音，
**增二度**必须写成 D#，**小三度**必须写成 Eb——半音数相同，纸面写法不同。

本服务的移调单位是音乐意义上的**音程（度数 + 性质 + 方向）**：

1. 先按度数移动音名字母（C 上移二度 → D，无论升降）；
2. 再按音程的半音量反推目标字母上的变音值；
3. 因此增二度与小三度自然得到不同拼写，调内变化音的升降号也自动落在
   正确的字母上。

核心类型见 `Interval.scala`，关键不变量：**移调前后 MIDI 音高严格相等**。

## 拼写与等音调处理

- **重升 / 重降**：默认 `readable` 策略把 `C##` 改写为同音高的 `D`、`Dbb`
  改写为 `C`（`Spelling.respell`），音高与八度保持不变；需要严格自然音级
  结果时传 `"spelling": "diatonic"` 保留重升降。
- **调号等音优选**：严格移调若产生 7 个以上升降号的极端调（如 8 个升号的
  G# 大调），自动换成更好读的等音调（4 个降号的 Ab 大调）；6 对 6 打平时
  按管乐惯例取升号侧。调号的主音拼写与升降号数量始终一致。换调后每个音还会
  朝目标调号的字母体系重拼（`enharmonicRespell`），例如 Ab 大调里把 `C#`
  重拼为调号已覆盖的 `Db`，从而省掉临时升号；音高严格不变。
- **显式变音号**：调号已覆盖的音不输出记号（字段为 `null`）；需要抵消调号时
  输出还原号（`printedAccidental: 0`，符号字段为 `"natural"`），并区分
  `# / b / ## / bb`。

## 整句八度移动

每件乐器登记了**记谱音域**。移调后若乐句越界，**整句**按八度一起移动
（绝不只挪动越界的几个音，以保持乐句在五线谱上的音程形状），并在
`warnings` 里说明移动方向与八度数量；若乐句本身宽于乐器音域、任何单一
八度都装不下，会标记 `fullyInRange: false` 交人工处理。

## 输入格式

音名 token：`音名字母 + 可选变音号 + 科学八度号`

| token | 含义 |
| --- | --- |
| `C4` | 中央 C |
| `F#5` / `Gb3` | 升 F / 降 G |
| `C##6` / `Dbb4` | 重升 C / 重降 D |

请求体（`POST /transpose`）：

```json
{
  "key": { "tonic": "D", "mode": "major" },
  "events": [
    { "type": "note", "pitch": "D5",  "beats": 1 },
    { "type": "rest", "beats": 1 },
    { "type": "note", "pitch": "C#6", "beats": 0.5 }
  ],
  "instruments": ["clarinet-bb", "horn-f"],
  "spelling": "readable",
  "fitOctaves": true
}
```

- `key.mode`：`major` / `minor`；`tonic` 可带变音号（`F#`、`Gb`），无需八度。
- `events`：`note` 必填 `pitch`，`rest` 无 `pitch`；`beats` 为拍数。
- `instruments`：可省略，省略 = 对整个乐器目录逐个出分谱。
- `spelling`：`readable`（默认）/ `diatonic`。
- `fitOctaves`：默认 `true`，设 `false` 关闭整句八度适配。

响应中每个分谱含 `writtenKey`（含 `fifths` 升降号数）、`octaveShift`、
`fullyInRange`、`warnings` 与逐音的 `pitch` / `midi` /
`printedAccidental`（`null` 表示无需记号，0 = 还原号）。

## 运行

需要 JDK（在本机用 Homebrew `openjdk@21`）与 sbt。

```bash
export JAVA_HOME=/opt/homebrew/opt/openjdk@21
export PATH="$JAVA_HOME/bin:$PATH"

sbt test            # 42 个单元测试
sbt "run 8080"      # 启动 HTTP 服务，默认 8080
```

接口：

| 方法 | 路径 | 说明 |
| --- | --- | --- |
| GET | `/health` | 存活检查 |
| GET | `/instruments` | 乐器目录、移调音程、记谱音域 |
| POST | `/transpose` | 移调出分谱 |

快速演示：

```bash
curl -s http://localhost:8080/instruments
curl -s -X POST http://localhost:8080/transpose \
  -H "Content-Type: application/json" \
  --data-binary @examples/d-major-phrase.json
```

## 代码结构

```
src/main/scala/transposer/
  PitchName.scala     音名字母、变音值、MIDI 换算、token 解析
  Interval.scala      度数+性质的音程，自然音级移调核心
  KeySignature.scala  五度圈调号、等音调优选
  Spelling.scala      重升降改写、调号变音号推导
  Instrument.scala    乐器目录（移调关系 + 记谱音域）
  Music.scala         乐句事件、整句八度适配
  Transposer.scala    串联各模块的纯函数引擎
  Protocol.scala      JSON 协议与输入校验
  json/Json.scala     零依赖 JSON AST/解析/序列化
  http/PartServer.scala  JDK HttpServer 封装
  Main.scala          入口
```
