#!/usr/bin/env bash
# 分谱移调服务一键演示。先启动服务： sbt "run 8080"
set -euo pipefail

PORT="${PORT:-8080}"
BASE="http://localhost:${PORT}"
HERE="$(cd "$(dirname "$0")" && pwd)"

pp() { python3 -c "import json,sys; print(json.dumps(json.load(sys.stdin), ensure_ascii=False, indent=2))"; }

echo "############ 1. 健康检查 ############"
curl -s "${BASE}/health"; echo

echo; echo "############ 2. 乐器目录（节选） ############"
curl -s "${BASE}/instruments" | python3 -c "
import json,sys
for i in json.load(sys.stdin)[:6]:
    print(f\"  {i['id']:18s} {i['name']:28s} 移调 {i['transposition']:8s} 音域 {i['writtenRange']}\")
"

echo; echo "############ 3. D 大调片段 -> 五件乐器分谱 ############"
curl -s -X POST "${BASE}/transpose" -H "Content-Type: application/json" \
  --data-binary @"${HERE}/d-major-phrase.json" | python3 -c "
import json,sys
d=json.load(sys.stdin)
print('音乐会调:', d['concertKey']['name'])
for p in d['parts']:
    notes=' '.join(e.get('pitch','休') for e in p['events'])
    print(f\"  {p['instrumentName']:22s} 调号 {p['writtenKey']['name']:9s} 八度偏移 {p['octaveShift']:+d}  -> {notes}\")
    for w in p['warnings']: print('      ⚠ ' + w)
"

echo; echo "############ 4. 重升号：默认换成更好读的等音调 ############"
curl -s -X POST "${BASE}/transpose" -H "Content-Type: application/json" \
  --data-binary @"${HERE}/double-sharp.json" | python3 -c "
import json,sys
p=json.load(sys.stdin)['parts'][0]
print('  写出调号:', p['writtenKey']['name'], f\"({p['writtenKey']['symbolCount']} 个记号)\")
for e in p['events']:
    sym=e.get('printedAccidentalSymbol')
    print('   ', e['pitch'], '额外记号:', sym if sym else '无')
"

echo; echo "############ 5. 同一请求，严格自然音级模式（保留重升） ############"
python3 -c "import json; d=json.load(open('${HERE}/double-sharp.json')); d['spelling']='diatonic'; print(json.dumps(d))" \
  | curl -s -X POST "${BASE}/transpose" -H "Content-Type: application/json" --data-binary @- | python3 -c "
import json,sys
p=json.load(sys.stdin)['parts'][0]
print('  写出调号:', p['writtenKey']['name'], f\"({p['writtenKey']['fifths']} 个升号)\")
print('  音符:', ' '.join(e.get('pitch','休') for e in p['events']))
"

echo; echo "############ 6. 重降号改写 ############"
curl -s -X POST "${BASE}/transpose" -H "Content-Type: application/json" \
  --data-binary @"${HERE}/double-flat.json" | python3 -c "
import json,sys
p=json.load(sys.stdin)['parts'][0]
print('  写出调号:', p['writtenKey']['name'])
print('  音符:', ' '.join(e.get('pitch','休') for e in p['events']))
"

echo; echo "############ 7. 错误输入返回 400 ############"
curl -s -w "  (HTTP %{http_code})\n" -X POST "${BASE}/transpose" \
  -H "Content-Type: application/json" \
  -d '{"key":{"tonic":"C","mode":"major"},"events":[{"type":"note","pitch":"H4"}]}'
