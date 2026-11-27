#!/bin/bash
# getDay.sh: one Slurm array task = the 15th of one month (ID 1 = 2019-01 ... 72 = 2024-12).
# For each hour: download (retry once, skip if it still fails), drop [bot] accounts,
# count events by type, commits, AI-mentioning commits (total and per tool), and bots.
# Output: day_DATE.csv with lines "date,key,count".
export PATH=$PWD/bin:$PATH
i=$SLURM_ARRAY_TASK_ID
year=$((2019 + (i - 1) / 12))
month=$(printf %02d $(( (i - 1) % 12 + 1 )))
day=$year-$month-15
base=${GHA_BASE:-https://data.gharchive.org}   # override only to test failures
re='copilot|chatgpt|gpt-?4|openai|\bclaude\b|codeium|cursor\.sh'

# fetch HOUR: download one hourly file, trying twice. A file only counts if
# gzip -t says it is complete, so a half-finished download is treated as failed.
fetch() {
  f=$day-$1.json.gz
  for try in 1 2; do
    wget -q -O $f $base/$f && gzip -t $f 2>/dev/null && return 0
    rm -f $f
    echo "$day hour $1: attempt $try failed" >&2
    [ $try = 1 ] && sleep 5
  done
  return 1
}

for h in {0..23}; do
  if ! fetch $h; then
    echo "$day hour $h: SKIPPED" >&2
    continue
  fi
  echo HOUR_OK                       # marker line: awk counts these
  # columns: type, action, #commits, #AI commits, botlike login?, copilot, openai, claude, other
  zcat $day-$h.json.gz | jq -r --arg re "$re" '
    if (.actor.login | endswith("[bot]")) then ["_bot"]
    else
      [.payload.commits[]?.message // "" | select(test($re; "i"))] as $m
      | [.type,
         (.payload.action // .payload.ref_type // "-"),
         (.payload.commits // [] | length),
         ($m | length),
         (if (.actor.login | test("bot$"; "i")) then 1 else 0 end),
         ($m | map(select(test("copilot"; "i"))) | length),
         ($m | map(select(test("chatgpt|gpt-?4|openai"; "i"))) | length),
         ($m | map(select(test("\\bclaude\\b"; "i"))) | length),
         ($m | map(select(test("codeium|cursor\\.sh"; "i"))) | length)]
    end
    | @tsv'
  rm -f $day-$h.json.gz
done | awk -F'\t' -v d=$day '
  $1 == "HOUR_OK" { hours++; next }
  $1 == "_bot"    { bots++;  next }
  { n[$1 ":" $2]++; c += $3; a += $4; bl += $5; t1 += $6; t2 += $7; t3 += $8; t4 += $9 }
  END { for (k in n) print d "," k "," n[k]
        print d ",commits," c+0;        print d ",ai_commits," a+0
        print d ",ai_copilot," t1+0;    print d ",ai_openai," t2+0
        print d ",ai_claude," t3+0;     print d ",ai_other," t4+0
        print d ",bot_events," bots+0;  print d ",botlike_events," bl+0
        print d ",hours," hours+0 }' > day_$day.csv
