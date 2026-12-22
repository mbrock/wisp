#!/usr/bin/env bash
set -euo pipefail
out=.amp/in/orb-backup/gc
for vm in false true; do
    echo base ba22b7b 0 "$vm"
    echo pressure d39c4ad 0 "$vm"
    echo filter 14a736c 0 "$vm"
    echo capacity 14a736c 0 "$vm"
    for k in 64 256 1024; do
        echo n$k c3dc1f7 $((k * 1024)) "$vm"
        echo t$k 2561c52 $((k * 1024)) "$vm"
    done
done | xargs -P4 -n4 bash benchmarks/gc/build.sh
variants=(base pressure filter t256 t1024)
printf '%s\n' "${variants[@]}" | xargs -P4 -n1 bash benchmarks/gc/git.sh
run() { taskset -c "${CPU:-4}" python3 -B benchmarks/gc/run.py "$@"; }
subset=(diviter diviter-old router-hit router-hit-old effect-deep make-closure stdlib-list)
run filter n64 n256 n1024 --blocks 4 --cases "${subset[@]}" > "$out/pilot.jsonl"
run filter n256 t64 t256 t1024 --blocks 5 --seed 191 --cases "${subset[@]}" > "$out/tune.jsonl"
run filter t256 t1024 --sustained --blocks 7 --seed 712 > "$out/sustained.jsonl"
run "${variants[@]}" --blocks 9 --seed 641 > "$out/suite.jsonl"
run filter capacity t1024 --seed 561 --blocks 7 > "$out/capacity.jsonl"
run filter capacity t256 t1024 --memory --blocks 5 --seed 654 > "$out/memory.jsonl"
taskset -c "${CPU:-6}" python3 -B benchmarks/gc/summary.py > "$out/git.jsonl"
python3 -B benchmarks/gc/analyze.py "$out"
