"""Check every trial against caller-supplied limits. Refuse missing measurements."""
import argparse
import json
import math
import sys

metrics = {
    "inventory-ms": ("inventory_ms", None),
    "stream-ms": ("stream_ms", None),
    "burst-pss-mib": ("end_pss_rss_mib", 0),
    "base-pss-mib": ("base_pss_rss_mib", 0),
    "p99-ms": ("echo_ms_p50_p95_p99_max", 2),
    "max-ms": ("echo_ms_p50_p95_p99_max", 3),
}
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("file", type=argparse.FileType())
parser.add_argument("--min-trials", type=int, default=1)
for name in metrics:
    parser.add_argument("--" + name, type=float)
args = parser.parse_args()
limits = {k: vars(args)[k.replace("-", "_")] for k in metrics}
limits = {k: v for k, v in limits.items() if v is not None}
if not limits or any(not math.isfinite(n) or n <= 0 for n in limits.values()) or args.min_trials < 1:
    parser.error("specify positive limits and trial count")
failed = False
count = 0
for count, line in enumerate(args.file, 1):
    trial = json.loads(line)
    for name, maximum in limits.items():
        key, index = metrics[name]
        value = trial.get(key)
        if index is not None:
            value = value[index] if isinstance(value, list) and len(value) > index else None
        if type(value) not in (int, float) or not 0 <= value <= maximum:
            print(f"trial {count}: {name} = {value}, limit {maximum}", file=sys.stderr)
            failed = True
if count < args.min_trials:
    parser.error(f"only {count} trial(s), need {args.min_trials}")
print(f"{count} trial(s) checked")
sys.exit(int(failed))
