"""Run from the repository root after test/check.sh."""
import csv
import re
import sys
from pathlib import Path
from subprocess import run

targets = {
    'native': ['_build/default/test/native/bench.exe'],
    'melange': ['node', '--expose-gc', '_build/default/test/melange/js/test/melange/bench.js'],
}


def measure(target):
    cmd = targets[target]
    mac = sys.platform == 'darwin'
    wrapper = ['/usr/bin/time', '-l'] if mac else ['/usr/bin/time', '-v']
    timed = run(wrapper + cmd, capture_output=True, text=True)
    if timed.returncode:
        sys.exit(timed.stderr)
    if mac:
        rss = int(re.search(r'(\d+)\s+maximum resident set size', timed.stderr)[1])
    else:
        rss = int(re.search(r'Maximum resident set size .*: (\d+)', timed.stderr)[1]) * 1024
    sizes = {}
    if target == 'melange':
        traced = run(cmd[:2] + ['--trace-gc-nvp'] + cmd[2:], capture_output=True,
                     text=True, check=True)
        active = None
        for line in traced.stdout.splitlines():
            if line.startswith('begin '):
                active = line.split()[1]
                allocations = []
            elif line.startswith('end '):
                # Ignore the collection before the timed region. V8 reports
                # negative deltas as unsigned 64-bit values.
                if len(allocations) < 2:
                    raise ValueError('Missing forced GC samples for ' + active)
                sizes[active] = sum(allocations[1:])
                active = None
            elif active:
                for value in re.findall(r'\ballocated=(\d+)', line):
                    n = int(value)
                    allocations.append(n if n < 2**63 else n - 2**64)
    payload = int(re.search(r'stream bytes=(\d+)', timed.stdout)[1])
    for line in timed.stdout.splitlines():
        if line.startswith('end '):
            _, case, elapsed, retained, allocation = line.split()
            sec = float(elapsed.split('=')[1])
            rate = round(payload / sec) if case.startswith('stream/') and sec else ''
            yield (target, case, sec, retained.split('=')[1],
                   sizes.get(case, allocation.split('=')[1]), rss, rate)


with Path('_build/bench.csv').open('w') as output:
    writer = csv.writer(output)
    writer.writerow(['trial', 'target', 'case', 'seconds', 'retained_delta_bytes',
                     'allocated_bytes_estimate', 'process_peak_rss_bytes', 'bytes_per_second'])
    for trial in range(1, 6):
        for runtime in targets:
            for row in measure(runtime):
                writer.writerow((trial, *row))
            output.flush()
            print('Passed', trial, runtime, flush=True)
