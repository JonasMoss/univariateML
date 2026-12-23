"""Build and talk to a driver that evaluates every family's d/p/q.

The dispatch table is generated from the signatures in each dpqr.hpp, so a new
family is covered as soon as its folder exists. A call that exceeds its CPU
limit ends the driver process, which is then restarted for the next call.
"""
import hashlib
import math
import os
import re
import select
import shutil
import subprocess
import sys
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[3]
CORE = 'univariateML-cpp/include/cppunivariate/distributions'

MAIN = r'''
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <sys/time.h>
#include <time.h>
#include <unistd.h>
#include <unordered_map>
namespace ns = cppunivariate::distributions;
typedef double (*fn)(double, const double *, bool, bool);
static const std::unordered_map<std::string, fn> table = {
@TABLE@
};
static void ring(int) { ssize_t r = write(1, "HANG\n", 5); _exit(r == 5 ? 3 : 4); }
static double cpu() {
  timespec t; clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &t); return t.tv_sec + 1e-9 * t.tv_nsec; }
int main(int argc, char **argv) {
  const double limit = argc > 1 ? std::atof(argv[1]) : 2.0;
  std::signal(SIGVTALRM, ring);
  char *line = nullptr; size_t cap = 0; char out[80];
  while (getline(&line, &cap, stdin) > 0) {
    char *save = nullptr; const char *name = strtok_r(line, " \n", &save);
    if (!name) continue;
    double v[24]; int n = 0;
    while (const char *w = strtok_r(nullptr, " \n", &save)) if (n < 24) v[n++] = std::strtod(w, nullptr);
    const auto f = table.find(name);
    if (f == table.end() || n < 3) { if (write(1, "BAD\n", 4) != 4) return 1; continue; }
    itimerval on{}, off{};
    on.it_value.tv_sec = long(limit); on.it_value.tv_usec = long((limit - long(limit)) * 1e6);
    setitimer(ITIMER_VIRTUAL, &on, nullptr);
    const double start = cpu(), r = f->second(v[0], v + 1, v[n - 2] != 0, v[n - 1] != 0), used = cpu() - start;
    setitimer(ITIMER_VIRTUAL, &off, nullptr);
    const int k = std::snprintf(out, sizeof out, "%.17g %.6f\n", r, used);
    if (write(1, out, k) != k) return 1;
  }
}
'''


def families(root):
    """{id: dossier front matter} for every family folder under root."""
    result = {}
    for path in sorted((root/CORE).glob('*/dpqr.hpp')):
        text = (path.parent/'README.md').read_text()
        result[path.parent.name] = yaml.safe_load(text.split('---', 2)[1])
    return result


def signature(source, name):
    m = re.search(r'\bdouble\s+%s\s*\(([^)]*)\)' % name, source)
    if not m:
        return None
    return [re.sub(r'\s*=.*', '', a).split()[-1].lstrip('&*') for a in m[1].split(',')]


def generate(root, metas):
    """C++ source, and the ids whose signatures the generator cannot read."""
    includes, table, missing = [], [], {}
    for id, meta in metas.items():
        source = (root/CORE/id/'dpqr.hpp').read_text()
        names = [p['name'] for p in meta['params']]
        rows = []
        for kind, tail in (('d', 1), ('p', 2), ('q', 2)):
            args = signature(source, kind+id)
            if args is None:
                missing[id] = f'no {kind}{id}'
                break
            args = args[1:-tail]
            if len(args) != len(names):
                missing[id] = f'{kind}{id} takes {args}, dossier has {names}'
                break
            # By name where the header uses the dossier's names, else by position.
            index = [names.index(a) for a in args] if set(args) == set(names) else range(len(names))
            theta = ', '.join(f't[{i}]' for i in index)
            end = 'log' if kind == 'd' else 'lower, log'
            lower = 'bool' if kind == 'd' else 'bool lower'
            rows.append(f'{{"{kind}{id}", [](double x, const double *t, {lower}, bool log) '
                        f'{{ return ns::{kind}{id}(x, {theta}, {end}); }}}},')
        else:
            includes.append(f'#include "cppunivariate/distributions/{id}/dpqr.hpp"')
            table += rows
    return '\n'.join(includes)+MAIN.replace('@TABLE@', '\n'.join(table)), missing


def build(root, metas, out, double_only):
    source, missing = generate(root, metas)
    include = root/'univariateML-cpp/include'
    flags = ['-std=c++17', '-O2', '-DNDEBUG', '-w']+(
        ['-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS'] if double_only else [])+(
        os.environ.get('SWEEP_CXXFLAGS', '').split())
    digest = hashlib.sha256((source+repr(flags)).encode())
    for path in sorted(include.rglob('*.hpp')):
        digest.update(path.read_bytes())
    out.mkdir(parents=True, exist_ok=True)
    exe = out/('driver-'+('double-' if double_only else 'native-')+digest.hexdigest()[:16])
    if not exe.exists():
        cpp = exe.with_suffix('.cpp')
        cpp.write_text(source)
        print('building', exe, file=sys.stderr, flush=True)
        ccache = [shutil.which('ccache')] if shutil.which('ccache') else []
        obj = exe.with_suffix('.o')
        cxx = os.environ.get('CXX', 'g++')
        subprocess.run([*ccache, cxx, *flags, f'-I{include}', '-c', cpp, '-o', obj], check=True)
        subprocess.run([cxx, obj, '-o', exe.with_suffix('.tmp')], check=True)
        obj.unlink()
        exe.with_suffix('.tmp').replace(exe)
    return exe, missing


def text(call):
    """One replayable call: name x parameters lower log."""
    name, x, theta, lower, log = call
    return ' '.join([name, repr(float(x)), *(repr(float(v)) for v in theta), str(int(lower)), str(int(log))])


def parse(line):
    name, *v = line.split()
    v = [float(w) for w in v]
    return name, v[0], tuple(v[1:-2]), int(v[-2]), int(v[-1])


class Driver:
    """Results are floats, or the strings HANG and CRASH."""

    def __init__(self, exe, limit):
        self.exe, self.limit, self.process = exe, limit, None
        self.slowest = {}
        self.left = math.inf  # CPU seconds the current case may still use

    def start(self):
        self.process = subprocess.Popen([self.exe, str(self.limit)], stdin=subprocess.PIPE,
                                        stdout=subprocess.PIPE, bufsize=0)
        self.pending = b''

    def readline(self):
        while b'\n' not in self.pending:
            # The CPU limit does not fire in a call that sleeps or blocks.
            if not select.select([self.process.stdout], [], [], 60*self.limit+60)[0]:
                self.process.kill()
                return 'HANG'
            chunk = os.read(self.process.stdout.fileno(), 1 << 16)
            if not chunk:
                return 'CRASH'
            self.pending += chunk
        line, self.pending = self.pending.split(b'\n', 1)
        return line.decode()

    def __call__(self, calls):
        """Evaluate in order. Once the case's time is spent the rest is None."""
        out, i = [], 0
        while i < len(calls):
            if self.left <= 0: return out+[None]*(len(calls)-len(out))
            if self.process is None:
                self.start()
            block = calls[i:i+(150 if self.left == math.inf else 50)]  # below the pipe capacity
            try:
                self.process.stdin.write(('\n'.join(map(text, block))+'\n').encode())
            except BrokenPipeError:
                pass
            for call in block:
                line = self.readline()
                i += 1
                if line in ('HANG', 'CRASH'):
                    out.append(line)
                    self.close()
                    self.left -= self.limit
                    break
                if line == 'BAD':
                    raise ValueError('unknown call '+text(call))
                value, used = line.split()
                out.append(float(value))
                used = float(used)
                self.left -= used
                if used > self.slowest.get(call[0], (0,))[0]:
                    self.slowest[call[0]] = (used, call)
        return out

    def close(self):
        if self.process:
            self.process.kill()
            self.process.wait()
            self.process.stdin.close()
            self.process.stdout.close()
            self.process = None


def number(v):
    return isinstance(v, float) and not math.isnan(v)
