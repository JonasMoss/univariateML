"""Time each subset of held coefficients using the native shared bindings.

Run from the repository root. Set CPPFLAGS for a nonstandard Boost include
directory. Compilation can run in parallel. Timed calls run one at a time.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import re
import shlex
import subprocess


ROOT = Path(__file__).resolve().parents[2]
DIST = ROOT / 'univariateML-cpp/include/cppunivariate/distributions'
BINDINGS = ROOT / 'bindings/common/distributions'
DRIVER = r'''
#include "json_loader.hpp"
#include <chrono>
#include <ctime>
#include <iomanip>
#include <iostream>

template<class Fit>
void time_fit(const std::string& id, const std::vector<std::string>& names,
              const mltest::Golden& g, Fit fit) {
  const unsigned subsets = 1u << names.size();
  for (unsigned mask = 0; mask < subsets; ++mask) {
    std::vector<umvl_binding::Held> args;
    std::string held;
    for (unsigned j = 0; j < names.size(); ++j) {
      bool supplied = mask & (1u << j);
      if (supplied) held += (held.empty() ? "" : ",") + names[j];
      args.push_back({supplied, g.estimates.at(names[j])});
    }
    auto cpu = std::clock();
    auto start = std::chrono::steady_clock::now();
    const auto result = fit(args);
    const double wall = std::chrono::duration<double>(std::chrono::steady_clock::now()-start).count();
    const double seconds = double(std::clock()-cpu)/CLOCKS_PER_SEC;
    std::string error = result.error;
    for (char& c : error) if (c == '\t' || c == '\n' || c == '\r') c = ' ';
    std::cout << id << '\t' << mask << '\t' << (held.empty() ? "none" : held) << '\t'
              << g.data.size() << '\t' << std::fixed << std::setprecision(6) << wall << '\t'
              << seconds << '\t' << (error.empty() ? "ok" : "stop") << '\t'
              << result.outcome.certified << '\t' << std::defaultfloat << std::setprecision(17)
              << result.logLik << '\t' << (error.empty() ? "-" : error) << std::endl;
  }
}

int main() {
'''
COLUMNS = 'family\tmask\theld\tn\twall_s\tcpu_s\toutcome\tcertified\tlogLik\tdiagnostic'


def generate(ids):
    headers, calls = [], []
    for family in ids:
        header = BINDINGS / family / 'fit.hpp'
        match = re.search(r'inline FitResult fit_' + re.escape(family) + r'\((.*?)\)\s*\{',
                          header.read_text(), re.S)
        if match is None:
            raise ValueError(f'Check binding signature for {family}')
        signature = match[1]
        params = [arg.split('=')[0].strip() for arg in signature.split(',')[1:]]
        names = [arg.split()[1].removesuffix('_arg') for arg in params if arg.startswith('Held ')]
        golden = DIST / family / 'golden.json'
        sample = json.loads(golden.read_text())
        if not names or len(names) != len(set(names)) or set(names) != set(sample['estimates']) or any(
                not arg.startswith('Held ') for arg in params[:len(names)]):
            raise ValueError(f'Check coefficient order for {family}')
        headers.append(f'#include "common/distributions/{family}/fit.hpp"')
        calls += ['  {', f'    const auto g = mltest::load_golden("{golden.relative_to(ROOT)}");']
        if 'cppunivariate::ispan' in signature:
            calls += ['    std::vector<int> data(g.data.begin(),g.data.end());',
                      '    const cppunivariate::ispan x{data.data(),data.size()};']
        else:
            calls += ['    const cppunivariate::span x{g.data.data(),g.data.size()};']
        args = ', '.join(f'h[{j}]' for j in range(len(names)))
        keys = ', '.join(map(json.dumps, names))
        calls += [f'    time_fit("{family}", {{{keys}}}, g, [&](const auto& h) {{',
                  f'      return umvl_binding::fit_{family}(x, {args});',
                  '    });', '  }']
    return '\n'.join(headers + [DRIVER] + calls + ['}', ''])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--build', type=Path, default=Path('build/held-census'))
    parser.add_argument('--jobs', type=int, default=1)
    parser.add_argument('family', nargs='*')
    args = parser.parse_args()
    ids = args.family or sorted(p.parent.name for p in BINDINGS.glob('*/fit.hpp'))
    jobs = min(args.jobs, len(ids))
    if jobs < 1:
        parser.error('Specify a positive number of jobs.')
    target = args.build.resolve()
    target.mkdir(exist_ok=True, parents=True)

    def compile_group(index):
        exe = target / f'census-{index}'
        source = exe.with_suffix('.cpp')
        source.write_text(generate(ids[index::jobs]))
        cmd = shlex.split(os.environ.get('CXX', 'c++'))
        flags = shlex.split(os.environ.get('CPPFLAGS', ''))
        subprocess.run([*cmd, '-std=c++17', '-O2', '-Ibindings', '-IunivariateML-cpp/tests',
                        '-IunivariateML-cpp/include', *flags, source, '-o', exe],
                       cwd=ROOT, check=True)
        return exe

    with ThreadPoolExecutor(max_workers=jobs) as pool:
        binaries = list(pool.map(compile_group, range(jobs)))
    print(COLUMNS, flush=True)
    for exe in binaries:
        subprocess.run([exe], cwd=ROOT, check=True)


if __name__ == '__main__':
    main()
