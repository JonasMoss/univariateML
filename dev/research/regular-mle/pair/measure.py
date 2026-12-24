"""Check the patch against the original sources in a temporary directory."""
import pathlib
import subprocess
import sys
import tempfile

HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from lean_compression import strip

LEAN = HERE.parents[2] / 'lean'


def count(text):
    return sum(bool(line.strip()) for line in strip(text))


def main():
    patch = HERE / 'pair.patch'
    paths = [pathlib.Path(line.removeprefix('+++ b/dev/lean/'))
             for line in patch.read_text().splitlines() if line.startswith('+++ b/dev/lean/')]
    assert len(paths) == 6
    saved = 0
    with tempfile.TemporaryDirectory() as tmp:
        root = pathlib.Path(tmp) / 'dev/lean'
        original = {}
        for path in paths:
            (root / path).parent.mkdir(parents=True, exist_ok=True)
            if path.stem != 'FirstOrder':
                original[path] = subprocess.check_output(
                    ['git', 'show', f'ea2a97166:dev/lean/{path}'], cwd=LEAN, text=True)
                (root / path).write_text(original[path])
        subprocess.run(['git', 'apply', str(patch)], cwd=tmp, check=True)
        for path in paths:
            old = original.get(path, '')
            new = (root / path).read_text()
            if path.stem.endswith('Limit'):
                start = old.index(':= by', old.index('theorem localLikelihood'))
                assert new.startswith(old[:start])
                assert new.endswith(old[old.index('variable {Ω'):])
            saved += count(old) - count(new)
            print(path.stem, count(old), count(new), count(old) - count(new))
    print('Net lines saved', saved)
    print('Separate oscillation probe', count((HERE / 'RootProbe.lean').read_text()))


if __name__ == '__main__':
    main()
