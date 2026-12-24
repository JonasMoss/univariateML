"""Compare GED endpoints and production source against the compression baseline."""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
from lean_compression import check_ged

if __name__ == '__main__':
    check_ged()
