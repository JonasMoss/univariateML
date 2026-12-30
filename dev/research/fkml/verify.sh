#!/usr/bin/env bash
# Run from the repository root. Use one CPU per numerical library.
set -euo pipefail
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 LEAN_NUM_THREADS=1
dir=dev/research/fkml
tmp=$(mktemp -d)
trap 'rm -f "$tmp"/{sample,holds,mle,restricted,peaks,mode_profile,affine_profile,boundary,interior,exclude,edge}; rmdir "$tmp"' EXIT
for name in sample holds mle restricted; do
    c++ -std=c++17 -IunivariateML-cpp/include -O2 -Wall -Wextra -Werror \
        "$dir/${name}_test.cpp" -o "$tmp/$name"
    "$tmp/$name"
    echo "$name tests passed"
done
python3 "$dir/check.py"
python3 -B "$dir/transition_check.py"
python3 -B "$dir/mle_check.py"
python3 "$dir/global_check.py"
python3 -B "$dir/block_check.py"
python3 -B "$dir/local_check.py"
python3 -B "$dir/mask_check.py"
c++ -std=c++17 -O3 -ffp-contract=off -Wall -Wextra -Werror \
    "$dir/boundary_test.cpp" -o "$tmp/boundary"
"$tmp/boundary"
c++ -std=c++17 -O3 -ffp-contract=off -Wall -Wextra -Werror \
    "$dir/mode_profile_test.cpp" -o "$tmp/mode_profile"
"$tmp/mode_profile"
c++ -std=c++17 -O3 -ffp-contract=off -Wall -Wextra -Werror \
    "$dir/affine_profile_test.cpp" -o "$tmp/affine_profile"
"$tmp/affine_profile"
for name in boundary affine_profile peaks; do
    c++ -std=c++17 -IunivariateML-cpp/include -DFKML_CORE -O3 -ffp-contract=off \
        -Wall -Wextra -Werror "$dir/${name}_test.cpp" -o "$tmp/$name"
    "$tmp/$name"
done
c++ -std=c++17 -O3 -ffp-contract=off -Wall -Wextra -Werror \
    "$dir/peaks_test.cpp" -o "$tmp/peaks"
"$tmp/peaks"
python3 "$dir/shape_cover.py"
python3 -B "$dir/endpoint_cover.py"
python3 -B "$dir/certify_test.py"
c++ -std=c++17 -IunivariateML-cpp/include -O2 -Wall -Wextra -Werror \
    "$dir/interior.cpp" -o "$tmp/interior"
(cd "$dir" && python3 -B -c "from shape_cover import example; print(*example())") | "$tmp/interior"
c++ -std=c++17 -O3 -ffp-contract=off -Wall -Wextra -Werror \
    "$dir/exclude.cpp" -o "$tmp/exclude"
(cd "$dir" && python3 -B -c "from shape_cover import example; print(*example())") | "$tmp/exclude"
c++ -std=c++17 -IunivariateML-cpp/include -O2 -Wall -Wextra -Werror -ffp-contract=off \
    "$dir/edge.cpp" -o "$tmp/edge"
for checker in edge exclude; do
    (cd "$dir" && python3 -B -c "from shape_cover import edge_example; print(*edge_example())") | \
        "$tmp/$checker" edge
done
python3 -B "$dir/edge_replay.py"
python3 "$dir/joint_check.py"
python3 "$dir/corner_check.py"
python3 "$dir/review.py"
Rscript "$dir/core_profile.R"
Rscript "$dir/test.R"
Rscript "$dir/inference_test.R"
Rscript "$dir/mode_sweep.R"
Rscript "$dir/shape_only_sweep.R" 30
lean dev/lean/UnivariateML/Family/FKMLSpacing.lean
lean dev/lean/UnivariateML/Family/FKML.lean
for module in FKMLExtremes FKMLGaussian FKMLContact; do
    lean "dev/lean/UnivariateML/Family/$module.lean"
done
echo "FKML verification passed"
