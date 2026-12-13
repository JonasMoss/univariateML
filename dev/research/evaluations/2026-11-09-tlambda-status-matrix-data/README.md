# Evidence for the Tukey lambda status matrix

`matrix.cpp` fits every free subset of tlambda, and held shapes
$-2,-0.5,0,0.5,1,1.5,2,3$, on one sample. It prints the status, the
certificate flags (`budget`, `tie`, `certified`), the coefficients, the log
likelihood and the wall time. The tlambda sources are identical at `a99ca0dc`
and `b682b747`.

```
g++ -std=c++17 -O2 -I univariateML-cpp/include matrix.cpp -o matrix
./matrix n asym tol iterlim [label] [lambda]
```

* `asym=0`: the quantiles $Q((i+1/2)/n)$ of tlambda(0, 1, 0.14), a symmetric
  sample. `asym=1`: the same quantile function at fixed LCG uniforms.
* Held values: $\mu=0.123$; $\sigma=1.07$ for $\lambda\le0$ and $6\lambda$ for
  $\lambda>0$, so the held support contains the sample.
* `label` and `lambda` restrict the run to one row type and one held shape.

| log | command arguments |
|---|---|
| `sym30-tol1e-8-it2000.log` | `30 0 1e-8 2000` |
| `asym30-tol1e-8-it2000.log` | `30 1 1e-8 2000` |
| `sym30-muheld-default.log` | `30 0 1e-7 1000 "lambda,mu held"` |
| `sym30-muheld-lambda-2-it20000.log` | `30 0 1e-8 20000 "lambda,mu held" -2` |
| `asym101-muheld-lambda-2.log` | `101 1 1e-7 1000 "lambda,mu held" -2` |
| `asym300-muheld-lambda-0.5.log` | `300 1 1e-7 1000 "lambda,mu held" -0.5` |
| `asym300-lambda3-both-free.log` | `300 1 1e-7 1000 "lambda held" 3` |

The runs were single runs on the shared workstation (GCC 15.2, under nice
+10), with up to three run in parallel. Repeated runs of the same fit differed
by up to a factor of three in wall time, so the times are orders of magnitude,
not benchmarks. The statuses and flags did not vary.
