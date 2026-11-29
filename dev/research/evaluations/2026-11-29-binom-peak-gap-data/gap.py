# Peak offsets for one 0 and k copies of h, with d=h/(k+1) held near fixed values.
# Columns printed: h, k, d, peak offsets N-h, heights relative to the endpoint (total log-likelihood).
# Run: python3 gap.py  (mpmath, 60 digits; about a minute)
import mpmath as mp, sys
mp.mp.dps=60
def prof(N,h,k):
    # one 0 and k copies of h
    n=k+1; S=k*h
    p=mp.mpf(S)/(n*N)
    return n*mp.loggamma(N+1)-k*mp.loggamma(N-h+1)-mp.loggamma(N+1)+S*mp.log(p)+(n*N-S)*mp.log1p(-p)
def peaks(h,k,span):
    v=[prof(h+y,h,k) for y in range(span)]
    pk=[y for y in range(span-1) if (y==0 or v[y]>v[y-1]) and v[y]>v[y+1]]
    return pk,[v[y]-v[0] for y in pk]
for h in [100,300,1000,3000,10000,30000]:
    for d in [0.51,0.52,0.53,0.54]:
        k=round(h/d)-1
        span=60
        pk,ht=peaks(h,k,span)
        while len(pk)<2 and span<2000 and mp.sign(prof(h+span,h,k)-prof(h+span-1,h,k))>0:
            span*=2; pk,ht=peaks(h,k,span)
        print(h,k,round(h/(k+1),4),pk,[mp.nstr(x,4) for x in ht],flush=True)
