import math, sys
sys.path.insert(0, '/tmp/nook/binom')
from scipy.stats import binom as B
from collections import Counter
xs=[int(B.ppf((i+0.5)/200,1000,0.5)) for i in range(200)]; c=Counter(xs); vals=sorted(c); cnts=[c[x] for x in vals]
n=200; S=sum(xs); mu=S/n; m=max(vals)
G=lambda N: n*N*((mu/N)+(1-mu/N)*math.log1p(-mu/N))
L=lambda N: math.fsum(k*(x*math.log(N)-(math.lgamma(N+1)-math.lgamma(N-x+1))) for x,k in zip(vals,cnts) if x>0)
D=lambda N: G(N)-L(N)
cand=988; best=D(cand); C=math.ceil(2*S*S/n/best)
pend=[(m,cand-1),(cand+1,C)]; single=[]; ev=0; pruned=[]
while pend:
    a,b=pend.pop(); ev+=1; ub=G(a)-L(b)
    if ub<best: pruned.append((a,b)); continue
    if a!=b: md=a+(b-a)//2; pend+=[(md+1,b),(a,md)]
    else: single.append(a)
print('evals',ev,'singletons',len(single),'pruned',len(pruned))
import bisect
for lo,hi in [(m,cand),(cand,2*cand),(2*cand,10*cand),(10*cand,100*cand),(100*cand,C+1)]:
    blk=[(a,b) for a,b in pruned if lo<=a<hi]
    if blk: print(lo,hi,len(blk),'median width',sorted(b-a+1 for a,b in blk)[len(blk)//2])
print('best',best,'D(m)',D(m),'D(1500)',D(1500),'D(2000)',D(2000))
