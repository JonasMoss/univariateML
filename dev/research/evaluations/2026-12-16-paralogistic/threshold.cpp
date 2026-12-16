// Fixed-point interval proof of the all-level bound on u at a valley.
// Compile with g++ -O3 -std=c++17 -ftrapv threshold.cpp -o threshold
#include "interval.hpp"

I minimum(I a, I b) { return {std::min(a.lo,b.lo),std::min(a.hi,b.hi)}; }
I maximum(I a, I b) { return -minimum(-a,-b); }

// exp(-x) on [0,16] by alternating Taylor bounds and repeated squaring.
I decay(I x) {
    I y = x/16;
    I t = 1;
    for (int i=14; i>1; --i) t = 1-y*t/i;
    I v = 1-y*t;
    // Degree 14 is an upper bound, remainder <= 1/15! < 1/unit.
    v.lo = std::max<Int>(0,v.lo-1);
    for (int i=0; i<4; ++i) v = v*v;
    return v;
}
std::uint64_t visited = 0;
void prove(I T, I z, I u, int depth=0) {
    ++visited;
    I l = T.hi <= 10*unit ? I(31)/40 : (I(155)/100)/maximum(T-I(134)/10,I(31)/10);
    I b = minimum(I(632)/100,minimum(I(5635)/1000+I(183)/100*l,
                                    I(35)/100*T+I(14)/10));
    I e = decay(maximum(z,-z));
    I p = (z.lo>=0 ? I(1) : e)/(1+e);
    I q = e/((1+e)*(1+e));
    // Softplus lower bound by log(1+e) >= 2e/(2+e).
    I h = maximum(0,z)+2*e/(2+e);
    I d = T-z;
    I f = u*h+(p-(1-u))*(z+b)-2*l*u*d*p+l*q*d*d-(2-2*l)*p;
    if (f.lo>0) return;
    if (depth>80) throw std::runtime_error("inconclusive");
    bool splitT = T.hi-T.lo > 6*(z.hi-z.lo);
    I &x = splitT ? T : z;
    Int mid = (x.lo+x.hi)/2, end=x.hi;
    x.hi = mid;
    prove(T,z,u,depth+1);
    x.lo = mid;
    x.hi = end;
    prove(T,z,u,depth+1);
}
int main() {
    for (I u : {I(138)/1000,I(28)/100})
        for (I T : {I(6*unit,10*unit),I(10*unit,85*unit)})
            for (I z : {I(-16*unit,0),I(0,16*unit)})
                prove(T,z,u);
    std::cout << "proved in " << visited << " boxes\n";
}
