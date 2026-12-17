// Fixed-point interval proof for the two-level paralogistic profile.
// Compile with g++ -O3 -std=c++17 -ftrapv valleys.cpp -o valleys
#include "interval.hpp"

// Value, first derivative and second derivative in the local coordinate.
struct Jet { I v, f, s; };
Jet operator+(Jet a, Jet b) { return {a.v+b.v,a.f+b.f,a.s+b.s}; }
Jet operator*(Jet a, Jet b) {
    return {a.v*b.v, a.f*b.v+a.v*b.f, a.s*b.v+2*a.f*b.f+a.v*b.s};
}
Jet operator*(I x, Jet a) { return {x*a.v,x*a.f,x*a.s}; }

using Box = std::array<I,4>;
bool exclude(Box box) {
    auto [u,L,R,z] = box;
    if ((z*L).lo > (I(4)/5).hi) return true;
    I m = 1-u, U = u*u, S = m*U;
    I W = m*u/(1+m*u*(L-R)), V = U/(1+U*(R-L));
    I x = W*L, y = V*R, Q = L*(1-x), T = R*(1-y), C = Q+T;
    I gap = 1-x-y;
    I P = 2*C+2*z*L*(1-U*L)*gap+z*z*Q*T;
    if (P.hi < unit) return true;
    if (C.lo < unit/32) return false;
    I A = (1+z*T)/C, B = (1-z*Q)/C;
    I a = Q*A, d = T*B;
    I j = Q*T/C*((1-2*x)*A*A+(1-2*y)*B*B-2*U*z);
    I b = u*(2-3*u), c = 2*(1-3*u)*S;
    Jet q{Q,-a*(1-2*x),j*(1-2*x)-2*a*a*W};
    Jet t{T,d*(1-2*y),j*(1-2*y)-2*d*d*V};
    Jet p1 = 2*(q+t)*Jet{1,-b,2*b*b-c};
    Jet p2 = (2*z)*Jet{L,-a,j}*Jet{1-U*L,-U*d,-U*j}
                 *Jet{gap,a*W-d*V,-j*(W+V)}*Jet{1,3*U,12*U*U};
    Jet p3 = (z*z)*q*t*Jet{1,4*U,20*U*U};
    Jet p = p1+p2+p3;
    return p.f.lo > 0 || p.f.hi < 0 || p.s.lo > 0;
}
std::uint64_t visited = 0;
int deepest = 0;
void prove(Box box, int depth = 0) {
    ++visited;
    deepest = std::max(deepest,depth);
    if (exclude(box)) return;
    if (depth > 100) throw std::runtime_error("inconclusive");
    I &x = box[depth%4];
    Int mid = (x.lo+x.hi)/2, end = x.hi;
    x.hi = mid;
    prove(box,depth+1);
    x.lo = mid;
    x.hi = end;
    prove(box,depth+1);
}
I range(int hundredths) { return {0,(I(hundredths)/100).hi}; }
int main() {
    prove({range(28),range(56),range(82),range(240)});
    std::cout << "proved in " << visited << " boxes, max depth " << deepest << '\n';
}
