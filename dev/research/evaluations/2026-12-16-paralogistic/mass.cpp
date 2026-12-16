// Each leaf proves a bound on total mass near the fitted log scale.
// Compile with g++ -std=c++17 -O3 -ftrapv mass.cpp -o mass
#include <iterator>
#include "interval.hpp"
#include "mass.inc"

// A fixed decimal coefficient in hundred-millionths.
I decimal(int v) {
    if (v < 0) throw std::domain_error("negative multiplier");
    Wide n = Wide(v)*unit;
    return {checked(n/100000000), checked((n+99999999)/100000000)};
}
I decay(I x) {
    I y = x/16, t = 1;
    for (int i=14; i>1; --i) t = 1-y*t/i;
    I v = 1-y*t;
    v.lo = std::max<Int>(0,v.lo-1);
    for (int i=0; i<4; ++i) v = v*v;
    return v;
}
int step = 0, leaf = 0, visited = 0;

// Polynomial in the functions h, p*z, z, p, q*z^2, q*z, q and 1.
struct Form {
    I H=0, PZ=0, Z=0, P=0, QZZ=0, QZ=0, Q=0, C=0;
    void add(I u, I x, I y, I a, I b, I c) {
        I m = 1-u;
        H = H+a*u;
        PZ = PZ+a+2*b*u;
        Z = Z-a*m;
        P = P+c-b*u*(x+y);
        QZZ = QZZ+b;
        QZ = QZ-b*(x+y);
        Q = Q+b*x*y;
        C = C+(2*b-2*a-c)*m;
    }
    void prove(I z, int weight, bool central, int depth=0) const {
        ++visited;
        bool right = z.lo>=0;
        I e = decay(right ? z : -z);
        I p = (right ? I(1) : e)/(1+e), q = e/((1+e)*(1+e));
        I h = (right ? z : I(0))+2*e/(2+e);
        I val = H*h + (PZ*z+P)*p + Z*z + ((QZZ*z+QZ)*z+Q)*q + C
                + weight*(I(1)/44-(central ? 1 : 0));
        if (val.lo>0) return;
        if (depth>35) {
            std::cerr << leaf << " z=" << double(z.lo)/unit << " value="
                      << double(val.lo)/unit << '\n';
            throw std::runtime_error("inconclusive");
        }
        Int mid = (z.lo+z.hi)/2;
        prove({z.lo,mid},weight,central,depth+1);
        prove({mid,z.hi},weight,central,depth+1);
    }
};

void cover(I u0, I u1, I t0, I t1) {
    char node = partition[step++];
    if (node=='u') {
        I mid = (u0+u1)/2;
        cover(u0,mid,t0,t1);
        cover(mid,u1,t0,t1);
    } else if (node=='t') {
        I mid = (t0+t1)/2;
        cover(u0,u1,t0,mid);
        cover(u0,u1,mid,t1);
    } else {
        if (node!='.' || leaf>=int(std::size(coefficients)))
            throw std::runtime_error("invalid partition");
        I us[] = {u0,u1}, ts[] = {t0,t1};
        Form forms[3][4];
        int weights[3][4] = {};
        // Multiply the bilinear multipliers by the (1,2) Bernstein form
        // of the three constraints. Accumulate unnormalized coefficients.
        for (int a=0; a<2; ++a) for (int b=0; b<2; ++b) {
            int k = 6*a+3*b;
            I A = decimal(coefficients[leaf][k]);
            I B = decimal(coefficients[leaf][k+1]);
            I C = decimal(coefficients[leaf][k+2]);
            for (int i=0; i<2; ++i) for (int j=0; j<2; ++j) for (int l=0; l<2; ++l) {
                forms[a+i][b+j+l].add(us[i],ts[j],ts[l],A,B,C);
                ++weights[a+i][b+j+l];
            }
        }
        I gap = I(2064)/1000;
        for (int i=0; i<3; ++i) for (int j=0; j<4; ++j) {
            auto f = forms[i][j];
            int w = weights[i][j];
            // Uniform lower bound on z <= -16.
            Int absP = std::max(-f.P.lo,f.P.hi);
            I tail = f.C-16*f.Z-(f.PZ+I(0,absP))/100000+I(w)/44;
            if (tail.lo<=0)
                throw std::runtime_error("left tail");
            f.prove({-16*unit,-gap.lo},w,false);
            f.prove({-gap.hi,0},w,true);
            f.prove({0,gap.hi},w,true);
            f.prove({gap.lo,16*unit},w,false);
        }
        ++leaf;
    }
}
int main() {
    cover(I(67)/1000,I(138)/1000,11,110);
    if (partition[step] || leaf!=int(std::size(coefficients)))
        throw std::runtime_error("unused data");
    std::cout << leaf << " rectangles, " << visited << " logit intervals\n";
}
