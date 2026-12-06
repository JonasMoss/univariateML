module

public import Asymptotics.Families.Disc2BNBinomPoissonZero
public import Asymptotics.Families.HyperLargePopulationChart
public import Asymptotics.Families.Disc2BBinomPoissonExpansion
import all Asymptotics.Families.Disc2BNBinomPoissonZero
import all Asymptotics.Families.HypergeometricCells3
import all UnivariateML.Family.Hypergeometric
import all UnivariateML.Family.MC2HyperExpansion
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.Disc2HyperPoissonZero
open Disc2BNBinomPoissonZero (mixed_bound fRem fRemD fRem_deriv fRemD_deriv lRem lRemD lRem_deriv lRemD_deriv)
open UnivariateML.Hypergeometric (mass Compatible)

noncomputable def F (z : ℝ) := (1+z)*log (1+z)

theorem mixed_f {x y : ℝ} (hx : 0≤x) (hy : 0≤y) :
    |F x+F y-F (x+y)+x*y*(1-(x+y)/2+(x^2+y^2)/3+x*y/2)|≤x*y*(x+y)^3 := by
  have H := mixed_bound hx hy (show 0≤(x+y)^3 by positivity)
    (f:=fun z ↦ fRem (-z)) (g:=fun z ↦ -fRemD (-z)) (d:=fun z ↦ (-z)^3/(1+z))
    (fun z hz ↦ by
      have H := (fRem_deriv (show -z<1 by linarith [hz.1])).comp z (hasDerivAt_id z).neg
      convert H using 1 <;> simp [Function.comp_def])
    (fun z hz ↦ by
      have H := ((fRemD_deriv (show -z<1 by linarith [hz.1])).comp z (hasDerivAt_id z).neg).neg
      convert H using 1 <;> first | rfl | (funext w; rfl) | (simp [Function.comp_def, Pi.neg_apply] <;> ring))
    (fun z hz ↦ by
      rw [abs_div,abs_pow,abs_neg,abs_of_nonneg hz.1,abs_of_pos (show 0<1+z by linarith [hz.1])]
      apply (div_le_iff₀ (show 0<1+z by linarith [hz.1])).mpr
      have H := pow_le_pow_left₀ hz.1 hz.2 3
      nlinarith [mul_nonneg (pow_nonneg (add_nonneg hx hy) 3) hz.1])
  convert H using 1
  · rw [← abs_neg]
    congr 1
    unfold fRem Disc2BNBinomPoissonZero.f Disc2BNBinomPoissonZero.poly F
    simp
    ring
  · ring

theorem mixed_log {x y : ℝ} (hx : 0≤x) (hy : 0≤y) :
    |log (1+x)+log (1+y)-log (1+x+y)-x*y|≤2*x*y*(x+y) := by
  have H := mixed_bound hx hy (show 0≤2*(x+y) by positivity)
    (f:=fun z ↦ lRem (-z)) (g:=fun z ↦ -lRemD (-z)) (d:=fun z ↦ 1-1/(1+z)^2)
    (fun z hz ↦ by
      have H := (lRem_deriv (show -z<1 by linarith [hz.1])).comp z (hasDerivAt_id z).neg
      convert H using 1 <;> simp [Function.comp_def])
    (fun z hz ↦ by
      have H := ((lRemD_deriv (show -z<1 by linarith [hz.1])).comp z (hasDerivAt_id z).neg).neg
      convert H using 1 <;> first | rfl | (funext w; rfl) | (simp [Function.comp_def, Pi.neg_apply] <;> ring))
    (fun z hz ↦ by
      have hD : 0<1+z := by linarith [hz.1]
      have hs : 1≤(1+z)^2 := by nlinarith [hz.1,sq_nonneg z]
      rw [abs_of_nonneg (sub_nonneg.mpr ((div_le_one (sq_pos_of_pos hD)).mpr hs))]
      rw [show 1-1/(1+z)^2=(2*z+z^2)/(1+z)^2 by field_simp [hD.ne']; ring]
      apply (div_le_iff₀ (sq_pos_of_pos hD)).mpr
      have H : 2*z+z^2≤2*z*(1+z)^2 := by
        nlinarith [sq_nonneg z,pow_nonneg hz.1 3]
      exact H.trans (mul_le_mul_of_nonneg_right (by linarith [hz.2]) (sq_nonneg _)))
  convert H using 1
  · rw [← abs_neg]
    congr 1
    unfold lRem
    rw [show 1+x+y=1+(x+y) by ring]
    simp
    ring
  · ring

theorem seam_close {C t z : ℝ} (hC : 0≤C)
    (h : ∀ a : ℝ,0≤a → |Binet.seam a-a/12|≤C*a^3)
    (ht : 0≤t) (hz : 0≤z) :
    |Binet.seam (t/(1+z))-t/12|≤C*t^3+t*z/12 := by
  have hD : 0<1+z := by positivity
  have h₀ : 0≤t/(1+z) := div_nonneg ht hD.le
  have h₁ : t/(1+z)≤t := (div_le_iff₀ hD).mpr (by nlinarith [mul_nonneg ht hz])
  have H := (h _ h₀).trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ h₀ h₁ 3) hC)
  have he : t/(1+z)/12-t/12= -(t*z)/(12*(1+z)) := by field_simp; ring
  have H' : |t/(1+z)/12-t/12|≤t*z/12 := by
    rw [he,abs_div,abs_neg,abs_of_nonneg (mul_nonneg ht hz),abs_of_pos (by positivity)]
    apply (div_le_iff₀ (show 0<12*(1+z) by positivity)).mpr
    nlinarith [mul_nonneg ht (sq_nonneg z)]
  have he' : Binet.seam (t/(1+z))-t/12=(Binet.seam (t/(1+z))-t/(1+z)/12)+(t/(1+z)/12-t/12) := by ring
  rw [he']
  exact (abs_add_le _ _).trans (add_le_add H H')

theorem seam_mix {C t x y : ℝ} (hC : 0≤C)
    (h : ∀ a : ℝ,0≤a → |Binet.seam a-a/12|≤C*a^3)
    (ht : 0≤t) (hx : 0≤x) (hy : 0≤y) :
    |Binet.seam (t/(1+x))+Binet.seam (t/(1+y))-Binet.seam (t/(1+x+y))-Binet.seam t|≤
      4*C*t^3+t*(x+y)/6 := by
  have Hx := seam_close hC h ht hx
  have Hy := seam_close hC h ht hy
  have Hxy := seam_close hC h ht (add_nonneg hx hy)
  have H0 := h t ht
  rw [show 1+(x+y)=1+x+y by ring] at Hxy
  let A := Binet.seam (t/(1+x))-t/12
  let B := Binet.seam (t/(1+y))-t/12
  let D := Binet.seam (t/(1+x+y))-t/12
  let E := Binet.seam t-t/12
  have he : Binet.seam (t/(1+x))+Binet.seam (t/(1+y))-Binet.seam (t/(1+x+y))-Binet.seam t=A+B-D-E := by unfold A B D E; ring
  rw [he]
  have H' : |A+B-D-E|≤|A|+|B|+|D|+|E| :=
    (abs_sub _ _).trans (add_le_add ((abs_sub _ _).trans (add_le_add (abs_add_le _ _) le_rfl)) le_rfl)
  dsimp [A,B,D,E] at H'
  linarith only [Hx,Hy,Hxy,H0,H']

/-- Exact gamma expression for the finite hypergeometric zero cell.
The Binet arguments are all growing with the spare population margin. -/
theorem zero_exact {K N d : ℕ} (hgap : K+d≤N) :
    let A := (N:ℝ)-K-d+1
    let x := (d:ℝ)/A
    let y := (K:ℝ)/A
    let t := A⁻¹
    log (mass K N d 0)=
      A*(F x+F y-F (x+y))-
      (log (1+x)+log (1+y)-log (1+x+y))/2+
      (Binet.seam (t/(1+x))+Binet.seam (t/(1+y))-Binet.seam (t/(1+x+y))-Binet.seam t) := by
  let A := (N:ℝ)-K-d+1
  let x := (d:ℝ)/A
  let y := (K:ℝ)/A
  let t := A⁻¹
  have hKN : K≤N := by omega
  have hdN : d≤N := by omega
  have hgap' : (K:ℝ)+d≤N := by exact_mod_cast hgap
  have hA : 0<A := by unfold A; linarith
  have hx : 0≤x := by unfold x; positivity
  have hy : 0≤y := by unfold y; positivity
  have hx' : 0<1+x := by positivity
  have hy' : 0<1+y := by positivity
  have hxy' : 0<1+x+y := by positivity
  have e₁ : A*(1+x)=((N-K:ℕ):ℝ)+1 := by
    rw [Nat.cast_sub hKN]
    unfold x
    field_simp [hA.ne']
    unfold A
    ring
  have e₂ : A*(1+y)=((N-d:ℕ):ℝ)+1 := by
    rw [Nat.cast_sub hdN]
    unfold y
    field_simp [hA.ne']
    unfold A
    ring
  have e₃ : A*(1+x+y)=(N:ℝ)+1 := by unfold x y; field_simp [hA.ne']; unfold A; ring
  have e₀ : A=((N-K-d:ℕ):ℝ)+1 := by unfold A; rw [Nat.cast_sub (by omega : d≤N-K),Nat.cast_sub hKN]
  have hΓ (z : ℝ) (hz : 0<z) :
      log (Gamma z)=(z-1/2)*log z-z+log (2*Real.pi)/2+Binet.seam z⁻¹ := by
    have H := Binet.remainder_identity (inv_pos.mpr hz)
    rw [inv_inv] at H
    unfold Binet.remainder at H
    linarith
  have hfac (j : ℕ) : (0:ℝ)<j.factorial := by positivity
  have hmass : mass K N d 0=( (N-K).factorial:ℝ)*((N-d).factorial:ℝ)/
      ((N.factorial:ℝ)*((N-K-d).factorial:ℝ)) := by
    rw [UnivariateML.Hypergeometric.mass,if_pos (show Compatible K N d 0 from ⟨hKN,hdN,by omega,by omega,by omega⟩)]
    simp
    field_simp (disch := positivity)
  rw [hmass,log_div (by positivity) (by positivity),log_mul (by positivity) (by positivity),log_mul (by positivity) (by positivity)]
  have he (j : ℕ) : log (j.factorial:ℝ)=log (Gamma ((j:ℝ)+1)) := by rw [Gamma_nat_eq_factorial]
  rw [he,he,he,he]
  change log (Gamma (((N-K:ℕ):ℝ)+1))+log (Gamma (((N-d:ℕ):ℝ)+1))-
    (log (Gamma ((N:ℝ)+1))+log (Gamma (((N-K-d:ℕ):ℝ)+1)))=
      A*(F x+F y-F (x+y))-(log (1+x)+log (1+y)-log (1+x+y))/2+
      (Binet.seam (t/(1+x))+Binet.seam (t/(1+y))-Binet.seam (t/(1+x+y))-Binet.seam t)
  conv_lhs => rw [← e₁,← e₂,← e₃,← e₀,hΓ _ (mul_pos hA hx'),hΓ _ (mul_pos hA hy'),
    hΓ _ (mul_pos hA hxy'),hΓ A hA,log_mul hA.ne' hx'.ne',log_mul hA.ne' hy'.ne',log_mul hA.ne' hxy'.ne']
  rw [show (A*(1+x))⁻¹=t/(1+x) by unfold t; field_simp,
    show (A*(1+y))⁻¹=t/(1+y) by unfold t; field_simp,
    show (A*(1+x+y))⁻¹=t/(1+x+y) by unfold t; field_simp]
  unfold F t
  rw [show 1+(x+y)=1+x+y by ring]
  ring

set_option maxHeartbeats 800000 in
theorem zero_expansion {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ K N d : ℕ,0<K → 0<d → K+d≤N →
      let M := (K:ℝ)*d/((N:ℝ)-K-d+1)
      let c := (K:ℝ)⁻¹+(d:ℝ)⁻¹
      M≤B → c≤1 → 
      |log (mass K N d 0)-Disc2BNBinomPoissonZero.zeroPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹)|≤D*c^3 := by
  obtain ⟨C,hC,hC'⟩ := Binet.seam_cubic_bound
  refine ⟨2*B^4+4*B^3+32*C*B^3+B^2,by positivity,?_⟩
  intro K N d hK hd hgap M c hM hc
  have hr : (0:ℝ)<K := by exact_mod_cast hK
  have hb : (0:ℝ)<d := by exact_mod_cast hd
  have hgap' : (K:ℝ)+d≤N := by exact_mod_cast hgap
  let A := (N:ℝ)-K-d+1
  let x := (d:ℝ)/A
  let y := (K:ℝ)/A
  let t := A⁻¹
  let w := (K:ℝ)⁻¹*(d:ℝ)⁻¹
  have hA : 0<A := by unfold A; linarith
  have hM0 : 0<M := by change 0<(K:ℝ)*d/A; positivity
  have hx : 0≤x := by unfold x; positivity
  have hy : 0≤y := by unfold y; positivity
  have hc0 : 0<c := by unfold c; positivity
  have ht : 0≤t := by unfold t; positivity
  have hw : 0≤w := by unfold w; positivity
  have hx' : x=M*(K:ℝ)⁻¹ := by unfold x M A; field_simp
  have hy' : y=M*(d:ℝ)⁻¹ := by unfold y M A; field_simp
  have hsum : x+y=M*c := by unfold c; rw [hx',hy']; ring
  have hprod : x*y=M^2*w := by rw [hx',hy']; unfold w; ring
  have hAM : A*x*y=M := by change A*((d:ℝ)/A)*((K:ℝ)/A)=(K:ℝ)*d/A; field_simp [hA.ne'] <;> ring
  have ht' : t=M*w := by unfold t M w A; field_simp
  have hwc : w≤c^2 := by unfold w c; nlinarith [sq_nonneg (K:ℝ)⁻¹,sq_nonneg (d:ℝ)⁻¹,hw]
  have hX := mixed_f hx hy
  have hL := mixed_log hx hy
  have hS := seam_mix hC hC' ht hx hy
  have hX' : |A*(F x+F y-F (x+y)+x*y*(1-(x+y)/2+(x^2+y^2)/3+x*y/2))|≤
      2*M*(x+y)^3 := by
    rw [abs_mul,abs_of_pos hA]
    have H := mul_le_mul_of_nonneg_left hX hA.le
    calc
      _≤A*(2*x*y*(x+y)^3) := H.trans (by nlinarith [mul_nonneg hA.le (mul_nonneg (mul_nonneg hx hy) (pow_nonneg (add_nonneg hx hy) 3))])
      _=2*M*(x+y)^3 := by rw [← hAM]; ring
  have he : Disc2BNBinomPoissonZero.zeroPoly M (-c) w= -A*x*y*(1-(x+y)/2+(x^2+y^2)/3+x*y/2)-x*y/2 := by
    rw [show -A*x*y= -(A*x*y) by ring,hAM,show x^2+y^2=(x+y)^2-2*(x*y) by ring,hprod,hsum]
    unfold Disc2BNBinomPoissonZero.zeroPoly
    ring
  have hz := zero_exact hgap
  change log (mass K N d 0)=
    A*(F x+F y-F (x+y))-(log (1+x)+log (1+y)-log (1+x+y))/2+
      (Binet.seam (t/(1+x))+Binet.seam (t/(1+y))-Binet.seam (t/(1+x+y))-Binet.seam t) at hz
  rw [hz,show (K:ℝ)⁻¹*(d:ℝ)⁻¹=w from rfl,he]
  let X := A*(F x+F y-F (x+y)+x*y*(1-(x+y)/2+(x^2+y^2)/3+x*y/2))
  let L := -(log (1+x)+log (1+y)-log (1+x+y)-x*y)/2
  let S := Binet.seam (t/(1+x))+Binet.seam (t/(1+y))-Binet.seam (t/(1+x+y))-Binet.seam t
  have he' : A*(F x+F y-F (x+y))-(log (1+x)+log (1+y)-log (1+x+y))/2+S-
    (-A*x*y*(1-(x+y)/2+(x^2+y^2)/3+x*y/2)-x*y/2)=X+L+S := by unfold X L; ring
  change |A*(F x+F y-F (x+y))-(log (1+x)+log (1+y)-log (1+x+y))/2+S-
    (-A*x*y*(1-(x+y)/2+(x^2+y^2)/3+x*y/2)-x*y/2)|≤_
  rw [he']
  have hL' : |L|≤4*x*y*(x+y) := by
    unfold L
    rw [abs_div,abs_neg,abs_of_pos (by norm_num : (0:ℝ)<2)]
    have H := mul_nonneg (mul_nonneg hx hy) (add_nonneg hx hy)
    linarith only [hL,H]
  have H : |X+L+S|≤2*M*(x+y)^3+4*x*y*(x+y)+32*C*t^3+t*(x+y)/3 := by
    have H := (abs_add_le (X+L) S).trans (add_le_add (abs_add_le X L) le_rfl)
    change |X|≤2*M*(x+y)^3 at hX'
    change |S|≤4*C*t^3+t*(x+y)/6 at hS
    linarith only [H,hX',hL',hS, mul_nonneg hC (pow_nonneg ht 3),mul_nonneg ht (add_nonneg hx hy)]
  apply H.trans
  rw [show 4*x*y=4*(x*y) by ring,hsum,hprod,ht']
  have h1 : 2*M*(M*c)^3≤2*B^4*c^3 := by
    rw [show 2*M*(M*c)^3=2*M^4*c^3 by ring]
    exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hM0.le hM 4) (by norm_num)) (by positivity)
  have h2 : 4*(M^2*w)*(M*c)≤4*B^3*c^3 := by
    calc
      _ = 4*M^3*(w*c) := by ring
      _ ≤ 4*B^3*(c^2*c) := mul_le_mul
        (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hM0.le hM 3) (by norm_num))
        (mul_le_mul_of_nonneg_right hwc hc0.le) (by positivity) (by positivity)
      _ = _ := by ring
  have hw' : w≤c := hwc.trans (by nlinarith [mul_nonneg hc0.le (sub_nonneg.mpr hc)])
  have h3 : 32*C*(M*w)^3≤32*C*B^3*c^3 := by
    rw [mul_pow]
    have H := mul_le_mul (pow_le_pow_left₀ hM0.le hM 3) (pow_le_pow_left₀ hw hw' 3) (by positivity) (by positivity)
    have H' := mul_le_mul_of_nonneg_left H (show 0≤32*C by positivity)
    linarith only [H']
  have h4 : M*w*(M*c)/3≤B^2*c^3 := by
    have H := mul_le_mul (pow_le_pow_left₀ hM0.le hM 2) (mul_le_mul_of_nonneg_right hwc hc0.le) (by positivity) (by positivity)
    have H' := mul_nonneg (sq_nonneg M) (mul_nonneg hw hc0.le)
    nlinarith only [H,H']
  linarith only [h1,h2,h3,h4]



/-- The exact adjacent log ratio and signed quadratic expansion on the
count collar. Outside the collar the one-sided bound remains valid. -/
theorem step_exact {K N d j : ℕ} (hgap : K+d≤N) (hj : j<d) (hK : j<K) :
    let M := (K:ℝ)*d/((N:ℝ)-K-d+1)
    log (mass K N d (j+1))-log (mass K N d j)=
      log M-log ((j:ℝ)+1)+log (1-j*(K:ℝ)⁻¹)+log (1-j*(d:ℝ)⁻¹)-
        log (1+j*M*(K:ℝ)⁻¹*(d:ℝ)⁻¹) := by
  let M := (K:ℝ)*d/((N:ℝ)-K-d+1)
  have hKr : (0:ℝ)<K := by exact_mod_cast (show 0<K by omega)
  have hdr : (0:ℝ)<d := by exact_mod_cast (show 0<d by omega)
  have hgap' : (K:ℝ)+d≤N := by exact_mod_cast hgap
  have hA : 0<(N:ℝ)-K-d+1 := by linarith
  have hM : 0<M := by unfold M; positivity
  have h0 : 0<mass K N d j := UnivariateML.Hypergeometric.mass_pos ⟨by omega,by omega,by omega,by omega,by omega⟩
  have h1 : 0<mass K N d (j+1) := UnivariateML.Hypergeometric.mass_pos ⟨by omega,by omega,by omega,by omega,by omega⟩
  have hx : 0<1-(j:ℝ)*(K:ℝ)⁻¹ := by
    rw [← div_eq_mul_inv,show 1-(j:ℝ)/(K:ℝ)=((K:ℝ)-j)/K by field_simp <;> ring]
    exact div_pos (sub_pos.mpr (by exact_mod_cast hK)) hKr
  have hy : 0<1-(j:ℝ)*(d:ℝ)⁻¹ := by
    rw [← div_eq_mul_inv,show 1-(j:ℝ)/(d:ℝ)=((d:ℝ)-j)/d by field_simp <;> ring]
    exact div_pos (sub_pos.mpr (by exact_mod_cast hj)) hdr
  have hz : 0<1+(j:ℝ)*M*(K:ℝ)⁻¹*(d:ℝ)⁻¹ := by positivity
  have H := HyperLargePopulationChart.poissonStep_actual hgap hj hK
  have H' := congrArg log H
  change log (((j:ℝ)+1)*(mass K N d (j+1)/mass K N d j))=
    log (M*(1-j*(K:ℝ)⁻¹)*(1-j*(d:ℝ)⁻¹)/(1+j*M*(K:ℝ)⁻¹*(d:ℝ)⁻¹)) at H'
  rw [log_mul (by positivity) (by positivity),log_div h1.ne' h0.ne',
    log_div (by positivity) hz.ne',log_mul (by positivity) hy.ne',log_mul hM.ne' hx.ne'] at H'
  linarith only [H']

theorem step_expansion {M u v B : ℝ} (hM : 0<M) (hMB : M≤B) (hu : 0≤u) (hv : 0≤v)
    (hc : u+v≤1) (j : ℕ) (hcollar : (j:ℝ)*(u+v)≤1/2) :
    |log M-log ((j:ℝ)+1)+log (1-j*u)+log (1-j*v)-log (1+j*M*u*v)-
      Disc2BNBinomPoissonZero.stepPoly M (-(u+v)) (u*v) j|≤
      ((j:ℝ)^3*(12+B^3)/3+(j:ℝ)^2*B^2/2)*(u+v)^3 := by
  let c := u+v
  let w := u*v
  let a := (j:ℝ)*u
  let b := (j:ℝ)*v
  let d := (j:ℝ)*M*w
  let R (t : ℝ) := log (1+t)-t+t^2/2
  have hc0 : 0≤c := add_nonneg hu hv
  have hw : 0≤w := mul_nonneg hu hv
  have hwc : w≤c^2 := by unfold c w; nlinarith [sq_nonneg u,sq_nonneg v,hw]
  have hw1 : w≤c := hwc.trans (by dsimp [c]; nlinarith [mul_nonneg hc0 (sub_nonneg.mpr hc)])
  have hw2 : w^2≤c^3 := by
    have H := pow_le_pow_left₀ hw hwc 2
    have H' := mul_le_mul_of_nonneg_left hc (pow_nonneg hc0 3)
    change c≤1 at hc
    calc
      _ ≤ (c^2)^2 := H
      _ = c^3*c := by ring
      _ ≤ _ := by nlinarith only [H']
  have ha : 0≤a := by unfold a; positivity
  have hb : 0≤b := by unfold b; positivity
  have hd : 0≤d := by unfold d; positivity
  have hac : a≤1/2 := by
    apply le_trans _ hcollar
    unfold a
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right hv) (by positivity)
  have hbc : b≤1/2 := by
    apply le_trans _ hcollar
    unfold b
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_left hu) (by positivity)
  have hRa := Disc2BBinomPoissonExpansion.log_remainder (x:= -a) (by rw [abs_neg,abs_of_nonneg ha]; exact hac)
  have hRb := Disc2BBinomPoissonExpansion.log_remainder (x:= -b) (by rw [abs_neg,abs_of_nonneg hb]; exact hbc)
  have hRd := Face.NBinom.log_quadratic_remainder hd
  have he : log M-log ((j:ℝ)+1)+log (1-j*u)+log (1-j*v)-log (1+j*M*u*v)-
      Disc2BNBinomPoissonZero.stepPoly M (-(u+v)) (u*v) j=R (-a)+R (-b)-R d+d^2/2 := by
    unfold R a b d w Disc2BNBinomPoissonZero.stepPoly
    ring
  rw [he]
  have hA : |R (-a)|≤2*a^3 := by simpa only [R,abs_neg,abs_of_nonneg ha] using hRa
  have hB : |R (-b)|≤2*b^3 := by simpa only [R,abs_neg,abs_of_nonneg hb] using hRb
  have hD : |R d|≤d^3/3 := by rw [abs_of_nonneg hRd.1]; exact hRd.2
  have H : |R (-a)+R (-b)-R d+d^2/2|≤2*a^3+2*b^3+d^3/3+d^2/2 := by
    have H := (abs_add_le (R (-a)+R (-b)-R d) (d^2/2)).trans
      (add_le_add ((abs_sub _ _).trans (add_le_add (abs_add_le _ _) le_rfl)) le_rfl)
    rw [abs_of_nonneg (by positivity : 0≤d^2/2)] at H
    linarith only [H,hA,hB,hD]
  apply H.trans
  have hB0 : 0<B := hM.trans_le hMB
  have hA' : a^3≤(j:ℝ)^3*c^3 := by unfold a; rw [mul_pow]; gcongr <;> dsimp [c] <;> linarith
  have hB' : b^3≤(j:ℝ)^3*c^3 := by unfold b; rw [mul_pow]; gcongr <;> dsimp [c] <;> linarith
  have hD' : d^3≤(j:ℝ)^3*B^3*c^3 := by unfold d; rw [mul_pow,mul_pow]; gcongr
  have hD'' : d^2≤(j:ℝ)^2*B^2*c^3 := by unfold d; rw [mul_pow,mul_pow]; gcongr
  change _≤_ *c^3
  linarith only [hA',hB',hD',hD'']



/-- Normalized hypergeometric expansion on the growing count collar.
The cubic bound is uniform in the imbalance of the two margins. -/
theorem cell_expansion {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ K N d : ℕ,0<K → 0<d → K+d≤N →
      let M := (K:ℝ)*d/((N:ℝ)-K-d+1)
      let c := (K:ℝ)⁻¹+(d:ℝ)⁻¹
      M≤B → c≤1 → ∀ k : ℕ,k≤K → k≤d → (k:ℝ)*c≤1/2 →
      |log (mass K N d k)-Disc2BNBinomPoissonZero.cellPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) k|≤
        (D+((k:ℝ)^4*(12+B^3)/3+(k:ℝ)^3*B^2/2))*c^3 := by
  obtain ⟨D,hD,hZ⟩ := zero_expansion hB
  refine ⟨D,hD,?_⟩
  intro K N d hK hd hgap M c hM hc k hkK hkd hcollar
  have hKr : (0:ℝ)<K := by exact_mod_cast hK
  have hdr : (0:ℝ)<d := by exact_mod_cast hd
  have hgap' : (K:ℝ)+d≤N := by exact_mod_cast hgap
  have hA : 0<(N:ℝ)-K-d+1 := by linarith
  have hM0 : 0<M := by unfold M; positivity
  have hc0 : 0≤c := by unfold c; positivity
  have hzero := hZ K N d hK hd hgap hM hc
  let S (j : ℕ) := log (mass K N d (j+1))-log (mass K N d j)
  have hsum : log (mass K N d k)=log (mass K N d 0)+∑ j∈Finset.range k,S j := by
    induction k with
    | zero => simp
    | succ k ih =>
      rw [Finset.sum_range_succ,← add_assoc,← ih (by omega) (by omega) (by
        apply le_trans _ hcollar
        apply mul_le_mul_of_nonneg_right _ hc0
        exact_mod_cast Nat.le_succ k)]
      unfold S
      ring
  rw [hsum]
  unfold Disc2BNBinomPoissonZero.cellPoly
  rw [show log (mass K N d 0)+∑ j∈Finset.range k,S j-
      (Disc2BNBinomPoissonZero.zeroPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹)+
        ∑ j∈Finset.range k,Disc2BNBinomPoissonZero.stepPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) j)=
      (log (mass K N d 0)-Disc2BNBinomPoissonZero.zeroPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹))+
      ∑ j∈Finset.range k,(S j-Disc2BNBinomPoissonZero.stepPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) j) by
        conv_rhs => rw [Finset.sum_sub_distrib]
        ring]
  refine (abs_add_le _ _).trans ((add_le_add hzero (show
    |∑ j∈Finset.range k,(S j-Disc2BNBinomPoissonZero.stepPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) j)|≤
      ((k:ℝ)^4*(12+B^3)/3+(k:ℝ)^3*B^2/2)*c^3 from ?_)).trans_eq (by ring))
  calc
    _ ≤ ∑ j∈Finset.range k,|S j-Disc2BNBinomPoissonZero.stepPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) j| := Finset.abs_sum_le_sum_abs _ _
    _ ≤ ∑ j∈Finset.range k,(((j:ℝ)^3*(12+B^3)/3+(j:ℝ)^2*B^2/2)*c^3) := by
      apply Finset.sum_le_sum
      intro j hj
      have hj' := Finset.mem_range.mp hj
      have H : (j:ℝ)*c≤1/2 := (mul_le_mul_of_nonneg_right (by exact_mod_cast hj'.le) hc0).trans hcollar
      unfold S
      rw [step_exact hgap (by omega) (by omega)]
      exact step_expansion hM0 hM (inv_nonneg.mpr hKr.le) (inv_nonneg.mpr hdr.le) hc j H
    _ ≤ ∑ _j∈Finset.range k,(((k:ℝ)^3*(12+B^3)/3+(k:ℝ)^2*B^2/2)*c^3) := by
      apply Finset.sum_le_sum
      intro j hj
      have H : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
      gcongr
    _ = _ := by simp; ring



/-- Unlike the absolute remainder, the upper remainder holds throughout
the finite support, even for counts immediately adjacent to an endpoint. -/
theorem step_upper {M u v B : ℝ} (hM : 0<M) (hMB : M≤B) (hu : 0≤u) (hv : 0≤v)
    (hc : u+v≤1) (j : ℕ) (ha : (j:ℝ)*u<1) (hb : (j:ℝ)*v<1) :
    log M-log ((j:ℝ)+1)+log (1-j*u)+log (1-j*v)-log (1+j*M*u*v)-
      Disc2BNBinomPoissonZero.stepPoly M (-(u+v)) (u*v) j≤
        ((j:ℝ)^2*B^2/2)*(u+v)^3 := by
  let c := u+v
  let w := u*v
  let a := (j:ℝ)*u
  let b := (j:ℝ)*v
  let d := (j:ℝ)*M*w
  have hc0 : 0≤c := add_nonneg hu hv
  have hw : 0≤w := mul_nonneg hu hv
  have hwc : w≤c^2 := by unfold c w; nlinarith [sq_nonneg u,sq_nonneg v,hw]
  have hw2 : w^2≤c^3 := by
    calc
      _≤(c^2)^2 := pow_le_pow_left₀ hw hwc 2
      _=c^3*c := by ring
      _≤_ := by simpa using mul_le_mul_of_nonneg_left hc (pow_nonneg hc0 3)
  have ha0 : 0≤a := by unfold a; positivity
  have hb0 : 0≤b := by unfold b; positivity
  have hd0 : 0≤d := by unfold d; positivity
  have hA := UnivariateML.MC2HyperExpansion.log_one_sub_le_cubic (show a∈Ico 0 1 from ⟨ha0,ha⟩)
  have hB := UnivariateML.MC2HyperExpansion.log_one_sub_le_cubic (show b∈Ico 0 1 from ⟨hb0,hb⟩)
  have hD := (Face.NBinom.log_quadratic_remainder hd0).1
  have he : log M-log ((j:ℝ)+1)+log (1-j*u)+log (1-j*v)-log (1+j*M*u*v)-
      Disc2BNBinomPoissonZero.stepPoly M (-(u+v)) (u*v) j=
      (log (1-a)+a+a^2/2)+(log (1-b)+b+b^2/2)-(log (1+d)-d+d^2/2)+d^2/2 := by
    unfold a b d w Disc2BNBinomPoissonZero.stepPoly
    ring
  rw [he]
  have H : d^2≤(j:ℝ)^2*B^2*c^3 := by unfold d; rw [mul_pow,mul_pow]; gcongr
  linarith only [hA,hB,hD,H,pow_nonneg ha0 3,pow_nonneg hb0 3]

theorem cell_upper {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ K N d : ℕ,0<K → 0<d → K+d≤N →
      let M := (K:ℝ)*d/((N:ℝ)-K-d+1)
      let c := (K:ℝ)⁻¹+(d:ℝ)⁻¹
      M≤B → c≤1 → ∀ k : ℕ,k≤K → k≤d →
      log (mass K N d k)-Disc2BNBinomPoissonZero.cellPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) k≤
        (D+((k:ℝ)^3*B^2/2))*c^3 := by
  obtain ⟨D,hD,hZ⟩ := zero_expansion hB
  refine ⟨D,hD,?_⟩
  intro K N d hK hd hgap M c hM hc k hkK hkd
  have hKr : (0:ℝ)<K := by exact_mod_cast hK
  have hdr : (0:ℝ)<d := by exact_mod_cast hd
  have hgap' : (K:ℝ)+d≤N := by exact_mod_cast hgap
  have hA : 0<(N:ℝ)-K-d+1 := by linarith
  have hM0 : 0<M := by unfold M; positivity
  have hc0 : 0≤c := by unfold c; positivity
  have hzero := (abs_le.mp (hZ K N d hK hd hgap hM hc)).2
  let S (j : ℕ) := log (mass K N d (j+1))-log (mass K N d j)
  have hsum : log (mass K N d k)=log (mass K N d 0)+∑ j∈Finset.range k,S j := by
    induction k with
    | zero => simp
    | succ k ih =>
      rw [Finset.sum_range_succ,← add_assoc,← ih (by omega) (by omega)]
      unfold S
      ring
  rw [hsum]
  unfold Disc2BNBinomPoissonZero.cellPoly
  rw [show log (mass K N d 0)+∑ j∈Finset.range k,S j-
      (Disc2BNBinomPoissonZero.zeroPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹)+
        ∑ j∈Finset.range k,Disc2BNBinomPoissonZero.stepPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) j)=
      (log (mass K N d 0)-Disc2BNBinomPoissonZero.zeroPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹))+
      ∑ j∈Finset.range k,(S j-Disc2BNBinomPoissonZero.stepPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) j) by
        conv_rhs => rw [Finset.sum_sub_distrib]
        ring]
  refine (add_le_add hzero (show
    (∑ j∈Finset.range k,(S j-Disc2BNBinomPoissonZero.stepPoly M (-c) ((K:ℝ)⁻¹*(d:ℝ)⁻¹) j))≤
      ((k:ℝ)^3*B^2/2)*c^3 from ?_)).trans_eq (by ring)
  calc
    _ ≤ ∑ j∈Finset.range k,(((j:ℝ)^2*B^2/2)*c^3) := by
      apply Finset.sum_le_sum
      intro j hj
      have hj' := Finset.mem_range.mp hj
      have hJ₁ : (j:ℝ)*(K:ℝ)⁻¹<1 := by rw [← div_eq_mul_inv,div_lt_one hKr]; exact_mod_cast hj'.trans_le hkK
      have hJ₂ : (j:ℝ)*(d:ℝ)⁻¹<1 := by rw [← div_eq_mul_inv,div_lt_one hdr]; exact_mod_cast hj'.trans_le hkd
      unfold S
      rw [step_exact hgap (by omega) (by omega)]
      exact step_upper hM0 hM (inv_nonneg.mpr hKr.le) (inv_nonneg.mpr hdr.le) hc j hJ₁ hJ₂
    _ ≤ ∑ _j∈Finset.range k,(((k:ℝ)^2*B^2/2)*c^3) := by
      apply Finset.sum_le_sum
      intro j hj
      have H : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
      gcongr
    _ = _ := by simp; ring


#print axioms cell_upper
#print axioms cell_expansion
#print axioms step_exact
#print axioms step_expansion
#print axioms zero_expansion
#print axioms zero_exact
#print axioms mixed_f
end Asymptotics.Disc2HyperPoissonZero
end
