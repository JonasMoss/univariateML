module

public import Asymptotics.Families.BBinomGrowingFace
public import Asymptotics.Families.CMBGrowingExpansion
import all Asymptotics.Families.BBinomGrowingFace
import all Asymptotics.Families.BNBinomSeamDensity
import all Asymptotics.Families.GammaRatioSeam
import all Asymptotics.Special.Binet
import all UnivariateML.Family.Base8bBBinom
import all UnivariateML.Family.Discrete4BBinom
import Mathlib.Analysis.Calculus.FDeriv.Extend
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace ContDiff

namespace Asymptotics.GammaRatioSeam
noncomputable section

theorem seam_odd (t : ℝ) : Binet.seam (-t) = -Binet.seam t := by
  unfold Binet.seam Binet.transform
  have h : (fun u : ℝ ↦ exp (-u)*Binet.kernel (-t*u))=
      (fun u : ℝ ↦ exp (-u)*Binet.kernel (t*u)) := by
    funext u
    rw [neg_mul,Binet.kernel_even]
  rw [h]
  ring

theorem reflected_ratio {a z : ℝ} (ha : 0<a) (hz : a<z) :
    ratioExt a (-z⁻¹)=log (Gamma (z+1))-log (Gamma (z-a+1))-a*log z := by
  have hz0 : 0<z := ha.trans hz
  have hza : 0<z-a := sub_pos.mpr hz
  have harg : 0<1+a*(-z⁻¹) := by
    have h : a/z<1 := (div_lt_one hz0).mpr hz
    rw [div_eq_mul_inv] at h
    linarith [show a*(-z⁻¹)=-(a*z⁻¹) by ring]
  have hq : a*(-z⁻¹)≠0 := mul_ne_zero ha.ne' (neg_ne_zero.mpr (inv_ne_zero hz0.ne'))
  have he : (-z⁻¹)/(1+a*(-z⁻¹))=-(z-a)⁻¹ := by
    field_simp [hz0.ne',hza.ne']
    ring_nf
    calc
      _ = -(z-a)*(z-a)⁻¹ := by ring
      _ = -1 := by rw [neg_mul,mul_inv_cancel₀ hza.ne']
  have hlog : log (1+a*(-z⁻¹))=log (z-a)-log z := by
    rw [← log_div hza.ne' hz0.ne']
    congr 1
    field_simp
    ring
  have hrem1 := Binet.remainder_identity (inv_pos.mpr hz0)
  have hrem2 := Binet.remainder_identity (inv_pos.mpr hza)
  rw [inv_inv] at hrem1 hrem2
  unfold ratioExt
  rw [Binet.logQuot_formula hq,he,seam_odd,seam_odd,← hrem1,← hrem2,hlog]
  unfold Binet.remainder
  rw [Gamma_add_one hz0.ne',Gamma_add_one hza.ne',
    log_mul hz0.ne' (Gamma_pos_of_pos hz0).ne',log_mul hza.ne' (Gamma_pos_of_pos hza).ne']
  field_simp [ha.ne',hz0.ne']
  ring

end
end Asymptotics.GammaRatioSeam

namespace Asymptotics.BBinomGrowingFace
noncomputable section
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "W" => EuclideanSpace ℝ (Fin 3)
open DiscreteGrowingSizeFace

def denom (a : ℝ) (p : V) := p 0+(a-1)*p 1

def reflected (a : ℝ) (p : V) : W := !₂[a,(denom a p)⁻¹,-p 1/denom a p]

theorem reflected_truth (a q : ℝ) : reflected a (truth q)=BNBinomNegativeBinomialFace.truth a q⁻¹ := by
  ext i
  fin_cases i <;> simp [reflected,denom,truth,BNBinomNegativeBinomialFace.truth]

theorem physical_zero_gamma {N : ℕ} {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    UnivariateML.Discrete4BBinom.mass N 0 a b=
      (Gamma (b+a)/Gamma b)/(Gamma (b+(N:ℝ)+a)/Gamma (b+(N:ℝ))) := by
  have h := UnivariateML.Base8bBBinom.cell_zero_gamma (m:=N) ha hb
  -- Both existence-library mass definitions use the same rising products.
  change (N.choose 0:ℝ)* (∏ j∈Finset.range 0,(a+(j:ℝ)))*
    (∏ j∈Finset.range (N-0),(b+(j:ℝ)))/(∏ j∈Finset.range N,(a+b+(j:ℝ)))=_
  change (N.choose 0:ℝ)*((∏ j∈Finset.range 0,(a+(j:ℝ)))*
    (∏ j∈Finset.range (N-0),(b+(j:ℝ))))/(∏ j∈Finset.range N,(a+b+(j:ℝ)))=_ at h
  simpa using h

theorem reflected_zero {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) (hnear : p 1<p 0) :
    log (mass a 0 p)=BNBinomNegativeBinomialFace.seamZero (reflected a p) := by
  by_cases ht : p 1=0
  · rw [mass,if_pos ht,show reflected a p=nb a p by
      ext i; fin_cases i <;> simp [reflected,nb,denom,ht,BNBinomNegativeBinomialFace.truth]]
    exact BNBinomNegativeBinomialFace.seamZero_eq (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hp.1))
  · rcases hp.2 with h|⟨N,hN,h⟩
    · exact (ht h).elim
    have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
    let b := p 0*(N:ℝ)
    let z := b+a-1
    have hb1 : 1<b := by
      have he := (inv_lt_iff_one_lt_mul₀ hN0).mp (h ▸ hnear)
      simpa [b,mul_comm] using he
    have hz : a<z := by dsimp [z]; linarith
    have hzN : a<z+(N:ℝ) := by linarith
    have hz0 := ha.trans hz
    have hzN0 := ha.trans hzN
    have hd : denom a p=z/(N:ℝ) := by unfold denom; rw [h]; dsimp [z,b]; field_simp; ring
    have hD : 0<denom a p := hd ▸ div_pos hz0 hN0
    have he1 : (reflected a p) 0=a := rfl
    have he2 : (reflected a p) 1=(N:ℝ)/z := by
      change (denom a p)⁻¹=_
      rw [hd,inv_div]
    have he3 : (reflected a p) 2=-z⁻¹ := by
      change -p 1/denom a p=_
      rw [hd,h]
      field_simp [hN0.ne',hz0.ne']
    have he4 : (reflected a p) 2/(1+(reflected a p) 1)=-(z+(N:ℝ))⁻¹ := by
      rw [he2,he3]; field_simp [hz0.ne',hzN0.ne'] <;> ring
    have hlog : log (1+(N:ℝ)/z)=log (z+(N:ℝ))-log z := by
      rw [← log_div hzN0.ne' hz0.ne']
      congr 1
      field_simp <;> ring
    have hG {x : ℝ} (hx : 0<x) : Gamma x≠0 := (Gamma_pos_of_pos hx).ne'
    have hb : 0<b := zero_lt_one.trans hb1
    rw [finite_mass hN h,physical_zero_gamma ha hb]
    unfold BNBinomNegativeBinomialFace.seamZero
    rw [he4,he1,he2,he3,GammaRatioSeam.reflected_ratio ha hz,GammaRatioSeam.reflected_ratio ha hzN,hlog]
    rw [log_div (div_ne_zero (hG (by positivity)) (hG hb)) (div_ne_zero (hG (by positivity)) (hG (by positivity))),
      log_div (hG (by positivity)) (hG hb),log_div (hG (by positivity)) (hG (by positivity))]
    have e1 : z+1=b+a := by dsimp [z]; ring
    have e2 : z-a+1=b := by dsimp [z]; ring
    have e3 : z+(N:ℝ)+1=b+(N:ℝ)+a := by dsimp [z]; ring
    have e4 : z+(N:ℝ)-a+1=b+(N:ℝ) := by dsimp [z]; ring
    rw [e1,e2,e3,e4]
    ring

theorem denom_pos {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) (hnear : p 1<p 0) :
    0<denom a p := by
  have ht := lattice_nonneg hp.2
  unfold denom
  nlinarith [mul_nonneg ha.le ht]

theorem mass_positive_support {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) (k : ℕ) :
    0<mass a k p ↔ p 1*(k:ℝ)≤1 := by
  rcases hp.2 with ht|⟨N,hN,ht⟩
  · rw [mass,if_pos ht,ht,zero_mul]
    simp only [zero_le_one,iff_true]
    exact BNBinomNegativeBinomialFace.mass_pos (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hp.1)) k
  · have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
    rw [finite_mass hN ht,ht,← div_eq_inv_mul,div_le_one hN0]
    have hb := mul_pos hp.1 hN0
    constructor
    · intro h
      by_contra! hk
      have h' : N<k := by exact_mod_cast hk
      rw [cell_zero_beyond h'] at h
      exact lt_irrefl _ h
    · intro h
      exact UnivariateML.Discrete4BBinom.mass_pos (by exact_mod_cast h) ha hb

theorem log_step_phys {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) (j : ℕ)
    (hk : p 1*((j:ℝ)+1)≤1) :
    log (mass a (j+1) p)-log (mass a j p)=
      log (a+j)+log (1-p 1*j)-log (1+p 0-p 1*((j:ℝ)+1))-log ((j:ℝ)+1) := by
  have ht := lattice_nonneg hp.2
  have hj : p 1*(j:ℝ)≤1 := by nlinarith
  have hm := (mass_positive_support ha hp j).mpr hj
  have hm' := (mass_positive_support ha hp (j+1)).mpr (by simpa using hk)
  have hn : 0<1-p 1*j := by
    by_cases h : p 1=0
    · simp [h]
    · have hpos : 0<p 1 := lt_of_le_of_ne ht (Ne.symm h)
      nlinarith
  have hd : 0<1+p 0-p 1*((j:ℝ)+1) := by linarith [hp.1]
  have he : ((j:ℝ)+1)*mass a (j+1) p/mass a j p =
      (a+(j:ℝ))*(1-p 1*j)/(1+p 0-p 1*((j:ℝ)+1)) := by
    rcases hp.2 with h|⟨N,hN,h⟩
    · simpa [h] using face_step ha hp h j
    · have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
      rw [h,← div_eq_inv_mul,div_le_one hN0] at hk
      have hjN : j<N := by exact_mod_cast (show j+1≤N by exact_mod_cast hk)
      exact finite_step ha hp hN h hjN
  have he' : mass a (j+1) p=mass a j p*((a+(j:ℝ))*(1-p 1*j)/
      (1+p 0-p 1*((j:ℝ)+1))/((j:ℝ)+1)) := by
    field_simp [hm.ne',hd.ne',show (j:ℝ)+1≠0 by positivity] at he ⊢
    nlinarith only [he]
  rw [he',log_mul hm.ne' (by positivity),log_div (by positivity) (by positivity),
    log_div (mul_ne_zero (by positivity) hn.ne') hd.ne',log_mul (by positivity) hn.ne']
  ring

theorem reflected_step {a : ℝ} {p : V} (hd : 0<denom a p) (j : ℕ)
    (hn : 0<1-p 1*(j:ℝ)) (hD : 0<1+p 0-p 1*((j:ℝ)+1)) :
    BNBinomNegativeBinomialFace.seamStep j (reflected a p)=
      log (a+j)+log (1-p 1*j)-log (1+p 0-p 1*((j:ℝ)+1))-log ((j:ℝ)+1) := by
  unfold BNBinomNegativeBinomialFace.seamStep
  change log (a+j)+log ((denom a p)⁻¹+(-p 1/denom a p)*j)-
    log (1+(denom a p)⁻¹+(-p 1/denom a p)*(a+j))-log ((j:ℝ)+1)=_
  rw [show (denom a p)⁻¹+(-p 1/denom a p)*j=(1-p 1*j)/denom a p by field_simp; ring,
    show 1+(denom a p)⁻¹+(-p 1/denom a p)*(a+j)=(1+p 0-p 1*((j:ℝ)+1))/denom a p by
      field_simp; unfold denom; ring,
    log_div hn.ne' hd.ne',log_div hD.ne' hd.ne']
  ring

theorem reflected_log {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) (hnear : p 1<p 0) (k : ℕ)
    (hk : p 1*(k:ℝ)≤1) :
    log (mass a k p)=BNBinomNegativeBinomialFace.extLog k (reflected a p) := by
  induction k with
  | zero => simpa [BNBinomNegativeBinomialFace.extLog] using reflected_zero ha hp hnear
  | succ k ih =>
    rw [Nat.cast_succ] at hk
    have ht := lattice_nonneg hp.2
    have hk' : p 1*(k:ℝ)≤1 := by nlinarith
    have hn : 0<1-p 1*(k:ℝ) := by
      by_cases h : p 1=0
      · simp [h]
      · have hpos : 0<p 1 := lt_of_le_of_ne ht (Ne.symm h)
        nlinarith
    have hD : 0<1+p 0-p 1*((k:ℝ)+1) := by linarith [hp.1]
    have he := log_step_phys ha hp k hk
    rw [ih hk',← reflected_step (denom_pos ha hp hnear) k hn hD] at he
    unfold BNBinomNegativeBinomialFace.extLog at *
    rw [Finset.sum_range_succ]
    linarith

end
end Asymptotics.BBinomGrowingFace
end
