module

public import Asymptotics.Families.BNBinomPoissonCorner
public import Asymptotics.Special.Binet
public import Asymptotics.Families.Disc2PoissonScores
import all Asymptotics.Face.NBinomUnconditional
import all Asymptotics.Families.RateupHyperFaceScore
import all Asymptotics.Families.BNBinomOrdered
import all UnivariateML.Family.Base8bBNBinom
import all Asymptotics.Special.Binet
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.Disc2BNBinomPoissonZero

/-- Bounding a mixed difference through a second derivative keeps its
factor xy, even for arbitrarily uneven rates of escape. -/
theorem mixed_bound {f g d : ℝ→ℝ} {x y K : ℝ} (hx : 0≤x) (hy : 0≤y) (hK : 0≤K)
    (hf : ∀ z∈Icc (0:ℝ) (x+y),HasDerivAt f (g z) z)
    (hg : ∀ z∈Icc (0:ℝ) (x+y),HasDerivAt g (d z) z)
    (hd : ∀ z∈Icc (0:ℝ) (x+y),|d z|≤K) :
    |f (x+y)-f x-f y+f 0|≤K*x*y := by
  let F (z : ℝ) := f (x+z)-f z
  have hF (z : ℝ) (hz : z∈Icc (0:ℝ) y) : HasDerivAt F (g (x+z)-g z) z := by
    have h1 := hf (x+z) ⟨by linarith [hz.1],by linarith [hz.2]⟩
    have h2 := hf z ⟨hz.1,by linarith [hz.2]⟩
    have h := (h1.comp z ((hasDerivAt_id z).const_add x)).sub h2
    convert h using 1
    · ext w; simp [F,add_comm]
    · simp [add_comm]
  have hG (z : ℝ) (hz : z∈Icc (0:ℝ) y) : |g (x+z)-g z|≤K*x := by
    let I := Icc z (x+z)
    have hsub : I⊆Icc (0:ℝ) (x+y) := by intro w hw; exact ⟨hz.1.trans hw.1,by linarith [hw.2,hz.2]⟩
    have H := Convex.norm_image_sub_le_of_norm_deriv_le
      (f:=g) (s:=I) (C:=K)
      (fun w hw ↦ (hg w (hsub hw)).differentiableAt)
      (fun w hw ↦ by rw [(hg w (hsub hw)).deriv,Real.norm_eq_abs]; exact hd w (hsub hw))
      (convex_Icc _ _) (show z∈I from ⟨le_rfl,by linarith⟩)
      (show x+z∈I from ⟨by linarith,le_rfl⟩)
    rw [Real.norm_eq_abs,Real.norm_eq_abs,add_sub_cancel_right,abs_of_nonneg hx] at H
    exact H
  have H := Convex.norm_image_sub_le_of_norm_deriv_le
    (f:=F) (s:=Icc (0:ℝ) y) (C:=K*x)
    (fun z hz ↦ (hF z hz).differentiableAt)
    (fun z hz ↦ by rw [(hF z hz).deriv,Real.norm_eq_abs]; exact hG z hz)
    (convex_Icc _ _) (show (0:ℝ)∈Icc 0 y from ⟨le_rfl,hy⟩)
    (show y∈Icc 0 y from ⟨hy,le_rfl⟩)
  rw [Real.norm_eq_abs,Real.norm_eq_abs,sub_zero,abs_of_nonneg hy] at H
  convert H using 1
  congr 1
  unfold F
  rw [add_zero]
  ring

noncomputable def f (z : ℝ) := (1-z)*log (1-z)
noncomputable def poly (z : ℝ) := -z+z^2/2+z^3/6+z^4/12
noncomputable def fRem (z : ℝ) := f z-poly z
noncomputable def fRemD (z : ℝ) := -log (1-z)-1-(-1+z+z^2/2+z^3/3)

theorem fRem_deriv {z : ℝ} (hz : z<1) : HasDerivAt fRem (fRemD z) z := by
  have h := (hasDerivAt_id z).const_sub 1
  have H := h.mul (h.log (sub_pos.mpr hz).ne')
  have hp := (((((hasDerivAt_id z).neg).add (((hasDerivAt_id z).pow 2).div_const 2)).add
    (((hasDerivAt_id z).pow 3).div_const 6)).add (((hasDerivAt_id z).pow 4).div_const 12))
  convert H.sub hp using 1
  · rfl
  · unfold fRemD
    simp
    field_simp [(sub_pos.mpr hz).ne']
    <;> ring

theorem fRemD_deriv {z : ℝ} (hz : z<1) :
    HasDerivAt fRemD (z^3/(1-z)) z := by
  have h := (hasDerivAt_id z).const_sub 1
  have H := ((h.log (sub_pos.mpr hz).ne').neg).sub_const 1
  have hp := (((hasDerivAt_id z).const_add (-1)).add (((hasDerivAt_id z).pow 2).div_const 2)).add
    (((hasDerivAt_id z).pow 3).div_const 3)
  convert H.sub hp using 1
  · rfl
  · simp
    field_simp [(sub_pos.mpr hz).ne']
    <;> ring

theorem mixed_f {x y : ℝ} (hx : 0≤x) (hy : 0≤y) (hxy : x+y≤1/2) :
    |f x+f y-f (x+y) + x*y*(1+(x+y)/2+(x^2+y^2)/3+x*y/2)|≤
      2*x*y*(x+y)^3 := by
  have H := mixed_bound hx hy (show 0≤2*(x+y)^3 by positivity)
    (f:=fRem) (g:=fRemD) (d:=fun z ↦ z^3/(1-z))
    (fun z hz ↦ fRem_deriv (by linarith [hz.2])) (fun z hz ↦ fRemD_deriv (by linarith [hz.2]))
    (fun z hz ↦ by
      rw [abs_of_nonneg (by positivity [hz.1,show 0<1-z by linarith [hz.2]])]
      apply (div_le_iff₀ (show 0<1-z by linarith [hz.2])).mpr
      have h1 := pow_le_pow_left₀ hz.1 hz.2 3
      have h2 := mul_le_mul_of_nonneg_left (show (1:ℝ)≤2*(1-z) by linarith [hz.2]) (show 0≤(x+y)^3 by positivity)
      nlinarith)
  convert H using 1
  · rw [← abs_neg]
    congr 1
    unfold fRem f poly
    simp
    ring
  · ring

noncomputable def lRem (z : ℝ) := log (1-z)+z+z^2/2
noncomputable def lRemD (z : ℝ) := -1/(1-z)+1+z

theorem lRem_deriv {z : ℝ} (hz : z<1) : HasDerivAt lRem (lRemD z) z := by
  have h := (hasDerivAt_id z).const_sub 1
  convert (((h.log (sub_pos.mpr hz).ne').add (hasDerivAt_id z)).add
    (((hasDerivAt_id z).pow 2).div_const 2)) using 1
  · rfl
  · simp [lRemD] <;> ring

theorem lRemD_deriv {z : ℝ} (hz : z<1) :
    HasDerivAt lRemD (1-1/(1-z)^2) z := by
  have H := (((hasDerivAt_id z).const_sub 1).inv (sub_pos.mpr hz).ne').neg
  convert ((H.add_const 1).add (hasDerivAt_id z)) using 1
  · ext w; simp [lRemD,div_eq_mul_inv] <;> ring
  · simp; ring

theorem mixed_log {x y : ℝ} (hx : 0≤x) (hy : 0≤y) (hxy : x+y≤1/2) :
    |log (1-x)+log (1-y)-log (1-x-y)-x*y|≤8*x*y*(x+y) := by
  have H := mixed_bound hx hy (show 0≤8*(x+y) by positivity)
    (f:=lRem) (g:=lRemD) (d:=fun z ↦ 1-1/(1-z)^2)
    (fun z hz ↦ lRem_deriv (by linarith [hz.2])) (fun z hz ↦ lRemD_deriv (by linarith [hz.2]))
    (fun z hz ↦ by
      have hz' : 0<1-z := by linarith [hz.2]
      have hz1 : 1-z≤1 := by linarith [hz.1]
      have hsq : (1-z)^2≤1 := by nlinarith [mul_nonneg hz'.le hz.1,sq_nonneg z]
      rw [abs_of_nonpos (sub_nonpos.mpr ((le_div_iff₀ (sq_pos_of_pos hz')).mpr (by simpa using hsq))),neg_sub]
      have H : (1-z)^2≥1/4 := by nlinarith [sq_nonneg (1-z-1/2),hz.2]
      have H' := mul_le_mul_of_nonneg_left H (show 0≤8*(x+y) by positivity)
      rw [show 1/(1-z)^2-1=(2*z-z^2)/(1-z)^2 by field_simp [hz'.ne']; ring]
      apply (div_le_iff₀ (sq_pos_of_pos hz')).mpr
      nlinarith [hz.2,sq_nonneg z])
  convert H using 1
  · rw [← abs_neg]
    congr 1
    unfold lRem
    rw [show 1-x-y=1-(x+y) by ring]
    simp
    ring
  · ring

/-- Exact zero-cell Binet decomposition. A is total shape, x and y
are the two fractions of A removed in the Gamma pair. -/
theorem zero_exact {r a b : ℝ} (hr : 0<r) (ha : 0<a) (hb : 0<b) :
    let A := a+r+b
    let x := b/A
    let y := r/A
    let t := A⁻¹
    BNBinomOrdered.logDensity 0 (r,a,b)=
      A*(f x+f y-f (x+y))-
      (log (1-x)+log (1-y)-log (1-x-y))/2+
      (Binet.seam (t/(1-x))+Binet.seam (t/(1-y))-Binet.seam (t/(1-x-y))-Binet.seam t) := by
  let A := a+r+b
  let x := b/A
  let y := r/A
  let t := A⁻¹
  have hA : 0<A := by unfold A; positivity
  have hx : 0<1-x := by unfold x; exact sub_pos.mpr ((div_lt_one hA).mpr (by unfold A; linarith))
  have hy : 0<1-y := by unfold y; exact sub_pos.mpr ((div_lt_one hA).mpr (by unfold A; linarith))
  have hxy : 0<1-x-y := by
    have he : 1-x-y=a/A := by unfold x y A; field_simp; ring
    rw [he]; positivity
  have e₁ : A*(1-x)=a+r := by unfold x A; field_simp; ring
  have e₂ : A*(1-y)=a+b := by unfold y A; field_simp; ring
  have e₃ : A*(1-x-y)=a := by unfold x y A; field_simp; ring
  have hΓ (z : ℝ) (hz : 0<z) :
      log (Gamma z)=(z-1/2)*log z-z+log (2*Real.pi)/2+Binet.seam z⁻¹ := by
    have H := Binet.remainder_identity (inv_pos.mpr hz)
    rw [inv_inv] at H
    unfold Binet.remainder at H
    linarith
  unfold BNBinomOrdered.logDensity BNBinomOrdered.mass UnivariateML.Base8bBNBinom.gammaMass
  simp only [Finset.range_zero,Finset.prod_empty,mul_one]
  have hG {z : ℝ} (hz : 0<z) : Gamma z≠0 := (Gamma_pos_of_pos hz).ne'
  rw [log_div (mul_ne_zero (hG (by positivity)) (hG (by positivity)))
    (mul_ne_zero (hG ha) (hG (by positivity))),
    log_mul (hG (by positivity)) (hG (by positivity)),log_mul (hG ha) (hG (by positivity))]
  rw [add_comm (log (Gamma (a+b))) (log (Gamma (a+r)))]
  change log (Gamma (a+r))+log (Gamma (a+b))-(log (Gamma a)+log (Gamma A))=
    A*(f x+f y-f (x+y))-(log (1-x)+log (1-y)-log (1-x-y))/2+
      (Binet.seam (t/(1-x))+Binet.seam (t/(1-y))-Binet.seam (t/(1-x-y))-Binet.seam t)
  conv_lhs => rw [← e₁,← e₂,← e₃,hΓ _ (mul_pos hA hx),hΓ _ (mul_pos hA hy),hΓ _ (mul_pos hA hxy),hΓ A hA,
    log_mul hA.ne' hx.ne',log_mul hA.ne' hy.ne',log_mul hA.ne' hxy.ne']
  rw [show (A*(1-x))⁻¹=t/(1-x) by unfold t; field_simp,
    show (A*(1-y))⁻¹=t/(1-y) by unfold t; field_simp,
    show (A*(1-x-y))⁻¹=t/(1-x-y) by unfold t; field_simp]
  change _=A*(f x+f y-f (x+y))-(log (1-x)+log (1-y)-log (1-x-y))/2+_
  unfold f t
  rw [show 1-(x+y)=1-x-y by ring]
  ring


theorem seam_close {C t z : ℝ} (hC : 0≤C)
    (h : ∀ a : ℝ,0≤a → |Binet.seam a-a/12|≤C*a^3)
    (ht : 0≤t) (hz : z∈Icc (0:ℝ) (1/2)) :
    |Binet.seam (t/(1-z))-t/12|≤8*C*t^3+t*z/6 := by
  have hden : 0<1-z := by linarith [hz.2]
  have h' : t/(1-z)≤2*t := (div_le_iff₀ hden).mpr (by nlinarith [mul_nonneg ht (show 0≤1-2*z by linarith [hz.2])])
  have h0 : 0≤t/(1-z) := div_nonneg ht hden.le
  have H := h _ h0
  have H₁ : C*(t/(1-z))^3≤8*C*t^3 := by
    have HH := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ h0 h' 3) hC
    nlinarith
  have he : t/(1-z)/12-t/12=t*z/(12*(1-z)) := by field_simp [hden.ne']; ring
  have H₂ : |t/(1-z)/12-t/12|≤t*z/6 := by
    rw [he,abs_of_nonneg (by positivity [hz.1])]
    apply (div_le_iff₀ (show 0<12*(1-z) by positivity)).mpr
    nlinarith [mul_nonneg (mul_nonneg ht hz.1) (show 0≤1-2*z by linarith [hz.2])]
  have He : Binet.seam (t/(1-z))-t/12=(Binet.seam (t/(1-z))-t/(1-z)/12)+(t/(1-z)/12-t/12) := by ring
  rw [He]
  exact (abs_add_le _ _).trans (add_le_add (H.trans H₁) H₂)

theorem seam_mix_bound {C t x y : ℝ} (hC : 0≤C)
    (h : ∀ a : ℝ,0≤a → |Binet.seam a-a/12|≤C*a^3)
    (ht : 0≤t) (hx : 0≤x) (hy : 0≤y) (hxy : x+y≤1/2) :
    |Binet.seam (t/(1-x))+Binet.seam (t/(1-y))-Binet.seam (t/(1-x-y))-Binet.seam t|≤
      32*C*t^3+t*(x+y)/3 := by
  have Hx := seam_close hC h ht ⟨hx,by linarith⟩
  have Hy := seam_close hC h ht ⟨hy,by linarith⟩
  have Hxy := seam_close hC h ht ⟨add_nonneg hx hy,hxy⟩
  have H0 := h t ht
  rw [show 1-(x+y)=1-x-y by ring] at Hxy
  let A := Binet.seam (t/(1-x))-t/12
  let B := Binet.seam (t/(1-y))-t/12
  let D := Binet.seam (t/(1-x-y))-t/12
  let E := Binet.seam t-t/12
  have he : Binet.seam (t/(1-x))+Binet.seam (t/(1-y))-Binet.seam (t/(1-x-y))-Binet.seam t=A+B-D-E := by
    unfold A B D E; ring
  rw [he]
  have H' : |A+B-D-E|≤|A|+|B|+|D|+|E| :=
    (abs_sub _ _).trans (add_le_add ( (abs_sub _ _).trans (add_le_add (abs_add_le _ _) le_rfl)) le_rfl)
  dsimp [A,B,D,E] at H'
  linarith [mul_nonneg hC (show 0≤t^3 by positivity)]

noncomputable def zeroPoly (M c w : ℝ) :=
  -M-M^2*c/2-M^3*c^2/3+(M^3/6-M^2/2)*w

set_option maxHeartbeats 400000 in
/-- Uniform normalized zero-cell quadratic expansion over the entire
two-reciprocal approach, including arbitrarily asymmetric margins. -/
theorem zero_expansion {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ r a b : ℝ,0<r → 0<a → 0<b →
      let M := r*b/(a+r+b)
      let c := r⁻¹+b⁻¹
      M≤B → c≤1 → M*c≤1/2 →
      |BNBinomOrdered.logDensity 0 (r,a,b)-zeroPoly M c (r⁻¹*b⁻¹)|≤D*c^3 := by
  obtain ⟨C,hC,hC'⟩ := Binet.seam_cubic_bound
  refine ⟨2*B^4+4*B^3+32*C*B^3+B^2,by positivity,?_⟩
  intro r a b hr ha hb M c hM hc hMc
  let A := a+r+b
  let x := b/A
  let y := r/A
  let t := A⁻¹
  let w := r⁻¹*b⁻¹
  have hA : 0<A := by unfold A; positivity
  have hM0 : 0<M := by unfold M; positivity
  have hx : 0≤x := by unfold x; positivity
  have hy : 0≤y := by unfold y; positivity
  have hc0 : 0<c := by unfold c; positivity
  have ht : 0≤t := by unfold t; positivity
  have hw : 0≤w := by unfold w; positivity
  have hx' : x=M*r⁻¹ := by unfold x M A; field_simp
  have hy' : y=M*b⁻¹ := by unfold y M A; field_simp
  have hsum : x+y=M*c := by unfold c; rw [hx',hy']; ring
  have hxy : x+y≤1/2 := hsum ▸ hMc
  have hprod : x*y=M^2*w := by rw [hx',hy']; unfold w; ring
  have hAM : A*x*y=M := by unfold A x y M; field_simp; ring
  have ht' : t=M*w := by unfold t M w A; field_simp
  have hwc : w≤c^2 := by unfold w c; nlinarith [sq_nonneg (r:ℝ)⁻¹,sq_nonneg (b:ℝ)⁻¹,hw]
  have hX := mixed_f hx hy hxy
  have hL := mixed_log hx hy hxy
  have hS := seam_mix_bound hC hC' ht hx hy hxy
  have hX' : |A*(f x+f y-f (x+y)+x*y*(1+(x+y)/2+(x^2+y^2)/3+x*y/2))|≤
      2*M*(x+y)^3 := by
    rw [abs_mul,abs_of_pos hA]
    have H := mul_le_mul_of_nonneg_left hX hA.le
    calc
      _≤A*(2*x*y*(x+y)^3) := H
      _=2*M*(x+y)^3 := by rw [← hAM]; ring
  have he : zeroPoly M c w= -A*x*y*(1+(x+y)/2+(x^2+y^2)/3+x*y/2)-x*y/2 := by
    rw [show -A*x*y= -(A*x*y) by ring,hAM,show x^2+y^2=(x+y)^2-2*(x*y) by ring,hprod,hsum]
    unfold zeroPoly
    ring
  have hz := zero_exact hr ha hb
  change BNBinomOrdered.logDensity 0 (r,a,b)=
    A*(f x+f y-f (x+y))-(log (1-x)+log (1-y)-log (1-x-y))/2+
      (Binet.seam (t/(1-x))+Binet.seam (t/(1-y))-Binet.seam (t/(1-x-y))-Binet.seam t) at hz
  rw [hz,show r⁻¹*b⁻¹=w from rfl,he]
  let X := A*(f x+f y-f (x+y)+x*y*(1+(x+y)/2+(x^2+y^2)/3+x*y/2))
  let L := -(log (1-x)+log (1-y)-log (1-x-y)-x*y)/2
  let S := Binet.seam (t/(1-x))+Binet.seam (t/(1-y))-Binet.seam (t/(1-x-y))-Binet.seam t
  have he' : A*(f x+f y-f (x+y))-(log (1-x)+log (1-y)-log (1-x-y))/2+S-
    (-A*x*y*(1+(x+y)/2+(x^2+y^2)/3+x*y/2)-x*y/2)=X+L+S := by unfold X L; ring
  change |A*(f x+f y-f (x+y))-(log (1-x)+log (1-y)-log (1-x-y))/2+S-
    (-A*x*y*(1+(x+y)/2+(x^2+y^2)/3+x*y/2)-x*y/2)|≤_
  rw [he']
  have hL' : |L|≤4*x*y*(x+y) := by
    unfold L
    rw [abs_div,abs_neg,abs_of_pos (by norm_num : (0:ℝ)<2)]
    linarith only [hL]
  have H : |X+L+S|≤2*M*(x+y)^3+4*x*y*(x+y)+32*C*t^3+t*(x+y)/3 := by
    have H := (abs_add_le (X+L) S).trans (add_le_add (abs_add_le X L) le_rfl)
    change |X|≤2*M*(x+y)^3 at hX'
    change |S|≤32*C*t^3+t*(x+y)/3 at hS
    linarith only [H,hX',hL',hS]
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


noncomputable def stepPoly (M c w : ℝ) (j : ℕ) :=
  log M-log ((j:ℝ)+1)+(j:ℝ)*c-(j:ℝ)^2*c^2/2+((j:ℝ)^2-j*M)*w

theorem step_exact {r a b : ℝ} (hr : 0<r) (ha : 0<a) (hb : 0<b) (j : ℕ) :
    let M := r*b/(a+r+b)
    BNBinomOrdered.logStep (r,a,b) j=
      log M-log ((j:ℝ)+1)+log (1+j*r⁻¹)+log (1+j*b⁻¹)-log (1+j*M*r⁻¹*b⁻¹) := by
  let M := r*b/(a+r+b)
  have hM : 0<M := by unfold M; positivity
  have hA : 0<a+r+b := by positivity
  have h₁ : 1+(j:ℝ)*r⁻¹=(r+j)/r := by field_simp
  have h₂ : 1+(j:ℝ)*b⁻¹=(b+j)/b := by field_simp
  have h₃ : 1+(j:ℝ)*M*r⁻¹*b⁻¹=(a+r+b+j)/(a+r+b) := by unfold M; field_simp <;> ring
  unfold BNBinomOrdered.logStep
  change log (r+j)-log ((j:ℝ)+1)+(log (b+j)-log (a+r+b+j))=
    log M-log ((j:ℝ)+1)+log (1+j*r⁻¹)+log (1+j*b⁻¹)-log (1+j*M*r⁻¹*b⁻¹)
  rw [h₁,h₂,h₃,log_div (by positivity : r+(j:ℝ)≠0) hr.ne',
    log_div (by positivity : b+(j:ℝ)≠0) hb.ne',
    log_div (by positivity : a+r+b+(j:ℝ)≠0) hA.ne']
  unfold M
  rw [log_div (by positivity : r*b≠0) hA.ne',log_mul hr.ne' hb.ne']
  ring

theorem step_expansion {M u v B : ℝ} (hM : 0<M) (hMB : M≤B) (hu : 0≤u) (hv : 0≤v)
    (hc : u+v≤1) (j : ℕ) :
    |log M-log ((j:ℝ)+1)+log (1+j*u)+log (1+j*v)-log (1+j*M*u*v)-
      stepPoly M (u+v) (u*v) j|≤
      ((j:ℝ)^3*(2+B^3)/3+(j:ℝ)^2*B^2/2)*(u+v)^3 := by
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
  have hRa := Face.NBinom.log_quadratic_remainder ha
  have hRb := Face.NBinom.log_quadratic_remainder hb
  have hRd := Face.NBinom.log_quadratic_remainder hd
  have he : log M-log ((j:ℝ)+1)+log (1+j*u)+log (1+j*v)-log (1+j*M*u*v)-
      stepPoly M (u+v) (u*v) j=R a+R b-R d+d^2/2 := by
    unfold R a b d w stepPoly
    ring
  rw [he]
  have hA : |R a|≤a^3/3 := by rw [abs_of_nonneg hRa.1]; exact hRa.2
  have hB : |R b|≤b^3/3 := by rw [abs_of_nonneg hRb.1]; exact hRb.2
  have hD : |R d|≤d^3/3 := by rw [abs_of_nonneg hRd.1]; exact hRd.2
  have H : |R a+R b-R d+d^2/2|≤a^3/3+b^3/3+d^3/3+d^2/2 := by
    have H := (abs_add_le (R a+R b-R d) (d^2/2)).trans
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

noncomputable def cellPoly (M c w : ℝ) (k : ℕ) :=
  zeroPoly M c w+∑ j∈Finset.range k,stepPoly M c w j

/-- A normalized cell expansion with a fourth-degree count envelope.
The constant is uniform in the ratio of both inverse labels. -/
theorem cell_expansion {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ r a b : ℝ,0<r → 0<a → r≤b →
      let M := r*b/(a+r+b)
      let c := r⁻¹+b⁻¹
      M≤B → c≤1 → M*c≤1/2 → ∀ k : ℕ,
      |BNBinomOrdered.logDensity k (r,a,b)-cellPoly M c (r⁻¹*b⁻¹) k|≤
        (D+((k:ℝ)^4*(2+B^3)/3+(k:ℝ)^3*B^2/2))*c^3 := by
  obtain ⟨D,hD,hZ⟩ := zero_expansion hB
  refine ⟨D,hD,?_⟩
  intro r a b hr ha hrb M c hM hc hMc k
  have hb : 0<b := hr.trans_le hrb
  have hM0 : 0<M := by unfold M; positivity
  have hc0 : 0≤c := by unfold c; positivity
  have hzero := hZ r a b hr ha hb hM hc hMc
  have hstep (j : ℕ) := step_expansion hM0 hM (inv_nonneg.mpr hr.le) (inv_nonneg.mpr hb.le) hc j
  rw [BNBinomOrdered.logDensity_formula (show (r,a,b)∈BNBinomOrdered.domain from ⟨hr,ha,hrb⟩)]
  unfold cellPoly
  have he : BNBinomOrdered.logDensity 0 (r,a,b)+∑ j∈Finset.range k,BNBinomOrdered.logStep (r,a,b) j-
      (zeroPoly M c (r⁻¹*b⁻¹)+∑ j∈Finset.range k,stepPoly M c (r⁻¹*b⁻¹) j)=
      (BNBinomOrdered.logDensity 0 (r,a,b)-zeroPoly M c (r⁻¹*b⁻¹))+
      ∑ j∈Finset.range k,(BNBinomOrdered.logStep (r,a,b) j-stepPoly M c (r⁻¹*b⁻¹) j) := by
    rw [Finset.sum_sub_distrib]; ring
  rw [he]
  refine (abs_add_le _ _).trans ((add_le_add hzero (show
    |∑ j∈Finset.range k,(BNBinomOrdered.logStep (r,a,b) j-stepPoly M c (r⁻¹*b⁻¹) j)|≤
      ((k:ℝ)^4*(2+B^3)/3+(k:ℝ)^3*B^2/2)*c^3 from ?_)).trans_eq (by ring))
  calc
    _ ≤ ∑ j∈Finset.range k,|BNBinomOrdered.logStep (r,a,b) j-stepPoly M c (r⁻¹*b⁻¹) j| := Finset.abs_sum_le_sum_abs _ _
    _ ≤ ∑ j∈Finset.range k,(((j:ℝ)^3*(2+B^3)/3+(j:ℝ)^2*B^2/2)*c^3) := by
      apply Finset.sum_le_sum
      intro j hj
      rw [step_exact hr ha hb]
      exact hstep j
    _ ≤ ∑ _j∈Finset.range k,(((k:ℝ)^3*(2+B^3)/3+(k:ℝ)^2*B^2/2)*c^3) := by
      apply Finset.sum_le_sum
      intro j hj
      have H : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
      gcongr
    _ = _ := by simp; ring

#print axioms zero_expansion
#print axioms cell_expansion
end Asymptotics.Disc2BNBinomPoissonZero
end
