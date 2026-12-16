module

public import Asymptotics.Families.FrechetMajorantHessian
public import Asymptotics.Families.FrechetMajorantMoments

set_option linter.style.header false

/-!
# Integrable bounds for the Fréchet Hessian

## Deviations

The envelope uses a compact parameter box separated from zero shape and scale.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.Frechet

/-- A single scalar weight whose every natural power is integrable under
the true Fréchet law. It controls both the right log tail and inverse
distances to the rapidly vanishing lower edge. -/
@[expose] noncomputable def majorantWeight (truth : Param) (x : ℝ) : ℝ :=
  1+|standardize truth.1 truth.2.1 truth.2.2 x|+(cutoff truth x)⁻¹

theorem majorantWeight_integrable_pow {truth : Param} (ht : truth∈positiveDomain) (N : ℕ) :
    Integrable (fun x ↦ majorantWeight truth x^N) (law truth) := by
  let := law_probability_pos ht
  have h1 := cutoff_inverse_weight_integrable ht N 0
  have h2 := cutoff_inverse_weight_integrable ht 0 N
  have h1' : Integrable (fun x ↦ |standardize truth.1 truth.2.1 truth.2.2 x|^N) (law truth) := by
    simpa using h1
  have h2' : Integrable (fun x ↦ (cutoff truth x)⁻¹^N) (law truth) := by
    simpa using h2
  apply (((integrable_const (1:ℝ)).add h1').add h2').const_mul ((3:ℝ)^N) |>.mono'
    (by apply Measurable.aestronglyMeasurable; unfold majorantWeight standardize cutoff; fun_prop)
  filter_upwards [ae_above_threshold truth] with x hx
  let a := |standardize truth.1 truth.2.1 truth.2.2 x|
  let b := (cutoff truth x)⁻¹
  have ha : 0≤a := abs_nonneg _
  have hb : 0≤b := inv_nonneg.mpr (cutoff_pos ht hx).le
  let C := max 1 (max a b)
  have hC : 0≤C := zero_le_one.trans (le_max_left _ _)
  have hbound : 1+a+b≤3*C := by
    have h₁ : 1≤C := le_max_left _ _
    have h₂ : a≤C := (le_max_left _ _).trans (le_max_right _ _)
    have h₃ : b≤C := (le_max_right _ _).trans (le_max_right _ _)
    linarith
  have hp : C^N≤1+a^N+b^N := by
    unfold C
    rcases le_or_gt (max a b) 1 with h|h
    · rw [max_eq_left h,one_pow]
      linarith [pow_nonneg ha N,pow_nonneg hb N]
    · rw [max_eq_right h.le]
      rcases le_or_gt b a with h|h
      · rw [max_eq_left h]
        linarith [pow_nonneg hb N]
      · rw [max_eq_right h.le]
        linarith [pow_nonneg ha N]
  change ‖(1+a+b)^N‖ ≤ 3^N*(1+a^N+b^N)
  rw [Real.norm_of_nonneg (pow_nonneg (by linarith) _)]
  calc
    _ ≤ (3*C)^N := pow_le_pow_left₀ (by linarith) hbound _
    _ = 3^N*C^N := mul_pow _ _ _
    _ ≤ _ := mul_le_mul_of_nonneg_left hp (by positivity)

theorem abs_log_le_ratio {a : ℝ} (ha : 0<a) : |Real.log a|≤a+a⁻¹ := by
  have h₁ := Real.log_le_sub_one_of_pos ha
  have h₂ := Real.log_le_sub_one_of_pos (inv_pos.mpr ha)
  rw [Real.log_inv] at h₂
  rw [abs_le]
  exact ⟨by linarith,by linarith [inv_nonneg.mpr ha.le]⟩

/-- Uniform bounds on the ratio between the clipped gap at a competitor
and the unmodified true gap, including competitors outside support. -/
theorem gap_ratio_bounds {truth p : Param} (ht : truth∈positiveDomain) {x R : ℝ}
    (hx : truth.2.1<x) (hR : 0≤R) (hnear : |p.2.1-truth.2.1|≤R) :
    let h := cutoff truth x
    let y := x-truth.2.1
    let g := majorantGap truth x p
    g/y≤1+R/(2*h)+(1/2)*(1+R/h)^3 ∧ y/g≤2+16*R/h := by
  dsimp only
  let h := cutoff truth x
  let y := x-truth.2.1
  let g := majorantGap truth x p
  have hh : 0<h := cutoff_pos ht hx
  have hy : 0<y := sub_pos.mpr hx
  have hg : 0<g := smoothGap_pos hh _
  have hhy : 2*h≤y := by
    have he := min_le_left ((x-truth.2.1)/2) (truth.2.2/4)
    dsimp [h,cutoff,y]
    linarith
  have hgap : -R≤x-p.2.1 := by
    have h := (abs_le.mp hnear).2
    linarith
  have hupper := smoothGap_upper hh hR hgap
  have hlow := smoothGap_lower hh (x-p.2.1)
  change g≤x-p.2.1+h*(1+R/h)^3 at hupper
  change h/8≤g at hlow
  have hyupper : x-p.2.1≤y+R := by
    have hn := (abs_le.mp hnear).1
    dsimp [y]
    linarith
  have h₁ : g≤y+R+h*(1+R/h)^3 := by linarith
  refine ⟨?_,?_⟩
  · calc
      g/y≤(y+R+h*(1+R/h)^3)/y := div_le_div_of_nonneg_right h₁ hy.le
      _ = 1+R/y+(h/y)*(1+R/h)^3 := by field_simp
      _ ≤ _ := by
        have hR' := div_le_div_of_nonneg_left hR (by positivity : 0<2*h) hhy
        have hh' : h/y≤1/2 := (div_le_iff₀ hy).mpr (by linarith)
        have hnn : 0≤1+R/h := by positivity
        linarith [mul_le_mul_of_nonneg_right hh' (pow_nonneg hnn 3)]
  · by_cases hyR : 2*R≤y
    · have hgg : y/2≤g := by
        have he := smoothGap_ge hh (x-p.2.1)
        have hn := (abs_le.mp hnear).2
        change x-p.2.1≤g at he
        dsimp [y] at hyR ⊢
        linarith
      have hratio : y/g≤2 := (div_le_iff₀ hg).mpr (by linarith)
      exact hratio.trans (by linarith [div_nonneg (mul_nonneg (by norm_num : 0≤(16:ℝ)) hR) hh.le])
    · have hratio : y/g≤16*R/h := by
        have he : y/g≤(2*R)/(h/8) := div_le_div₀ (by positivity) (by linarith) (by positivity) hlow
        convert he using 1
        ring
      linarith

/-- Log-gap size on a compact physical parameter box has an integrable
polynomial envelope in the common majorant weight. -/
theorem majorantLogGap_bound {truth : Param} (ht : truth∈positiveDomain)
    {m M R : ℝ} (hm : 0<m) (hM : m≤M) (hR : 0≤R) :
    ∃ C>0, ∀ {x : ℝ}, truth.2.1<x → ∀ p : Param, |p.2.1-truth.2.1|≤R →
      m≤p.2.2 → p.2.2≤M →
      |majorantLogGap truth x p|≤C*(majorantWeight truth x)^3 := by
  have hk : 0<truth.1 := ht.1
  have hs := ht.2
  have hM0 : 0<M := hm.trans_le hM
  let C := truth.1⁻¹+(1+R/2+(1/2)*(1+R)^3)+(2+16*R)+truth.2.2/m+M/truth.2.2
  have hC : 0<C := by unfold C; positivity
  refine ⟨C,hC,?_⟩
  intro x hx p hnear hsL hsH
  let h := cutoff truth x
  let y := x-truth.2.1
  let g := majorantGap truth x p
  let T := majorantWeight truth x
  have hh : 0<h := cutoff_pos ht hx
  have hy : 0<y := sub_pos.mpr hx
  have hg : 0<g := smoothGap_pos hh _
  have hsp := hm.trans_le hsL
  have hT : 1≤T := by
    unfold T majorantWeight
    linarith [abs_nonneg (standardize truth.1 truth.2.1 truth.2.2 x),inv_nonneg.mpr hh.le]
  have hInv : h⁻¹≤T := by unfold T majorantWeight; linarith [abs_nonneg (standardize truth.1 truth.2.1 truth.2.2 x)]
  have hStd : |standardize truth.1 truth.2.1 truth.2.2 x|≤T := by
    unfold T majorantWeight
    linarith [inv_nonneg.mpr hh.le]
  have hB : 1+R/h≤(1+R)*T := by
    rw [div_eq_mul_inv]
    nlinarith [mul_le_mul_of_nonneg_left hInv hR]
  have hT3 : T≤T^3 := by nlinarith [mul_le_mul_of_nonneg_right hT (by linarith : 0≤T),
    mul_le_mul_of_nonneg_right hT (sq_nonneg T)]
  have hT3' : 1≤T^3 := hT.trans hT3
  obtain ⟨hG,hG'⟩ := gap_ratio_bounds ht hx hR hnear
  change g/y≤1+R/(2*h)+(1/2)*(1+R/h)^3 at hG
  change y/g≤2+16*R/h at hG'
  have hG1 : g/y≤(1+R/2+(1/2)*(1+R)^3)*T^3 := by
    have hC1 := pow_le_pow_left₀ (by positivity : 0≤1+R/h) hB 3
    rw [mul_pow] at hC1
    have hC2 : R/(2*h)≤R/2*T^3 := by
      rw [show R/(2*h)=R/2*h⁻¹ by ring]
      exact mul_le_mul_of_nonneg_left (hInv.trans hT3) (by positivity)
    nlinarith [hC1,hC2,hT3']
  have hG2 : y/g≤(2+16*R)*T^3 := by
    rw [show 16*R/h=16*R*h⁻¹ by ring] at hG'
    nlinarith [mul_le_mul_of_nonneg_left (hInv.trans hT3) (show 0≤16*R by positivity),hT3']
  have hL := abs_log_le_ratio (div_pos hg hy)
  rw [inv_div] at hL
  have hratio : |Real.log (g/y)|≤((1+R/2+(1/2)*(1+R)^3)+(2+16*R))*T^3 := by
    linarith
  have hS := abs_log_le_ratio (div_pos hs hsp)
  rw [inv_div] at hS
  have hS' : |Real.log (truth.2.2/p.2.2)|≤truth.2.2/m+M/truth.2.2 := by
    exact hS.trans (add_le_add (div_le_div_of_nonneg_left hs.le hm hsL)
      (div_le_div_of_nonneg_right hsH hs.le))
  have hlogStd : |Real.log (y/truth.2.2)|≤truth.1⁻¹*T^3 := by
    have he : |standardize truth.1 truth.2.1 truth.2.2 x|=
        truth.1*|Real.log (y/truth.2.2)| := by
      unfold standardize y
      rw [abs_mul,abs_of_pos hk]
    rw [he] at hStd
    apply (le_inv_mul_iff₀ hk).mpr
    exact hStd.trans hT3
  have he : majorantLogGap truth x p=Real.log (y/truth.2.2)+Real.log (g/y)+
      Real.log (truth.2.2/p.2.2) := by
    unfold majorantLogGap
    change Real.log g-Real.log p.2.2=_
    rw [Real.log_div hy.ne' hs.ne',Real.log_div hg.ne' hy.ne',Real.log_div hs.ne' hsp.ne']
    ring
  rw [he]
  apply (abs_add_le _ _).trans
  have hh' := abs_add_le (Real.log (y/truth.2.2)) (Real.log (g/y))
  have hS'' : |Real.log (truth.2.2/p.2.2)|≤(truth.2.2/m+M/truth.2.2)*T^3 :=
    hS'.trans (le_mul_of_one_le_right (by positivity) hT3')
  unfold C
  linarith

/-- First and second log-gap derivatives have polynomial envelopes on
a compact scale and threshold box, in unit physical parameter directions. -/
theorem majorantLogGap_derivative_bounds {truth : Param} (ht : truth∈positiveDomain)
    {m R : ℝ} (hm : 0<m) (hR : 0≤R) :
    ∃ C>0, ∀ {x : ℝ}, truth.2.1<x → ∀ p v : Param, |p.2.1-truth.2.1|≤R →
      m≤p.2.2 → |v.2.1|≤1 → |v.2.2|≤1 →
      |majorantLogGapD truth x p v|≤C*(majorantWeight truth x)^3 ∧
      |majorantLogGapDD truth x p v|≤C*(majorantWeight truth x)^6 := by
  let A := 8*(1+(5/2)*(1+R)^2)
  let B := 30*(1+R)
  let C := A+m⁻¹+B+A^2+(m⁻¹)^2
  have hA : 0<A := by unfold A; positivity
  have hB : 0<B := by unfold B; positivity
  have hC : 0<C := by unfold C; positivity
  refine ⟨C,hC,?_⟩
  intro x hx p v hnear hs hvμ hvσ
  let h := cutoff truth x
  let g := majorantGap truth x p
  let T := majorantWeight truth x
  have hh : 0<h := cutoff_pos ht hx
  have hg : 0<g := smoothGap_pos hh _
  have hsp := hm.trans_le hs
  have hT : 1≤T := by
    unfold T majorantWeight
    linarith [abs_nonneg (standardize truth.1 truth.2.1 truth.2.2 x),inv_nonneg.mpr hh.le]
  have hT0 : 0≤T := zero_le_one.trans hT
  have hInv : h⁻¹≤T := by unfold T majorantWeight; linarith [abs_nonneg (standardize truth.1 truth.2.1 truth.2.2 x)]
  have hB' : 1+R/h≤(1+R)*T := by
    rw [div_eq_mul_inv]
    nlinarith only [mul_le_mul_of_nonneg_left hInv hR,hT]
  have hgI : g⁻¹≤8*T := by
    have hl : h/8≤g := smoothGap_lower hh _
    have hh' := (inv_le_inv₀ hg (by positivity : 0<h/8)).mpr hl
    rw [inv_div] at hh'
    exact hh'.trans (by rw [div_eq_mul_inv]; gcongr)
  have hy : -R≤x-p.2.1 := by linarith [(abs_le.mp hnear).2]
  have hD := smoothGap_deriv_bound hh hR hy
  have hDD := smoothGap_second_bound hh hR hy
  have hT2 : 1≤T^2 := by nlinarith [sq_nonneg (T-1)]
  have hT3 : 1≤T^3 := by nlinarith only [mul_le_mul_of_nonneg_right hT (sq_nonneg T),hT2]
  have hT36 : T^3≤T^6 := by
    have hh' := mul_le_mul_of_nonneg_right hT3 (pow_nonneg hT0 3)
    nlinarith only [hh']
  have hT6 : 1≤T^6 := hT3.trans hT36
  have h1 : |majorantGapD truth x p v/g|≤A*T^3 := by
    unfold majorantGapD
    rw [abs_div,abs_mul,abs_neg,abs_of_nonneg hg.le,div_eq_mul_inv]
    have hbD : |deriv (smoothGap h) (x-p.2.1)|≤(1+(5/2)*(1+R)^2)*T^2 := by
      have hp := pow_le_pow_left₀ (by positivity : 0≤1+R/h) hB' 2
      rw [mul_pow] at hp
      nlinarith only [hD,hp,hT2]
    have HH := mul_le_mul (mul_le_mul hvμ hbD (abs_nonneg _) (by norm_num))
      hgI (inv_nonneg.mpr hg.le) (by positivity)
    change _ ≤ A*T^3
    unfold A
    nlinarith only [HH]
  have h2 : |majorantGapDD truth x p v/g|≤B*T^3 := by
    unfold majorantGapDD
    rw [abs_div,abs_mul,abs_of_nonneg (sq_nonneg _),abs_of_nonneg hg.le,div_eq_mul_inv]
    have hv : v.2.1^2≤1 := by
      have h := pow_le_pow_left₀ (abs_nonneg _) hvμ 2
      simpa [sq_abs] using h
    have hbDD : |deriv (deriv (smoothGap h)) (x-p.2.1)|≤(15/4)*(1+R)*T^2 := by
      have he : (15/4:ℝ)/h*(1+R/h)≤(15/4:ℝ)*T*((1+R)*T) := by
        rw [div_eq_mul_inv]
        gcongr
      nlinarith only [hDD,he]
    have HH := mul_le_mul (mul_le_mul hv hbDD (abs_nonneg _) (by norm_num))
      hgI (inv_nonneg.mpr hg.le) (by positivity)
    unfold B
    nlinarith only [HH]
  have hsB : |v.2.2/p.2.2|≤m⁻¹ := by
    rw [abs_div,abs_of_nonneg hsp.le,div_eq_mul_inv]
    exact (mul_le_mul hvσ ((inv_le_inv₀ hsp hm).mpr hs)
      (inv_nonneg.mpr hsp.le) (by norm_num)).trans_eq (one_mul _)
  have hsB2 : (v.2.2/p.2.2)^2≤(m⁻¹)^2 := by
    simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hsB 2
  have h1sq : (majorantGapD truth x p v/g)^2≤A^2*T^6 := by
    have HH := pow_le_pow_left₀ (abs_nonneg _) h1 2
    rw [sq_abs,mul_pow] at HH
    convert HH using 1 <;> ring
  constructor
  · unfold majorantLogGapD
    apply (abs_sub _ _).trans
    change |majorantGapD truth x p v/g|+|v.2.2/p.2.2|≤C*T^3
    have hC' : A+m⁻¹≤C := by unfold C; linarith [hB.le,sq_nonneg A,sq_nonneg (m⁻¹)]
    calc
      _ ≤ A*T^3+m⁻¹ := add_le_add h1 hsB
      _ ≤ (A+m⁻¹)*T^3 := by nlinarith only [mul_le_mul_of_nonneg_left hT3 (inv_nonneg.mpr hm.le)]
      _ ≤ _ := mul_le_mul_of_nonneg_right hC' (pow_nonneg hT0 _)
  · unfold majorantLogGapDD
    apply (abs_add_le _ _).trans
    rw [abs_of_nonneg (sq_nonneg (v.2.2/p.2.2))]
    have hsub := abs_sub (majorantGapDD truth x p v/g) ((majorantGapD truth x p v/g)^2)
    rw [abs_of_nonneg (sq_nonneg (majorantGapD truth x p v/g))] at hsub
    have hC' : B+A^2+(m⁻¹)^2≤C := by unfold C; linarith [hA.le,inv_nonneg.mpr hm.le]
    calc
      _ ≤ B*T^3+A^2*T^6+(m⁻¹)^2 := by linarith only [hsub,h2,h1sq,hsB2]
      _ ≤ (B+A^2+(m⁻¹)^2)*T^6 := by
        nlinarith only [mul_le_mul_of_nonneg_left hT36 hB.le,
          mul_le_mul_of_nonneg_left hT6 (sq_nonneg (m⁻¹))]
      _ ≤ _ := mul_le_mul_of_nonneg_right hC' (pow_nonneg hT0 _)

theorem majorantExponent_bound {truth : Param} (ht : truth∈positiveDomain)
    {m M : ℝ} (hm : 0<m) (hM : m≤M) :
    ∃ C>0, ∃ N : ℕ, ∀ {x : ℝ}, truth.2.1<x → ∀ p : Param,
      m≤p.1 → p.1≤M → m≤p.2.2 → p.2.2≤M →
      Real.exp (majorantExponent truth x p)≤C*(majorantWeight truth x)^N := by
  obtain ⟨N,hN⟩ := exists_nat_ge M
  let C := max 1 ((8*M)^N)
  have hM0 := hm.trans_le hM
  refine ⟨C,zero_lt_one.trans_le (le_max_left _ _),N,?_⟩
  intro x hx p hk hk' hs hs'
  let h := cutoff truth x
  let g := majorantGap truth x p
  let T := majorantWeight truth x
  have hh : 0<h := cutoff_pos ht hx
  have hg : 0<g := smoothGap_pos hh _
  have hsp := hm.trans_le hs
  have hkp := hm.trans_le hk
  have hT : 1≤T := by
    unfold T majorantWeight
    linarith [abs_nonneg (standardize truth.1 truth.2.1 truth.2.2 x),inv_nonneg.mpr hh.le]
  have hInv : h⁻¹≤T := by
    unfold T majorantWeight
    linarith [abs_nonneg (standardize truth.1 truth.2.1 truth.2.2 x)]
  have hgI : g⁻¹≤8*T := by
    have hl : h/8≤g := smoothGap_lower hh _
    have hh' := (inv_le_inv₀ hg (by positivity : 0<h/8)).mpr hl
    rw [inv_div] at hh'
    exact hh'.trans (by rw [div_eq_mul_inv]; gcongr)
  have hratio : p.2.2/g≤(8*M)*T := by
    rw [div_eq_mul_inv]
    have he := mul_le_mul hs' hgI (inv_nonneg.mpr hg.le) hM0.le
    nlinarith only [he]
  have he : Real.exp (majorantExponent truth x p)=(p.2.2/g)^p.1 := by
    unfold majorantExponent majorantLogGap
    change Real.exp (-p.1*(Real.log g-Real.log p.2.2))=_
    rw [Real.rpow_def_of_pos (div_pos hsp hg),Real.log_div hsp.ne' hg.ne']
    congr 1
    ring
  rw [he]
  by_cases hh' : p.2.2/g≤1
  · have h₁ := Real.rpow_le_one (div_nonneg hsp.le hg.le) hh' hkp.le
    exact h₁.trans (one_le_mul_of_one_le_of_one_le (le_max_left _ _) (one_le_pow₀ hT))
  · have h₁ := Real.rpow_le_rpow_of_exponent_le (le_of_not_ge hh') (hk'.trans hN)
    rw [Real.rpow_natCast] at h₁
    exact h₁.trans ((pow_le_pow_left₀ (div_nonneg hsp.le hg.le) hratio N).trans
      (by rw [mul_pow]; exact mul_le_mul_of_nonneg_right (le_max_right _ _) (pow_nonneg (zero_le_one.trans hT) _)))

/-- The complete directional Hessian of the smooth Fréchet majorant has
a common integrable envelope on every compact shape/scale box and
bounded threshold neighborhood. -/
theorem majorantHessian_envelope {truth : Param} (ht : truth∈positiveDomain)
    {m M R : ℝ} (hm : 0<m) (hM : m≤M) (hR : 0≤R) :
    ∃ E : ℝ→ℝ, Integrable E (law truth) ∧
      ∀ᵐ x ∂law truth, ∀ p v : Param, |p.2.1-truth.2.1|≤R →
        m≤p.1 → p.1≤M → m≤p.2.2 → p.2.2≤M →
        |v.1|≤1 → |v.2.1|≤1 → |v.2.2|≤1 →
        |majorantHessianD truth x p v|≤E x := by
  obtain ⟨A,hA,hLA⟩ := majorantLogGap_bound ht hm hM hR
  obtain ⟨B,hB,hLB⟩ := majorantLogGap_derivative_bounds ht hm hR
  obtain ⟨C,hC,N,hEC⟩ := majorantExponent_bound ht hm hM
  have hM0 := hm.trans_le hM
  let D := A+M*B
  let F := 2*B+M*B
  let K := 2*(m⁻¹)^2+2*B+(1+M)*B+C*(F+D^2)
  have hD : 0<D := by unfold D; positivity
  have hF : 0<F := by unfold F; positivity
  have hK : 0<K := by unfold K; positivity
  refine ⟨fun x ↦ K*(majorantWeight truth x)^(N+6),
    (majorantWeight_integrable_pow ht (N+6)).const_mul K,?_⟩
  filter_upwards [ae_above_threshold truth] with x hx
  intro p v hnear hk hk' hs hs' hv hvμ hvσ
  let T := majorantWeight truth x
  have hh := cutoff_pos ht hx
  have hT : 1≤T := by
    unfold T majorantWeight
    linarith [abs_nonneg (standardize truth.1 truth.2.1 truth.2.2 x),inv_nonneg.mpr hh.le]
  have hT0 : 0≤T := zero_le_one.trans hT
  have hT6 : 1≤T^6 := one_le_pow₀ hT
  have hT3 : T^3≤T^6 := pow_le_pow_right₀ hT (by omega)
  have hT36 : T^6≤T^(N+6) := pow_le_pow_right₀ hT (by omega)
  have hL := hLA hx p hnear hs hs'
  obtain ⟨hL1,hL2⟩ := hLB hx p v hnear hs hvμ hvσ
  have hExp := hEC hx p hk hk' hs hs'
  have hW1 : |majorantExponentD truth x p v|≤D*T^3 := by
    unfold majorantExponentD
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_mul,abs_neg,abs_of_nonneg (hm.trans_le hk).le]
    have h1 := mul_le_mul hv hL (abs_nonneg _) zero_le_one
    have h2 := mul_le_mul hk' hL1 (abs_nonneg _) hM0.le
    unfold D
    nlinarith only [h1,h2]
  have hW2 : |majorantExponentDD truth x p v|≤F*T^6 := by
    unfold majorantExponentDD
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_mul,abs_mul,abs_of_nonpos (by norm_num : (-2:ℝ)≤0),
      abs_of_nonneg (hm.trans_le hk).le]
    norm_num
    have h1 := mul_le_mul hv (hL1.trans (mul_le_mul_of_nonneg_left hT3 hB.le)) (abs_nonneg _) zero_le_one
    have h2 := mul_le_mul hk' hL2 (abs_nonneg _) hM0.le
    unfold F
    nlinarith only [h1,h2]
  have hW1sq : (majorantExponentD truth x p v)^2≤D^2*T^6 := by
    have h := pow_le_pow_left₀ (abs_nonneg _) hW1 2
    rw [sq_abs,mul_pow] at h
    convert h using 1 <;> ring
  have hQ : |majorantExponentDD truth x p v+(majorantExponentD truth x p v)^2|≤(F+D^2)*T^6 := by
    apply (abs_add_le _ _).trans
    rw [abs_of_nonneg (sq_nonneg (majorantExponentD truth x p v))]
    nlinarith only [hW2,hW1sq]
  have hinv (a b : ℝ) (ha : |a|≤1) (hb : m≤b) : (a/b)^2≤(m⁻¹)^2 := by
    have hbp := hm.trans_le hb
    have h : |a/b|≤m⁻¹ := by
      rw [abs_div,abs_of_nonneg hbp.le,div_eq_mul_inv]
      exact (mul_le_mul ha ((inv_le_inv₀ hbp hm).mpr hb) (inv_nonneg.mpr hbp.le)
        zero_le_one).trans_eq (one_mul _)
    simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h 2
  have h1 := hinv v.1 p.1 hv hk
  have h2 := hinv v.2.2 p.2.2 hvσ hs
  have h3 : |2*v.1*majorantLogGapD truth x p v|≤2*B*T^6 := by
    rw [abs_mul,abs_mul,abs_of_nonneg (by norm_num : 0≤(2:ℝ))]
    have h := mul_le_mul hv (hL1.trans (mul_le_mul_of_nonneg_left hT3 hB.le)) (abs_nonneg _) zero_le_one
    nlinarith only [h]
  have h4 : |(1+p.1)*majorantLogGapDD truth x p v|≤(1+M)*B*T^6 := by
    rw [abs_mul,abs_of_nonneg (by linarith [hm.trans_le hk])]
    have h := mul_le_mul (add_le_add_right hk' 1) hL2 (abs_nonneg _) (by positivity : 0≤1+M)
    nlinarith only [h]
  have h5 : |Real.exp (majorantExponent truth x p)*
      (majorantExponentDD truth x p v+(majorantExponentD truth x p v)^2)|≤C*(F+D^2)*T^(N+6) := by
    rw [abs_mul,abs_of_pos (Real.exp_pos _),pow_add]
    have hh := mul_le_mul hExp hQ (abs_nonneg _) (by positivity : 0≤C*T^N)
    nlinarith only [hh]
  let a := (v.1/p.1)^2
  let b := (v.2.2/p.2.2)^2
  let c := 2*v.1*majorantLogGapD truth x p v
  let d := (1+p.1)*majorantLogGapDD truth x p v
  let e := Real.exp (majorantExponent truth x p)*
    (majorantExponentDD truth x p v+(majorantExponentD truth x p v)^2)
  have htriA := abs_add_le (-a) b
  have htriB := abs_sub (-a+b) c
  have htriC := abs_sub (-a+b-c) d
  have hD' := abs_sub (-a+b-c-d) e
  rw [abs_neg,abs_of_nonneg (show 0≤a from sq_nonneg _),abs_of_nonneg (show 0≤b from sq_nonneg _) ] at htriA
  change a≤(m⁻¹)^2 at h1
  change b≤(m⁻¹)^2 at h2
  change |c|≤2*B*T^6 at h3
  change |d|≤(1+M)*B*T^6 at h4
  change |e|≤C*(F+D^2)*T^(N+6) at h5
  change |-a+b-c-d-e|≤K*T^(N+6)
  have hsum : |-a+b-c-d-e|≤a+b+|c|+|d|+|e| := by linarith only [htriA,htriB,htriC,hD']
  apply hsum.trans
  change _≤K*T^(N+6)
  unfold K
  nlinarith only [h1,h2,h3,h4,h5,
    mul_le_mul_of_nonneg_left hT6 (sq_nonneg (m⁻¹)),
    mul_le_mul_of_nonneg_left hT36 (show 0≤2*B by positivity),
    mul_le_mul_of_nonneg_left hT36 (show 0≤(1+M)*B by positivity),
    mul_le_mul_of_nonneg_left (hT6.trans hT36) (sq_nonneg (m⁻¹))]

end Asymptotics.Frechet

end
