module

public import UnivariateML.Family.D7BNBinom
public import UnivariateML.Family.D8BNBinomMixture
import Mathlib.Analysis.SpecialFunctions.Gamma.Beta
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Analysis.SpecialFunctions.Pow.Continuity
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Tactic.FunProp

set_option linter.style.header false

/-!
## Deviations

The growing-corner theorem uses the rate scale (rb/a) and gives its
Poisson limit whenever that scale has a finite limit. It supplies the
zero-mass normalization in this corner. The positive-count classification is stated in the canonical chart.
-/

@[expose] public section

open Real Set Filter
open scoped Topology BigOperators

namespace UnivariateML.D8BNBinomEscape

open Base8bBNBinom

private theorem mass_pos (k : ℕ) {r a b : ℝ}
    (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) : 0 < gammaMass k r a b := by
  unfold gammaMass
  exact mul_pos (by positivity) (Finset.prod_pos fun _ _ ↦ by positivity)

private theorem gamma_product_limit {a r b : ℝ} (ha : 0 < a) (hr : 0 < r) (hb : 0 < b) :
    Tendsto (fun n : ℕ ↦ ∏ j ∈ Finset.range (n+1),
      (1 + r*b/((a+(j : ℝ))*(a+r+b+(j : ℝ))))) atTop
      (𝓝 (Gamma a * Gamma (a+r+b) / (Gamma (a+r)*Gamma (a+b)))) := by
  have hd : 0 < Gamma (a+r)*Gamma (a+b) :=
    mul_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity))
  have H := ((GammaSeq_tendsto_Gamma a).mul (GammaSeq_tendsto_Gamma (a+r+b))).div
    ((GammaSeq_tendsto_Gamma (a+r)).mul (GammaSeq_tendsto_Gamma (a+b))) hd.ne'
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hprod (z : ℝ) (hz : 0 < z) :
      0 < ∏ j ∈ Finset.range (n+1), (z+(j : ℝ)) :=
    Finset.prod_pos fun j _ ↦ by positivity
  have he (j : ℕ) :
      1 + r*b/((a+j)*(a+r+b+j)) =
        ((a+r+j)*(a+b+j))/((a+j)*(a+r+b+j)) := by
    field_simp
    ring
  simp only [Pi.div_apply]
  simp_rw [he, Finset.prod_div_distrib, Finset.prod_mul_distrib, GammaSeq]
  have hp : (n : ℝ)^a * (n : ℝ)^(a+r+b) = (n : ℝ)^(a+r) * (n : ℝ)^(a+b) := by
    rw [← rpow_add hn', ← rpow_add hn']
    congr 1
    ring
  have ha' := (hprod a ha).ne'
  have hT := (hprod (a+r+b) (by positivity)).ne'
  have har := (hprod (a+r) (by positivity)).ne'
  have hab := (hprod (a+b) (by positivity)).ne'
  field_simp [ha', hT, har, hab]
  exact hp

private theorem gamma_zero_bounds {r a b : ℝ} (hr : 0 < r) (ha' : 0 < a) (hb : 0 < b) :
    r*b/(a+2*(r+b)) ≤ -log (gammaMass 0 r a b) ∧
      (1 < a → -log (gammaMass 0 r a b) ≤ r*b/(a-1)) := by
  let f (j : ℕ) := r*b/((a+(j : ℝ))*(a+r+b+(j : ℝ)))
  have hf (j : ℕ) : 0 < f j := by dsimp [f]; positivity
  have H : Tendsto (fun n : ℕ ↦ ∏ j ∈ Finset.range (n+1), (1+f j)) atTop
      (𝓝 ((gammaMass 0 r a b)⁻¹)) := by
    simpa [f,gammaMass,inv_div,mul_comm (Gamma (a+b))] using gamma_product_limit ha' hr hb
  have HL := H.log (inv_ne_zero (mass_pos 0 hr ha' hb).ne')
  rw [log_inv] at HL
  have HS : Tendsto (fun n : ℕ ↦ ∑ j ∈ Finset.range (n+1), log (1+f j)) atTop
      (𝓝 (-log (gammaMass 0 r a b))) := by
    apply HL.congr'
    filter_upwards with n
    exact log_prod (fun j _ ↦ (add_pos one_pos (hf j)).ne')
  let A := a+2*(r+b)
  have hA : 0 < A := by dsimp [A]; positivity
  have lower (j : ℕ) : r*b * ((A+(j : ℝ))⁻¹-(A+(j : ℝ)+1)⁻¹) ≤ log (1+f j) := by
    have p : 0 < A+(j : ℝ) := by positivity
    have q : 0 < A+(j : ℝ)+1 := by positivity
    have h₁ : (A+(j : ℝ))⁻¹-(A+(j : ℝ)+1)⁻¹ = 1/((A+j)*(A+j+1)) := by
      field_simp [p.ne',q.ne']
      ring
    rw [h₁, mul_one_div]
    have h₂ := one_sub_inv_le_log_of_pos (add_pos one_pos (hf j))
    have h₃ : 1-(1+f j)⁻¹ = r*b/((a+j)*(a+r+b+j)+r*b) := by
      have hd : 0 < (a+(j : ℝ))*(a+r+b+(j : ℝ)) := by positivity
      have hf' : 0 < 1+f j := add_pos one_pos (hf j)
      dsimp [f] at hf' ⊢
      field_simp [hd.ne',hf'.ne']
      ring
    rw [h₃] at h₂
    apply le_trans _ h₂
    apply div_le_div_of_nonneg_left (by positivity) (by positivity)
    dsimp [A]
    have hj := Nat.cast_nonneg (α := ℝ) j
    nlinarith only [mul_nonneg ha'.le (add_nonneg hr.le hb.le), sq_nonneg r,
      sq_nonneg b, mul_nonneg hr.le hb.le, mul_nonneg hj (add_nonneg hr.le hb.le),
      ha', hr, hb, hj]
  have upper (ha : 1 < a) (j : ℕ) :
      log (1+f j) ≤ r*b*((a+(j : ℝ)-1)⁻¹-(a+(j : ℝ))⁻¹) := by
    have p : 0 < a+(j : ℝ)-1 := by linarith [Nat.cast_nonneg (α := ℝ) j]
    have q : 0 < a+(j : ℝ) := by positivity
    have h₁ : (a+(j : ℝ)-1)⁻¹-(a+(j : ℝ))⁻¹ = 1/((a+j-1)*(a+j)) := by
      field_simp [p.ne',q.ne']
      ring
    rw [h₁,mul_one_div]
    have h₂ := log_le_sub_one_of_pos (add_pos one_pos (hf j))
    have h₃ : log (1+f j) ≤ f j := by linarith only [h₂]
    apply h₃.trans
    unfold f
    apply div_le_div_of_nonneg_left (by positivity) (mul_pos p q)
    nlinarith only [mul_pos q (show 0 < r+b+1 by positivity)]
  have telescope (c : ℝ) (n : ℕ) :
      ∑ j ∈ Finset.range n, ((c+(j : ℝ))⁻¹-(c+(j : ℝ)+1)⁻¹) =
        c⁻¹-(c+(n : ℝ))⁻¹ := by
    induction n with
    | zero => simp
    | succ n ih =>
      rw [Finset.sum_range_succ,ih,Nat.cast_succ,← add_assoc]
      ring
  have ht (c : ℝ) : Tendsto (fun n : ℕ ↦ (c+((n+1 : ℕ) : ℝ))⁻¹) atTop (𝓝 0) := by
    apply tendsto_inv_atTop_zero.comp
    apply tendsto_atTop_add_const_left
    exact tendsto_natCast_atTop_atTop.comp (tendsto_atTop_mono (fun n ↦ Nat.le_succ n) tendsto_id)
  constructor
  · have h := (tendsto_const_nhds (x := A⁻¹) |>.sub (ht A)).const_mul (r*b)
    simp only [sub_zero,← div_eq_mul_inv] at h
    apply le_of_tendsto_of_tendsto h HS
    filter_upwards with n
    rw [← telescope A, Finset.mul_sum]
    exact Finset.sum_le_sum fun j _ ↦ lower j
  · intro ha
    have h := (tendsto_const_nhds (x := (a-1)⁻¹) |>.sub (ht (a-1))).const_mul (r*b)
    simp only [sub_zero,← div_eq_mul_inv] at h
    apply le_of_tendsto_of_tendsto HS h
    filter_upwards with n
    rw [← telescope (a-1), Finset.mul_sum]
    exact Finset.sum_le_sum fun j _ ↦ by
      rw [show a-1+(j : ℝ) = a+j-1 by ring, sub_add_cancel]
      exact upper ha j

/-- The jointly growing shape corner has a normalized Poisson trace
whenever (rb/a) converges to a finite rate. -/
theorem growing_poisson_trace {ι : Type*} {F : Filter ι} {r a b : ι → ℝ}
    {ell : ℝ} (hr : Tendsto r F atTop) (ha : Tendsto a F atTop) (hb : Tendsto b F atTop)
    (hR : Tendsto (fun t ↦ r t*b t/a t) F (𝓝 ell)) (k : ℕ) :
    Tendsto (fun t ↦ gammaMass k (r t) (a t) (b t)) F
      (𝓝 (exp (-ell)*ell^k/k.factorial)) := by
  have hr0 := hr.eventually_gt_atTop (0 : ℝ)
  have ha0 := ha.eventually_gt_atTop (1 : ℝ)
  have hb0 := hb.eventually_gt_atTop (0 : ℝ)
  have hra : Tendsto (fun t ↦ r t/a t) F (𝓝 0) := by
    have H := hR.div_atTop hb
    apply H.congr'
    filter_upwards [hb0] with t ht
    change r t*b t/a t/b t = _
    field_simp [ht.ne']
  have hba : Tendsto (fun t ↦ b t/a t) F (𝓝 0) := by
    have H := hR.div_atTop hr
    apply H.congr'
    filter_upwards [hr0] with t ht
    change r t*b t/a t/r t = _
    field_simp [ht.ne']
  have hA := tendsto_inv_atTop_zero.comp ha
  have hB : Tendsto (fun t ↦ 1+2*(r t/a t+b t/a t)) F (𝓝 1) := by
    simpa only [add_zero,mul_zero] using ((hra.add hba).const_mul 2).const_add 1
  have hC : Tendsto (fun t ↦ 1-(a t)⁻¹) F (𝓝 1) := by
    simpa only [sub_zero,Function.comp_def] using (tendsto_const_nhds (x := (1 : ℝ))).sub hA
  have hL : Tendsto (fun t ↦ r t*b t/(a t+2*(r t+b t))) F (𝓝 ell) := by
    have H := hR.div hB one_ne_zero
    rw [div_one] at H
    apply H.congr'
    filter_upwards [hr0,ha0,hb0] with t hrt hat hbt
    have hap : 0 < a t := zero_lt_one.trans hat
    change (r t*b t/a t)/(1+2*(r t/a t+b t/a t)) = _
    field_simp [hap.ne', (show 0 < a t+2*(r t+b t) by positivity).ne']
    <;> ring
  have hU : Tendsto (fun t ↦ r t*b t/(a t-1)) F (𝓝 ell) := by
    have H := hR.div hC one_ne_zero
    rw [div_one] at H
    apply H.congr'
    filter_upwards [ha0] with t hat
    have hap : 0 < a t := zero_lt_one.trans hat
    change (r t*b t/a t)/(1-(a t)⁻¹) = _
    field_simp [hap.ne',(sub_pos.mpr hat).ne']
  have h0log : Tendsto (fun t ↦ -log (gammaMass 0 (r t) (a t) (b t))) F (𝓝 ell) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hL hU
    · filter_upwards [hr0,ha0,hb0] with t hr ha hb
      exact (gamma_zero_bounds hr (zero_lt_one.trans ha) hb).1
    · filter_upwards [hr0,ha0,hb0] with t hr ha hb
      exact (gamma_zero_bounds hr (zero_lt_one.trans ha) hb).2 ha
  have h0 : Tendsto (fun t ↦ gammaMass 0 (r t) (a t) (b t)) F (𝓝 (exp (-ell))) := by
    apply (continuous_exp.continuousAt.tendsto.comp h0log.neg).congr'
    filter_upwards [hr0,ha0,hb0] with t hrt hat hbt
    change exp (-(-log (gammaMass 0 (r t) (a t) (b t)))) = _
    rw [neg_neg,exp_log (mass_pos 0 hrt (zero_lt_one.trans hat) hbt)]
  have hfac (j : ℕ) :
      Tendsto (fun t ↦ (r t+j)*(b t+j)/((a t+r t+b t+j)*((j : ℝ)+1))) F (𝓝 (ell/(j+1))) := by
    have hR' := ((tendsto_inv_atTop_zero.comp hr).const_mul (j : ℝ)).const_add 1
    have hB' := ((tendsto_inv_atTop_zero.comp hb).const_mul (j : ℝ)).const_add 1
    have hC' := ((hra.add hba).add (hA.const_mul (j : ℝ))).const_add 1
    simp only [mul_zero,add_zero] at hR' hB' hC'
    have H := (((hR.mul hR').mul hB').div hC' one_ne_zero).div_const ((j : ℝ)+1)
    simp only [mul_one,div_one] at H
    apply H.congr'
    filter_upwards [hr0,ha0,hb0] with t hrt hat hbt
    have hap : 0 < a t := zero_lt_one.trans hat
    change (r t*b t/a t*(1+(j : ℝ)*(r t)⁻¹)*(1+(j : ℝ)*(b t)⁻¹)) /
      (1+(r t/a t+b t/a t+(j : ℝ)*(a t)⁻¹))/((j : ℝ)+1) = _
    field_simp [hap.ne',hrt.ne',hbt.ne']
    <;> ring
  have hp := h0.mul (tendsto_finsetProd (Finset.range k) (fun j _ ↦ hfac j))
  have he : (∏ j ∈ Finset.range k, ell/((j : ℝ)+1)) = ell^k/k.factorial := by
    rw [Finset.prod_div_distrib,Finset.prod_const,Finset.card_range,
      Nat.factorial_eq_prod_range_add_one, Nat.cast_prod]
    simp only [Nat.cast_add,Nat.cast_one]
  rw [he,← mul_div_assoc] at hp
  simpa only [gammaMass,Finset.range_zero,Finset.prod_empty,mul_one] using hp

private theorem swap_mass (k : ℕ) (r a b : ℝ) : gammaMass k r a b = gammaMass k b a r := by
  simp only [gammaMass,add_right_comm a r b,mul_comm (Gamma (a+r)),mul_comm (a := r+_)]

private theorem zero_antitone {r R a b : ℝ} (hr : 0 < r) (hR : r ≤ R)
    (ha : 0 < a) (hb : 0 < b) :
    gammaMass 0 R a b ≤ gammaMass 0 r a b := by
  have hR' := hr.trans_le hR
  let F (u : ℝ) (j : ℕ) := 1+u*b/((a+(j : ℝ))*(a+u+b+(j : ℝ)))
  have H (u : ℝ) (hu : 0 < u) :
      Tendsto (fun n : ℕ ↦ ∏ j ∈ Finset.range (n+1), F u j) atTop
        (𝓝 ((gammaMass 0 u a b)⁻¹)) := by
    simpa [F,gammaMass,inv_div,mul_comm (Gamma (a+b))] using gamma_product_limit ha hu hb
  have he : (gammaMass 0 r a b)⁻¹ ≤ (gammaMass 0 R a b)⁻¹ := by
    apply le_of_tendsto_of_tendsto (H r hr) (H R hR')
    filter_upwards with n
    apply Finset.prod_le_prod₀ (fun j _ ↦ by unfold F; positivity)
    intro j _
    unfold F
    apply add_le_add_right _ _
    apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
    have h := mul_nonneg (sub_nonneg.mpr hR)
      (show 0 ≤ b*(a+(j : ℝ))*(a+b+j) by positivity)
    nlinarith only [h]
  exact (inv_le_inv₀ (mass_pos 0 hr ha hb) (mass_pos 0 hR' ha hb)).mp he

/-- The negative-binomial trace holds on the moving finite-size chart
when beta grows and alpha divided by alpha plus beta converges. -/
theorem moving_finite_size_trace {ι : Type*} {F : Filter ι} {r a b : ι → ℝ}
    {R p : ℝ} (hR : 0 < R) (hp : p ∈ Icc 0 1)
    (hr : Tendsto r F (𝓝 R)) (ha : ∀ᶠ t in F, 0 < a t) (hb : Tendsto b F atTop)
    (hP : Tendsto (fun t ↦ a t/(a t+b t)) F (𝓝 p)) (k : ℕ) :
    Tendsto (fun t ↦ gammaMass k (r t) (a t) (b t)) F (𝓝 (faceMass k R p)) := by
  let T (t : ι) := a t+b t
  have hb0 := hb.eventually_gt_atTop (0 : ℝ)
  have hT : Tendsto T F atTop := by
    apply tendsto_atTop_mono' _ ?_ hb
    filter_upwards [ha] with t ht
    exact le_add_of_nonneg_left ht.le
  have hz (u : ℝ) (hu : 0 < u) :
      Tendsto (fun t ↦ gammaMass 0 u (a t) (b t)) F (𝓝 (p^u)) := by
    simpa only [swap_mass 0 u,Finset.range_zero,Finset.prod_empty,mul_one] using
      held_beta_growing_total hu hp (ha.and hb0) hT hP 0
  have hpow : ContinuousAt (fun t : ℝ ↦ p^t) R := by
    by_cases e : p = 0
    · apply (continuousAt_const (y := (0 : ℝ))).congr_of_eventuallyEq
      filter_upwards [Ioi_mem_nhds hR] with t ht
      have ht' : 0 < t := ht
      simp [e,zero_rpow ht'.ne']
    · exact continuousAt_const_rpow e
  have hv : ∀ᶠ u : ℝ in 𝓝[>] R, R < u :=
    self_mem_nhdsWithin
  have hv' : ∀ᶠ u : ℝ in 𝓝[<] R, 0 < u ∧ u < R :=
    (show ∀ᶠ u : ℝ in 𝓝[<] R, u ∈ Ioi 0 from nhdsWithin_le_nhds (Ioi_mem_nhds hR)).and self_mem_nhdsWithin
  have hZ : Tendsto (fun t ↦ gammaMass 0 (r t) (a t) (b t)) F (𝓝 (p^R)) := by
    rw [tendsto_order]
    constructor
    · intro q hq
      have H : Tendsto (fun u : ℝ ↦ p^u) (𝓝[>] R) (𝓝 (p^R)) := hpow.continuousWithinAt
      obtain ⟨u,hu,hqu⟩ := (hv.and (H.eventually (lt_mem_nhds hq))).exists
      have hu' : R < u := hu
      filter_upwards [hr.eventually (Ioo_mem_nhds hR hu'),ha,hb0,
        (hz u (hR.trans hu')).eventually (lt_mem_nhds hqu)] with t hrt hat hbt ht
      exact ht.trans_le (zero_antitone hrt.1 hrt.2.le hat hbt)
    · intro q hq
      have H : Tendsto (fun u : ℝ ↦ p^u) (𝓝[<] R) (𝓝 (p^R)) := hpow.continuousWithinAt
      obtain ⟨u,⟨hu0,hu⟩,huq⟩ := (hv'.and (H.eventually (gt_mem_nhds hq))).exists
      filter_upwards [hr.eventually (lt_mem_nhds hu),ha,hb0,
        (hz u hu0).eventually (gt_mem_nhds huq)] with t hrt hat hbt ht
      exact (zero_antitone hu0 hrt.le hat hbt).trans_lt ht
  have hB : Tendsto (fun t ↦ b t/T t) F (𝓝 (1-p)) := by
    have H := (tendsto_const_nhds (x := (1 : ℝ))).sub hP
    apply H.congr'
    filter_upwards [ha,hb0] with t hat hbt
    change 1-a t/T t = b t/T t
    have ht : 0 < T t := by dsimp [T]; positivity
    field_simp [ht.ne']
    dsimp [T]
    ring
  have hI := tendsto_inv_atTop_zero.comp hT
  have hF (j : ℕ) : Tendsto (fun t ↦
      (r t+j)*(b t+j)/((a t+r t+b t+j)*((j : ℝ)+1))) F
      (𝓝 ((1-p)*(R+j)/((j : ℝ)+1))) := by
    have hDen := (hr.add_const (j : ℝ)).mul hI
    have H := ((hr.add_const (j : ℝ)).mul (hB.add (hI.const_mul (j : ℝ)))).div
      ((hDen.const_add 1).mul_const ((j : ℝ)+1)) (by simp; positivity)
    simp only [mul_zero,add_zero,one_mul,mul_comm (R+(j : ℝ)) (1-p)] at H
    apply H.congr'
    filter_upwards [ha,hb0,hr.eventually (lt_mem_nhds hR)] with t hat hbt hrt
    have ht : 0 < T t := by dsimp [T]; positivity
    change (r t+j)*(b t/T t+(j : ℝ)*(T t)⁻¹) /
      ((1+(r t+j)*(T t)⁻¹)*((j : ℝ)+1)) = _
    dsimp [T] at *
    field_simp [ht.ne',(show 0 < a t+r t+b t+(j : ℝ) by positivity).ne']
    <;> ring
  simpa only [gammaMass,faceMass,Finset.range_zero,Finset.prod_empty,mul_one] using
    hZ.mul (tendsto_finsetProd (Finset.range k) (fun j _ ↦ hF j))

private theorem compact_positive_scale (r : ℕ → ℝ) (hr : ∀ j, 0 < r j) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      (Tendsto (r ∘ φ) atTop atTop ∨
        ∃ A ≥ 0, Tendsto (r ∘ φ) atTop (𝓝 A)) := by
  let u (j : ℕ) := (r j+1)⁻¹
  have hu j : u j ∈ Icc (0 : ℝ) 1 :=
    ⟨inv_nonneg.mpr (add_pos (hr j) one_pos).le,
      inv_le_one_of_one_le₀ (le_add_of_nonneg_left (hr j).le)⟩
  obtain ⟨U,hU,φ,hφ,hlim⟩ := isCompact_Icc.tendsto_subseq hu
  have he (j : ℕ) : ((u ∘ φ) j)⁻¹ - 1 = (r ∘ φ) j := by simp [u, Function.comp_def]
  refine ⟨φ,hφ,?_⟩
  by_cases hz : U = 0
  · left
    have h := tendsto_nhdsWithin_iff.mpr ⟨hz ▸ hlim,
      Eventually.of_forall fun j ↦ show (u ∘ φ) j ∈ Ioi 0 from
        inv_pos.mpr (add_pos (hr (φ j)) one_pos)⟩
    have H : Tendsto (fun j ↦ ((u ∘ φ) j)⁻¹ - 1) atTop atTop := by
      simpa only [sub_eq_add_neg, Pi.inv_apply] using
        tendsto_atTop_add_const_right atTop (-1 : ℝ) h.inv_tendsto_nhdsGT_zero
    exact H.congr he
  · right
    refine ⟨U⁻¹-1, sub_nonneg.mpr ((one_le_inv₀ (lt_of_le_of_ne hU.1 (Ne.symm hz))).mpr hU.2),?_⟩
    simpa only [he] using (hlim.inv₀ hz).sub_const 1

private theorem cell_rate_envelope (k : ℕ) {r a b δ : ℝ}
    (hδ : 0 < δ) (hr : δ ≤ r) (ha : 0 < a) (hb : δ ≤ b) :
    let q := r*b/(a+r+b)
    gammaMass k r a b ≤ exp (-q/2)*q^k*(∏ j ∈ Finset.range k, (1+(j : ℝ)/δ)^2) := by
  intro q
  have hr' := hδ.trans_le hr
  have hb' := hδ.trans_le hb
  have hq : 0 < q := by unfold q; positivity
  have dz : gammaMass 0 r a b ≤ exp (-q/2) := by
    have h := (gamma_zero_bounds hr' ha hb').1
    rw [← exp_log (mass_pos 0 hr' ha hb'),exp_le_exp]
    apply le_of_neg_le_neg
    rw [neg_div,neg_neg]
    apply le_trans _ h
    dsimp [q]
    rw [div_div]
    exact div_le_div_of_nonneg_left (by positivity) (by positivity) (by linarith)
  let f (j : ℕ) := (r+(j : ℝ))*(b+(j : ℝ))/((a+r+b+(j : ℝ))*((j : ℝ)+1))
  have hf (j : ℕ) : f j ≤ q*(1+(j : ℝ)/δ)^2 := by
    have he : f j = q*((1+(j : ℝ)/r)*(1+(j : ℝ)/b)) *
        ((a+r+b)/(a+r+b+(j : ℝ))) / ((j : ℝ)+1) := by
      unfold f q
      field_simp [hr'.ne',hb'.ne',(show 0 < a+r+b by positivity).ne']
    rw [he]
    have h1 := div_le_div_of_nonneg_left (Nat.cast_nonneg (α := ℝ) j) hδ hr
    have h2 := div_le_div_of_nonneg_left (Nat.cast_nonneg (α := ℝ) j) hδ hb
    have h3 : ((a+r+b)/(a+r+b+(j : ℝ))) ≤ 1 :=
      (div_le_one (by positivity)).mpr (le_add_of_nonneg_right (Nat.cast_nonneg _))
    have h4 : 1 ≤ (j : ℝ)+1 := le_add_of_nonneg_left (Nat.cast_nonneg _)
    calc
      _ ≤ q*((1+(j : ℝ)/r)*(1+(j : ℝ)/b)) :=
        div_le_self (by positivity) h4 |>.trans (mul_le_of_le_one_right (by positivity) h3)
      _ ≤ q*(1+(j : ℝ)/δ)^2 := by
        rw [pow_two]
        exact mul_le_mul_of_nonneg_left (mul_le_mul (by linarith only [h1])
          (by linarith only [h2]) (by positivity) (by positivity)) hq.le
  have E : gammaMass k r a b = gammaMass 0 r a b * ∏ j ∈ Finset.range k, f j := by
    simp only [gammaMass,Finset.range_zero,Finset.prod_empty,mul_one,f]
  rw [E]
  calc
    _ ≤ exp (-q/2)*(∏ j ∈ Finset.range k, q*(1+(j : ℝ)/δ)^2) := by
      apply mul_le_mul dz
        (Finset.prod_le_prod₀ (fun j _ ↦ by unfold f; positivity) (fun j _ ↦ hf j))
      · exact Finset.prod_nonneg fun j _ ↦ by unfold f; positivity
      · positivity
    _ = _ := by rw [Finset.prod_mul_distrib,Finset.prod_const,Finset.card_range]; ring

private theorem bound_rate_limit {r a b : ℕ → ℝ} {δ e : ℝ}
    (hδ : 0 < δ) (hr : ∀ j, 0 < r j) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (hbase : ∀ᶠ j in atTop, δ ≤ r j ∧ δ ≤ b j)
    {k : ℕ} (hk : 0 < k) (he : 0 < e)
    (hm : ∀ᶠ j in atTop, e ≤ gammaMass k (r j) (a j) (b j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ Q > 0,
      Tendsto (fun j ↦ r (φ j)*b (φ j)/(a (φ j)+r (φ j)+b (φ j))) atTop (𝓝 Q) := by
  let q j := r j*b j/(a j+r j+b j)
  have hq j : 0 < q j := by unfold q; have := hr j; have := ha j; have := hb j; positivity
  obtain ⟨φ,hφ,hQ | ⟨Q,hQ,hL⟩⟩ := compact_positive_scale q hq
  · exfalso
    let C := ∏ j ∈ Finset.range k, (1+(j : ℝ)/δ)^2
    have H : Tendsto (fun t : ℝ ↦ exp (-t/2)*t^k*C) atTop (𝓝 0) := by
      have H := (tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero (k : ℝ) (1/2) (by norm_num)).mul_const C
      rw [zero_mul] at H
      apply H.congr
      intro t
      rw [rpow_natCast, show -(1/2 : ℝ)*t = -t/2 by ring,mul_comm (t^k)]
    have hE := (H.comp hQ).eventually (gt_mem_nhds he)
    have hF := hφ.tendsto_atTop.eventually hm
    have hG := hφ.tendsto_atTop.eventually hbase
    obtain ⟨j,⟨hj,hj'⟩,hj''⟩ := ((hE.and hF).and hG).exists
    exact (not_lt_of_ge (hj'.trans (cell_rate_envelope k hδ hj''.1 (ha _) hj''.2))) hj
  · refine ⟨φ,hφ, Q,?_ ,hL⟩
    by_contra! H
    have hz : Q = 0 := le_antisymm H hQ
    let C := ∏ j ∈ Finset.range k, (1+(j : ℝ)/δ)^2
    have hC : ContinuousAt (fun t : ℝ ↦ exp (-t/2)*t^k*C) 0 := by fun_prop
    have hlim : Tendsto (fun j ↦ exp (-(q (φ j))/2)*(q (φ j))^k*C) atTop (𝓝 0) := by
      simpa [zero_pow hk.ne',hz,Function.comp_def] using hC.tendsto.comp (hz ▸ hL)
    have hh : e ≤ 0 := by
      apply ge_of_tendsto hlim
      filter_upwards [hφ.tendsto_atTop.eventually hm,hφ.tendsto_atTop.eventually hbase] with j hj hbase
      exact hj.trans (cell_rate_envelope k hδ hbase.1 (ha _) hbase.2)
    exact he.not_ge hh

private theorem gamma_at_pos {z : ℝ} (hz : 0 < z) : ContinuousAt Gamma z :=
  (differentiableAt_Gamma (fun j ↦ by
    have : (0 : ℝ) ≤ j := Nat.cast_nonneg _
    linarith)).continuousAt

private theorem vanishing_alpha_bounded_numerators {ι : Type*} {F : Filter ι}
    {r a b : ι → ℝ} {R B : ℝ} (hR : 0 < R) (hB : 0 < B)
    (hr : Tendsto r F (𝓝 R)) (ha : Tendsto a F (𝓝 0)) (hb : Tendsto b F (𝓝 B))
    (ha' : ∀ᶠ t in F, 0 < a t) (k : ℕ) :
    Tendsto (fun t ↦ gammaMass k (r t) (a t) (b t)) F (𝓝 0) := by
  have G {f : ι → ℝ} {z : ℝ} (hz : 0 < z) (hf : Tendsto f F (𝓝 z)) :
      Tendsto (fun t ↦ Gamma (f t)) F (𝓝 (Gamma z)) :=
    (gamma_at_pos hz).tendsto.comp hf
  have hAB : Tendsto (fun t ↦ a t+b t) F (𝓝 B) := by simpa only [zero_add] using ha.add hb
  have hAR : Tendsto (fun t ↦ a t+r t) F (𝓝 R) := by simpa only [zero_add] using ha.add hr
  have hARB := hAR.add hb
  have hA1 : Tendsto (fun t ↦ a t+1) F (𝓝 1) := by simpa only [zero_add] using ha.add_const 1
  have H := ((ha.mul (G hB hAB)).mul (G hR hAR)).div
    ((G one_pos hA1).mul (G (add_pos hR hB) hARB))
    (mul_pos (Gamma_pos_of_pos one_pos) (Gamma_pos_of_pos (add_pos hR hB))).ne'
  simp only [zero_mul,zero_div] at H
  have H0 : Tendsto (fun t ↦ gammaMass 0 (r t) (a t) (b t)) F (𝓝 0) := by
    apply H.congr'
    filter_upwards [ha'] with t ht
    change a t*Gamma (a t+b t)*Gamma (a t+r t) /
      (Gamma (a t+1)*Gamma (a t+r t+b t)) = _
    simp only [gammaMass,Finset.range_zero,Finset.prod_empty,mul_one,Gamma_add_one ht.ne']
    by_cases h : Gamma (a t+r t+b t) = 0
    · simp [h]
    · field_simp [ht.ne',(Gamma_pos_of_pos ht).ne',h]
  have hfac (j : ℕ) :
      Tendsto (fun t ↦ (r t+j)*(b t+j)/((a t+r t+b t+j)*((j : ℝ)+1))) F
        (𝓝 ((R+j)*(B+j)/((R+B+j)*((j : ℝ)+1)))) :=
    ((hr.add_const _).mul (hb.add_const _)).div
      ((hARB.add_const _).mul_const _) (by positivity)
  simpa only [gammaMass,Finset.range_zero,Finset.prod_empty,mul_one,zero_mul] using
    H0.mul (tendsto_finsetProd (Finset.range k) (fun j _ ↦ hfac j))

private theorem poisson_if_two_grow {ι : Type*} {F : Filter ι} {r a b : ι → ℝ} {Q : ℝ}
    (hr : Tendsto r F atTop) (hb : Tendsto b F atTop) (ha : ∀ᶠ j in F, 0 < a j)
    (hQ : Tendsto (fun j ↦ r j*b j/(a j+r j+b j)) F (𝓝 Q)) (k : ℕ) :
    Tendsto (fun t ↦ gammaMass k (r t) (a t) (b t)) F
      (𝓝 (exp (-Q)*Q^k/k.factorial)) := by
  let S (j : ι) := a j+r j+b j
  let q (j : ι) := r j*b j/S j
  have hr0 := hr.eventually_gt_atTop (0 : ℝ)
  have hb0 := hb.eventually_gt_atTop (0 : ℝ)
  have hS : Tendsto S F atTop := by
    apply tendsto_atTop_mono' _ ?_ hr
    filter_upwards [ha,hb0] with t ht hu
    unfold S
    linarith
  have hP : Tendsto (fun t ↦ a t/S t) F (𝓝 1) := by
    have H := (tendsto_const_nhds (x := (1 : ℝ))).sub ((hQ.div_atTop hr).add (hQ.div_atTop hb))
    simp only [add_zero,sub_zero] at H
    apply H.congr'
    filter_upwards [ha,hr0,hb0] with t ha hr hb
    have hS0 : 0 < S t := by unfold S; positivity
    change 1-(q t/r t+q t/b t) = _
    unfold q
    field_simp [hr.ne',hb.ne',hS0.ne']
    unfold S
    ring
  have hA : Tendsto a F atTop := by
    apply (hP.pos_mul_atTop one_pos hS).congr'
    filter_upwards [hS.eventually_gt_atTop (0 : ℝ)] with t ht
    exact div_mul_cancel₀ _ ht.ne'
  have hR : Tendsto (fun t ↦ r t*b t/a t) F (𝓝 Q) := by
    have H := hQ.div hP one_ne_zero
    rw [div_one] at H
    apply H.congr'
    filter_upwards [ha,hS.eventually_gt_atTop (0 : ℝ)] with t ha hs
    change q t/(a t/S t) = _
    unfold q
    field_simp [ha.ne',hs.ne']
  exact growing_poisson_trace hr hA hb hR k

/-- On a canonical escaping sequence, a positive lower bound at one
positive count forces a negative-binomial or Poisson subsequence. -/
theorem positive_escaping_subsequence {r a b : ℕ → ℝ}
    (hr : ∀ j, 0 < r j) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (hcanon : ∀ j, r j ≤ b j)
    (hEsc : ∀ δ M : ℝ, 0 < δ → ∀ᶠ j in atTop,
      ¬ (r j ∈ Icc δ M ∧ a j ∈ Icc δ M ∧ b j ∈ Icc δ M))
    {k : ℕ} (hk : 0 < k) {e : ℝ} (he : 0 < e)
    (hm : ∀ᶠ j in atTop, e ≤ gammaMass k (r j) (a j) (b j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ R > 0, ∃ p ∈ Ioo (0 : ℝ) 1, ∀ m,
        Tendsto (fun j ↦ gammaMass m (r (φ j)) (a (φ j)) (b (φ j))) atTop (𝓝 (faceMass m R p))) ∨
      (∃ Q > 0, ∀ m,
        Tendsto (fun j ↦ gammaMass m (r (φ j)) (a (φ j)) (b (φ j))) atTop
          (𝓝 (exp (-Q)*Q^m/m.factorial)))) := by
  let δ := min e 1
  have hδ : 0 < δ := lt_min he one_pos
  have hbase : ∀ᶠ j in atTop, δ ≤ r j ∧ δ ≤ b j := by
    filter_upwards [hm] with j hj
    have h : δ ≤ r j := by
      by_cases H : r j ≤ 1
      · exact (min_le_left _ _).trans (hj.trans ((D7BNBinom.small_numerator_mass_bound hk
          (hr j) (ha j) (hb j)).1 H))
      · exact (min_le_right _ _).trans (le_of_lt (lt_of_not_ge H))
    exact ⟨h,h.trans (hcanon j)⟩
  obtain ⟨φ,hφ,Q,hQ,hQL⟩ := bound_rate_limit hδ hr ha hb hbase hk he hm
  obtain ⟨ψ,hψ,hR | ⟨R,hR,hRL⟩⟩ := compact_positive_scale (r ∘ φ) (fun _ ↦ hr _)
  · let τ := φ ∘ ψ
    have hτ : StrictMono τ := hφ.comp hψ
    have H : Tendsto (b ∘ τ) atTop atTop :=
      tendsto_atTop_mono (fun j ↦ hcanon (τ j)) hR
    exact ⟨τ,hτ,Or.inr ⟨Q,hQ,fun m ↦ poisson_if_two_grow hR H
      (Eventually.of_forall fun j ↦ ha (τ j)) (hQL.comp hψ.tendsto_atTop) m⟩⟩
  · let τ := φ ∘ ψ
    have hτ : StrictMono τ := hφ.comp hψ
    have hR' : 0 < R := hδ.trans_le (ge_of_tendsto hRL
      ((hτ.tendsto_atTop.eventually hbase).mono fun _ h ↦ h.1))
    obtain ⟨χ,hχ,hB | ⟨B,hB,hBL⟩⟩ := compact_positive_scale (b ∘ τ) (fun _ ↦ hb _)
    · let σ := τ ∘ χ
      have hσ : StrictMono σ := hτ.comp hχ
      let P (j : ℕ) := a (σ j)/(a (σ j)+b (σ j))
      have hP j : P j ∈ Icc 0 1 := by
        have ha' := ha (σ j)
        have hb' := hb (σ j)
        exact ⟨div_nonneg ha'.le (add_pos ha' hb').le,
          (div_le_one (add_pos ha' hb')).mpr (le_add_of_nonneg_right hb'.le)⟩
      obtain ⟨p,hp,η,hη,hPL⟩ := isCompact_Icc.tendsto_subseq hP
      have hη' : StrictMono (σ ∘ η) := hσ.comp hη
      have H (m : ℕ) :
          Tendsto (fun j ↦ gammaMass m (r (σ (η j))) (a (σ (η j))) (b (σ (η j)))) atTop
            (𝓝 (faceMass m R p)) :=
        moving_finite_size_trace hR' hp (hRL.comp (hχ.comp hη).tendsto_atTop)
          (Eventually.of_forall fun _ ↦ ha _) (hB.comp hη.tendsto_atTop) hPL m
      have hPos : 0 < faceMass k R p := he.trans_le
        (ge_of_tendsto (H k) (hη'.tendsto_atTop.eventually hm))
      have hp' : p ∈ Ioo (0 : ℝ) 1 := by
        by_contra! H'
        have eq : p = 0 ∨ p = 1 := by
          by_contra! h
          exact H' ⟨lt_of_le_of_ne hp.1 h.1.symm,lt_of_le_of_ne hp.2 h.2⟩
        rcases eq with rfl | rfl
        · simp [faceMass,zero_rpow hR'.ne'] at hPos
        · have hzero : (∏ j ∈ Finset.range k, ((1-(1 : ℝ))*(R+j)/((j : ℝ)+1))) = 0 :=
            Finset.prod_eq_zero (Finset.mem_range.mpr hk) (by simp)
          unfold faceMass at hPos
          rw [hzero,mul_zero] at hPos
          exact (lt_irrefl _) hPos
      exact ⟨σ ∘ η,hη',Or.inl ⟨R,hR',p,hp',H⟩⟩
    · exfalso
      let σ := τ ∘ χ
      have hσ : StrictMono σ := hτ.comp hχ
      have hB' : 0 < B := hδ.trans_le (ge_of_tendsto hBL
        ((hσ.tendsto_atTop.eventually hbase).mono fun _ h ↦ h.2))
      obtain ⟨η,hη,hcases⟩ := compact_positive_scale (a ∘ σ) (fun _ ↦ ha _)
      let υ := σ ∘ η
      have hυ : StrictMono υ := hσ.comp hη
      have hR₂ : Tendsto (r ∘ υ) atTop (𝓝 R) := hRL.comp (hχ.comp hη).tendsto_atTop
      have hB₂ : Tendsto (b ∘ υ) atTop (𝓝 B) := hBL.comp hη.tendsto_atTop
      have hQ₂ := hQL.comp (hψ.comp (hχ.comp hη)).tendsto_atTop
      rcases hcases with hA | ⟨A,hA,hAL⟩
      · have hT : Tendsto (fun j ↦ a (υ j)+r (υ j)+b (υ j)) atTop atTop := by
          apply tendsto_atTop_mono _ hA
          intro j
          change a (υ j) ≤ a (υ j)+r (υ j)+b (υ j)
          linarith [hr (υ j),hb (υ j)]
        exact hQ.ne' (tendsto_nhds_unique hQ₂ ((hR₂.mul hB₂).div_atTop hT))
      · by_cases hA₀ : A = 0
        · have H := vanishing_alpha_bounded_numerators hR' hB' hR₂ (hA₀ ▸ hAL) hB₂
            (Eventually.of_forall fun j ↦ ha (υ j)) k
          exact he.not_ge (ge_of_tendsto H (hυ.tendsto_atTop.eventually hm))
        · have hA' : 0 < A := lt_of_le_of_ne hA (Ne.symm hA₀)
          let l := min R (min A B)/2
          let u := max R (max A B)+1
          have hl : 0 < l := div_pos (lt_min hR' (lt_min hA' hB')) (by norm_num)
          have ht (v : ℝ) (h1 : min R (min A B) ≤ v) (h2 : v ≤ max R (max A B)) :
              Icc l u ∈ 𝓝 v := by
            have hmin : 0 < min R (min A B) := lt_min hR' (lt_min hA' hB')
            exact Icc_mem_nhds ((show l < min R (min A B) by dsimp [l]; linarith).trans_le h1)
              (h2.trans_lt (lt_add_of_pos_right _ one_pos))
          have h := hυ.tendsto_atTop.eventually (hEsc l u hl)
          have hr' := hR₂.eventually (ht R (min_le_left _ _) (le_max_left _ _))
          have ha' := hAL.eventually (ht A ((min_le_right _ _).trans (min_le_left _ _))
            ((le_max_left _ _).trans (le_max_right _ _)))
          have hb' := hB₂.eventually (ht B ((min_le_right _ _).trans (min_le_right _ _))
            ((le_max_right _ _).trans (le_max_right _ _)))
          obtain ⟨j,⟨⟨hn,hr'⟩,ha'⟩,hb'⟩ := (((h.and hr').and ha').and hb').exists
          exact hn ⟨hr',ha',hb'⟩

private theorem faceMass_pos {b p : ℝ} (hb : 0 < b) (hp : p ∈ Ioo 0 1) (k : ℕ) :
    0 < faceMass k b p := by
  unfold faceMass
  refine mul_pos (rpow_pos_of_pos hp.1 _) (Finset.prod_pos fun (j : ℕ) _ ↦ ?_)
  have := sub_pos.mpr hp.2
  positivity

private theorem face_log {n : ℕ} (x : Fin n → ℕ) {b p : ℝ}
    (hb : 0 < b) (hp : p ∈ Ioo 0 1) :
    log (∏ i, faceMass (x i) b p) = NegBinomial.logLik x b p := by
  have hq : 0 < 1-p := sub_pos.mpr hp.2
  have eq (k : ℕ) :
      log (faceMass k b p) = b * log p + (k : ℝ)*log (1-p) +
        (∑ j ∈ Finset.range k, log (b+j)) - log (k.factorial : ℝ) := by
    unfold faceMass
    rw [log_mul (rpow_pos_of_pos hp.1 _).ne' (Finset.prod_pos fun (j : ℕ) _ ↦
        (show 0 < ((1-p)*(b+j)/((j : ℝ)+1)) by positivity)).ne',
      log_rpow hp.1, log_prod (fun (j : ℕ) _ ↦
        (show 0 < ((1-p)*(b+j)/((j : ℝ)+1)) by positivity).ne')]
    have H (j : ℕ) :
        log ((1-p)*(b+j)/((j : ℝ)+1)) =
          log (1-p) + log (b+j) - log ((j : ℝ)+1) := by
      rw [log_div (by positivity) (by positivity), log_mul hq.ne' (by positivity)]
    have hfact : (∑ j ∈ Finset.range k, log ((j : ℝ)+1)) = log (k.factorial : ℝ) := by
      induction k with
      | zero => simp
      | succ k ih =>
        rw [Finset.sum_range_succ, ih, Nat.factorial_succ, Nat.cast_mul, Nat.cast_succ,
          log_mul (by positivity) (by positivity), add_comm]
    simp only [H, Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_const,
      Finset.card_range, nsmul_eq_mul, hfact]
    ring
  rw [log_prod (fun i _ ↦ (faceMass_pos hb hp (x i)).ne')]
  simp only [eq, Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul]
  unfold NegBinomial.logLik NegBinomial.total NegBinomial.constant
  ring

private theorem poisson_height_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    {r : ℝ} (hr : 0 < r) (hm : 0 < NegBinomial.mean x) :
    (∏ i, exp (-r)*r^(x i)/(x i).factorial) ≤ exp (NegBinomial.poisson x) := by
  have hlog (i : Fin n) :
      log (exp (-r)*r^(x i)/(x i).factorial) =
        -r+(x i : ℝ)*log r-log ((x i).factorial : ℝ) := by
    rw [log_div (by positivity) (by positivity), log_mul (by positivity) (by positivity),
      log_exp, log_pow]
  have hp : 0 < ∏ i, exp (-r)*r^(x i)/(x i).factorial :=
    Finset.prod_pos fun i _ ↦ by positivity
  rw [← exp_log hp, exp_le_exp, log_prod (fun i _ ↦ by positivity)]
  simp_rw [hlog, Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.sum_mul]
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  let u := NegBinomial.mean x
  have hup : 0 < u := hm
  have he : (∑ i, (x i : ℝ)) = (n : ℝ)*u := by
    dsimp [u, NegBinomial.mean, NegBinomial.total]
    rw [mul_div_cancel₀ _ (Nat.cast_pos.mpr hn).ne']
  unfold NegBinomial.poisson NegBinomial.constant NegBinomial.total
  change (n : ℝ)*(-r)+(∑ i, (x i : ℝ))*log r-∑ i, log ((x i).factorial : ℝ) ≤
    (∑ i, (x i : ℝ))*log u-(n : ℝ)*u-∑ i, log ((x i).factorial : ℝ)
  rw [he]
  have H := log_le_sub_one_of_pos (div_pos hr hup)
  rw [log_div hr.ne' hup.ne'] at H
  have H' := mul_le_mul_of_nonneg_left H (mul_nonneg (Nat.cast_nonneg n) hup.le)
  rw [show (n : ℝ)*u*(r/u-1) = n*(r-u) by field_simp [hup.ne']] at H'
  linarith only [H']

private theorem nb_sup_bounds {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < NegBinomial.mean x) :
    let G := (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain
    G.Nonempty ∧ BddAbove G ∧
    (∀ a > 0, NegBinomial.profile x a ≤ sSup G) ∧
    NegBinomial.poisson x ≤ sSup G := by
  intro G
  have hP (a : ℝ) (ha : 0 < a) : NegBinomial.profile x a ∈ G :=
    ⟨(a,NegBinomial.prob x a),⟨ha,(NegBinomial.heldSize hn hm ha).1⟩,rfl⟩
  have hB : BddAbove G := by
    by_cases hv : NegBinomial.variance x ≤ NegBinomial.mean x
    · exact ⟨NegBinomial.poisson x,by
        rintro y ⟨q,hq,rfl⟩
        exact ((NegBinomial.poisson_supremum hn hm hv).1 q hq).le⟩
    · obtain ⟨q,⟨_,hq⟩,_⟩ := (NegBinomial.jointMLE_iff hn hm).mpr (lt_of_not_ge hv)
      exact hq.bddAbove
  refine ⟨⟨_,hP 1 one_pos⟩,hB,fun a ha ↦ le_csSup hB (hP a ha),?_⟩
  apply le_of_tendsto (NegBinomial.profile_tendsto_poisson hm)
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
  exact le_csSup hB (hP a ha)

private theorem mass_le_one (k : ℕ) {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    gammaMass k r a b ≤ 1 := by
  simpa using sum_le_hasSum {k} (fun i _ ↦ (mass_pos i hr ha hb).le)
    (D8BNBinomMixture.count_mass_normalized hr ha hb)

private theorem zero_mass_lt_one {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    gammaMass 0 r a b < 1 := by
  have H := (gamma_zero_bounds hr ha hb).1
  rw [← log_lt_log_iff (mass_pos 0 hr ha hb) one_pos,log_one]
  exact neg_pos.mp ((show 0 < r*b/(a+2*(r+b)) by positivity).trans_le H)

private theorem all_zero_height {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i = 0) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun z : ℝ × ℝ × ℝ ↦ ∏ i, gammaMass (x i) z.1 z.2.1 z.2.2
    IsLUB (L '' D) 1 ∧ ∀ z ∈ D, L z < 1 := by
  intro D L
  have hL (z : ℝ × ℝ × ℝ) (hz : z ∈ D) : L z < 1 := by
    simpa [hx,L] using pow_lt_one₀ (mass_pos 0 hz.1 hz.2.1 hz.2.2).le
      (zero_mass_lt_one hz.1 hz.2.1 hz.2.2) hn.ne'
  have hc : Tendsto (fun r : ℝ ↦ (1/(1+r))^n) (𝓝[>] 0) (𝓝 1) := by
    have H : ContinuousAt (fun r : ℝ ↦ (1/(1+r))^n) 0 := by fun_prop (disch := norm_num)
    have H' : Tendsto (fun r : ℝ ↦ (1/(1+r))^n) (𝓝[>] 0) (𝓝 ((1/(1+0 : ℝ))^n)) :=
      H.continuousWithinAt
    simpa using H'
  have H : Tendsto (fun r : ℝ ↦ L (r,1,1)) (𝓝[>] 0) (𝓝 1) := by
    apply hc.congr'
    filter_upwards [self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0)] with r hr
    have H : gammaMass 0 r 1 1 = 1/(1+r) := by
      simpa using (integer_held_shape_count_mass (b := 1) hr one_pos 0).1
    simp [L,hx,H]
  refine ⟨⟨?_,?_⟩,hL⟩
  · rintro _ ⟨z,hz,rfl⟩
    exact (hL z hz).le
  · intro y hy
    apply le_of_tendsto H
    filter_upwards [self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0)] with r hr
    exact hy ⟨(r,1,1),⟨hr,one_pos,one_pos⟩,rfl⟩

private theorem sup_face_reachable {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {H : ℝ}
    (hH : ∀ r > 0, ∀ a > 0, ∀ b > 0, (∏ i, gammaMass (x i) r a b) ≤ H) :
    exp (sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)) ≤ H := by
  have hm := (NegBinomial.mean_pos_iff hn x).mpr hx
  have H' := (D7BNBinom.all_free_face_lower_bounds x hH).1 1 one_pos (1/2)
    ⟨by norm_num,by norm_num⟩
  have hH0 : 0 < H := (Finset.prod_pos fun i _ ↦ faceMass_pos one_pos
    (by norm_num : (1/2 : ℝ) ∈ Ioo 0 1) (x i)).trans_le H'
  rw [← exp_log hH0,exp_le_exp]
  apply csSup_le (nb_sup_bounds hn x hm).1
  rintro _ ⟨⟨b,p⟩,hq,rfl⟩
  change NegBinomial.logLik x b p ≤ log H
  rw [← face_log x hq.1 hq.2]
  exact log_le_log (Finset.prod_pos fun i _ ↦ faceMass_pos hq.1 hq.2 (x i))
    ((D7BNBinom.all_free_face_lower_bounds x hH).1 b hq.1 p hq.2)

private theorem sample_mass_bound {n : ℕ} (x : Fin n → ℕ) (i : Fin n)
    {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    (∏ j, gammaMass (x j) r a b) ≤ gammaMass (x i) r a b := by
  classical
  rw [← Finset.prod_erase_mul _ _ (Finset.mem_univ i)]
  apply mul_le_of_le_one_left (mass_pos (x i) hr ha hb).le
  simpa only [Finset.prod_const_one] using Finset.prod_le_prod₀
    (g := fun _ ↦ (1 : ℝ)) (fun j _ ↦ (mass_pos (x j) hr ha hb).le)
    (fun j _ ↦ mass_le_one (x j) hr ha hb)

private theorem strict_exterior {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) {W : ℝ}
    (hW : exp (sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)) < W) :
    ∃ K : ℕ, let l := ((K : ℝ)+1)⁻¹
      let u := (K : ℝ)+1
      ∀ r > 0, ∀ a > 0, ∀ b > 0, r ≤ b → W ≤ (∏ i, gammaMass (x i) r a b) →
        r ∈ Icc l u ∧ a ∈ Icc l u ∧ b ∈ Icc l u := by
  classical
  by_contra h
  have bad (K : ℕ) : ∃ r > 0, ∃ a > 0, ∃ b > 0,
      r ≤ b ∧ W ≤ (∏ i, gammaMass (x i) r a b) ∧
      ¬ (r ∈ Icc (((K : ℝ)+1)⁻¹) ((K : ℝ)+1) ∧
        a ∈ Icc (((K : ℝ)+1)⁻¹) ((K : ℝ)+1) ∧
        b ∈ Icc (((K : ℝ)+1)⁻¹) ((K : ℝ)+1)) := by
    by_contra h'
    apply h
    refine ⟨K,fun r hr a ha b hb hsort hmass ↦ ?_⟩
    exact not_not.mp (fun hbox ↦ h' ⟨r,hr,a,ha,b,hb,hsort,hmass,hbox⟩)
  choose r hr a ha b hb hsort hmass hbox using bad
  have hEsc (δ M : ℝ) (hδ : 0 < δ) :
      ∀ᶠ j in atTop, ¬ (r j ∈ Icc δ M ∧ a j ∈ Icc δ M ∧ b j ∈ Icc δ M) := by
    have ht : Tendsto (fun j : ℕ ↦ (j : ℝ)+1) atTop atTop :=
      tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop
    have ht' : Tendsto (fun j : ℕ ↦ ((j : ℝ)+1)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp ht
    filter_upwards [ht.eventually_ge_atTop M,ht'.eventually (gt_mem_nhds hδ)] with j hM hδ'
    rintro ⟨hr,ha,hb⟩
    exact hbox j ⟨⟨hδ'.le.trans hr.1,hr.2.trans hM⟩,
      ⟨hδ'.le.trans ha.1,ha.2.trans hM⟩,⟨hδ'.le.trans hb.1,hb.2.trans hM⟩⟩
  have hμ := (NegBinomial.mean_pos_iff hn x).mpr hx
  have hB := nb_sup_bounds hn x hμ
  obtain ⟨i,hi⟩ := hx
  obtain ⟨φ,hφ,H | H⟩ := positive_escaping_subsequence hr ha hb hsort hEsc hi
    ((exp_pos _).trans hW)
    (Eventually.of_forall fun j ↦ (hmass j).trans (sample_mass_bound x i (hr j) (ha j) (hb j)))
  · obtain ⟨R,hR,p,hp,H⟩ := H
    have h₁ : W ≤ ∏ i, faceMass (x i) R p := ge_of_tendsto
      (tendsto_finsetProd Finset.univ (fun i _ ↦ H (x i))) (Eventually.of_forall fun j ↦ hmass (φ j))
    have h₂ : (∏ i, faceMass (x i) R p) ≤
        exp (sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)) := by
      rw [← exp_log (Finset.prod_pos fun i _ ↦ faceMass_pos hR hp (x i)),face_log x hR hp]
      exact exp_le_exp.mpr (le_csSup hB.2.1 ⟨(R,p),⟨hR,hp⟩,rfl⟩)
    exact hW.not_ge (h₁.trans h₂)
  · obtain ⟨Q,hQ,H⟩ := H
    have h₁ : W ≤ ∏ i, exp (-Q)*Q^(x i)/(x i).factorial := ge_of_tendsto
      (tendsto_finsetProd Finset.univ (fun i _ ↦ H (x i))) (Eventually.of_forall fun j ↦ hmass (φ j))
    exact hW.not_ge (h₁.trans ((poisson_height_bound hn x hQ hμ).trans
      (exp_le_exp.mpr hB.2.2.2)))

private theorem likelihood_continuous {n : ℕ} (x : Fin n → ℕ) {z : ℝ × ℝ × ℝ}
    (hr : 0 < z.1) (ha : 0 < z.2.1) (hb : 0 < z.2.2) :
    ContinuousAt (fun q : ℝ × ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2.1 q.2.2) z := by
  have G {f : ℝ × ℝ × ℝ → ℝ} (h : ContinuousAt f z) (hf : 0 < f z) :
      ContinuousAt (fun t ↦ Gamma (f t)) z := (gamma_at_pos hf).comp h
  have H (k : ℕ) : ContinuousAt (fun q : ℝ × ℝ × ℝ ↦ gammaMass k q.1 q.2.1 q.2.2) z := by
    unfold gammaMass
    apply ContinuousAt.mul
    · apply ContinuousAt.div
      · exact (G (f := fun q ↦ q.2.1+q.2.2) (by fun_prop) (by positivity)).mul
          (G (f := fun q ↦ q.2.1+q.1) (by fun_prop) (by positivity))
      · exact (G (f := fun q ↦ q.2.1) (by fun_prop) ha).mul
          (G (f := fun q ↦ q.2.1+q.1+q.2.2) (by fun_prop) (by positivity))
      · exact (mul_pos (Gamma_pos_of_pos ha)
          (Gamma_pos_of_pos (show 0 < z.2.1+z.1+z.2.2 by positivity))).ne'
    · apply tendsto_finsetProd
      intro j _
      apply ContinuousAt.div
      · fun_prop
      · fun_prop
      · positivity
  exact tendsto_finsetProd Finset.univ (fun i _ ↦ H (x i))

/-- On positive-count data the all-free beta-negative-binomial fit
attains exactly when a canonical stationary point reaches the optimized
active face, allowing equality. For all-zero data the supremum is one
and every finite triple is strictly below it. -/
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let C := {q ∈ D | q.1 ≤ q.2.2}
    let L := fun q : ℝ × ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2.1 q.2.2
    let B := exp (sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain))
    ((∀ i, x i = 0) → IsLUB (L '' D) 1 ∧ ∀ z ∈ D, L z < 1) ∧
    ((∃ i, 0 < x i) → ((∃ z ∈ D, IsMaxOn L D z) ↔
      ∃ q ∈ C, B ≤ L q ∧
        deriv (fun t ↦ L (t,q.2.1,q.2.2)) q.1 = 0 ∧
        deriv (fun t ↦ L (q.1,t,q.2.2)) q.2.1 = 0 ∧
        deriv (fun t ↦ L (q.1,q.2.1,t)) q.2.2 = 0)) := by
  intro D C L B
  refine ⟨all_zero_height hn x,?_⟩
  intro hx
  have swap (q : ℝ × ℝ × ℝ) : L (q.2.2,q.2.1,q.1) = L q :=
    Finset.prod_congr rfl (fun i _ ↦ swap_mass (x i) q.2.2 q.2.1 q.1)
  have hcanon (q : ℝ × ℝ × ℝ) (hq : q ∈ D) : ∃ s ∈ C, L s = L q := by
    rcases le_total q.1 q.2.2 with he | he
    · exact ⟨q,⟨hq,he⟩,rfl⟩
    · exact ⟨(q.2.2,q.2.1,q.1),⟨⟨hq.2.2,hq.2.1,hq.1⟩,he⟩,swap q⟩
  constructor
  · rintro ⟨z,hz,hM⟩
    obtain ⟨q,hq,hEq⟩ := hcanon z hz
    have hm : IsMaxOn L D q := fun s hs ↦ (hM hs).trans_eq hEq.symm
    have hR : IsMaxOn (fun t ↦ L (t,q.2.1,q.2.2)) (Ioi 0) q.1 :=
      fun t ht ↦ hm (a := (t,q.2.1,q.2.2)) ⟨ht,hq.1.2⟩
    have hA : IsMaxOn (fun t ↦ L (q.1,t,q.2.2)) (Ioi 0) q.2.1 :=
      fun t ht ↦ hm (a := (q.1,t,q.2.2)) ⟨hq.1.1,ht,hq.1.2.2⟩
    have hBeta : IsMaxOn (fun t ↦ L (q.1,q.2.1,t)) (Ioi 0) q.2.2 :=
      fun t ht ↦ hm (a := (q.1,q.2.1,t)) ⟨hq.1.1,hq.1.2.1,ht⟩
    exact ⟨q,hq,sup_face_reachable hn x hx
      (fun r hr a ha b hb ↦ hm (a := (r,a,b)) ⟨hr,ha,hb⟩),
      (hR.isLocalMax (Ioi_mem_nhds hq.1.1)).deriv_eq_zero,
      (hA.isLocalMax (Ioi_mem_nhds hq.1.2.1)).deriv_eq_zero,
      (hBeta.isLocalMax (Ioi_mem_nhds hq.1.2.2)).deriv_eq_zero⟩
  · rintro ⟨q,hq,hF,_⟩
    by_cases hW : ∃ w ∈ D, B < L w
    · obtain ⟨w,hw,hW⟩ := hW
      obtain ⟨u,hu,hEq⟩ := hcanon w hw
      have hW' : B < L u := hEq ▸ hW
      obtain ⟨K,hK⟩ := strict_exterior hn x hx hW'
      let l := ((K : ℝ)+1)⁻¹
      let v := (K : ℝ)+1
      let T := (Icc l v ×ˢ Icc l v ×ˢ Icc l v) ∩ {p : ℝ × ℝ × ℝ | p.1 ≤ p.2.2}
      have huT : u ∈ T := ⟨hK _ hu.1.1 _ hu.1.2.1 _ hu.1.2.2 hu.2 le_rfl,hu.2⟩
      have hTD : T ⊆ D := by
        have hl : 0 < l := by dsimp [l]; positivity
        rintro z ⟨⟨hr,ha,hb⟩,_⟩
        exact ⟨hl.trans_le hr.1,hl.trans_le ha.1,hl.trans_le hb.1⟩
      have hclosed : IsClosed {p : ℝ × ℝ × ℝ | p.1 ≤ p.2.2} :=
        isClosed_le continuous_fst (continuous_snd.comp continuous_snd)
      have hT : IsCompact T := (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).inter_right hclosed
      obtain ⟨p,hp,hm⟩ := hT.exists_isMaxOn ⟨u,huT⟩ (show ContinuousOn L T from
        fun z hz ↦ (likelihood_continuous x (hTD hz).1 (hTD hz).2.1 (hTD hz).2.2).continuousWithinAt)
      refine ⟨p,hTD hp,fun z hz ↦ ?_⟩
      obtain ⟨s,hs,hL⟩ := hcanon z hz
      change L z ≤ L p
      rw [← hL]
      by_cases h : L u ≤ L s
      · exact hm (show s ∈ T from ⟨hK _ hs.1.1 _ hs.1.2.1 _ hs.1.2.2 hs.2 h,hs.2⟩)
      · exact (le_of_not_ge h).trans (hm huT)
    · exact ⟨q,hq.1,fun z hz ↦ (le_of_not_gt (fun h ↦ hW ⟨z,hz,h⟩)).trans hF⟩

open NegBinomial in
private theorem mean_mul (x : Fin n → ℕ) (hn : 0 < n) :
    (n : ℝ) * mean x = total x := by
  unfold mean
  field_simp

open NegBinomial in
private theorem profile_formula {x : Fin n → ℕ} (hm : 0 < mean x)
    {r : ℝ} (hr : 0 < r) :
    profile x r = (∑ i, ∑ j ∈ Finset.range (x i), log (r + j)) -
      (n : ℝ) * r * log (1 + mean x / r) +
      total x * (log (mean x) - log (r + mean x)) - constant x := by
  have hd : 0 < r + mean x := by positivity
  have hp : 1 - prob x r = mean x / (r + mean x) := by
    unfold prob
    field_simp
    ring
  have he : 1 + mean x / r = (r + mean x) / r := by field_simp
  unfold profile logLik
  rw [hp, he, log_div hm.ne' hd.ne', prob, log_div hr.ne' hd.ne', log_div hd.ne' hr.ne']
  ring

open NegBinomial in
private theorem normalizeLogSum (x : Fin n → ℕ) {r : ℝ} (hr : 0 < r) :
    (∑ i, ∑ j ∈ Finset.range (x i), log (r + j)) =
      (∑ i, ∑ j ∈ Finset.range (x i), log (1 + (j : ℝ) / r)) + total x * log r := by
  rw [total, Finset.sum_mul, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have hconst : (∑ _ ∈ Finset.range (x i), log r) = (x i : ℝ) * log r := by
    simp [nsmul_eq_mul]
  rw [← hconst, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro j _
  have hj : 0 < 1 + (j : ℝ) / r := by positivity
  rw [← log_mul hj.ne' hr.ne']
  congr 1
  field_simp

open NegBinomial in
private theorem normalizedProfile {x : Fin n → ℕ} (hm : 0 < mean x)
    {r : ℝ} (hr : 0 < r) :
    profile x r =
      (∑ i, ∑ j ∈ Finset.range (x i), log (1 + (j : ℝ) / r)) +
        total x * log (mean x) -
        ((n : ℝ) * r + total x) * log (1 + mean x / r) - constant x := by
  rw [profile_formula hm hr, normalizeLogSum x hr]
  have he : 1 + mean x / r = (r + mean x) / r := by field_simp
  have hd : r + mean x ≠ 0 := by positivity
  rw [he, log_div hd hr.ne']
  ring

private theorem twice_index_sum (q : ℕ) :
    (∑ j ∈ Finset.range q, (2 : ℝ)*j) = (q : ℝ) * ((q : ℝ)-1) := by
  induction q with
  | zero => simp
  | succ q ih =>
    rw [Finset.sum_range_succ, ih, Nat.cast_succ]
    ring

open NegBinomial in
private theorem variance_mul (hn : 0 < n) (x : Fin n → ℕ) :
    (n : ℝ) * variance x = (∑ i, (x i : ℝ)^2) - (n : ℝ) * mean x ^ 2 := by
  have h (i : Fin n) : ((x i : ℝ) - mean x)^2 =
      (x i : ℝ)^2 - (x i : ℝ) * (2 * mean x) + mean x ^ 2 := by ring
  unfold variance
  rw [mul_div_cancel₀ _ (by exact_mod_cast (Nat.ne_of_gt hn)), Finset.sum_congr rfl (fun i _ ↦ h i),
    Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.sum_mul, ← total,
    ← mean_mul x hn]
  simp
  ring

private theorem log_lower_second {z : ℝ} (hz : 0 ≤ z) :
    z-z^2/2 ≤ log (1+z) := by
  apply le_trans _ (le_log_one_add_of_nonneg hz)
  apply (le_div_iff₀ (by positivity)).mpr
  nlinarith only [pow_nonneg hz 3]

private theorem log_times_upper_second {z : ℝ} (hz : 0 ≤ z) :
    (1+z)*log (1+z)-z ≤ z^2/2 := by
  let f (t : ℝ) := t^2/2-((1+t)*log (1+t)-t)
  have hd (t : ℝ) (ht : 0 ≤ t) : HasDerivAt f (t-log (1+t)) t := by
    have H : HasDerivAt (fun u : ℝ ↦ 1+u) 1 t := (hasDerivAt_id t).const_add 1
    have ht' : 0 < 1+t := by positivity
    have H' := ((H.mul (H.log ht'.ne')).sub (hasDerivAt_id t))
    have H'' := ((hasDerivAt_id t).pow 2).div_const 2
    convert H''.sub H' using 1
    · rfl
    · dsimp
      field_simp [ht'.ne']
      ring
  have hmono : MonotoneOn f (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
      (fun t ht ↦ (hd t (interior_subset ht)).differentiableAt.differentiableWithinAt)
    intro t ht
    have ht' : 0 ≤ t := interior_subset ht
    rw [(hd t ht').deriv]
    exact sub_nonneg.mpr (by have H := log_le_sub_one_of_pos (show 0 < 1+t by positivity); linarith)
  have H := hmono (show (0 : ℝ) ∈ Ici 0 from le_rfl) hz hz
  simpa [f,sub_nonneg] using H

open NegBinomial in
private theorem overdispersed_strict_nb {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < mean x) (hv : mean x < variance x) :
    ∃ r > 0, poisson x < profile x r := by
  let K : ℝ := ∑ i, ∑ j ∈ Finset.range (x i), (j : ℝ)^2
  let T : ℝ := ∑ i, ∑ j ∈ Finset.range (x i), (j : ℝ)
  let P := (n : ℝ)*(variance x-mean x)
  have hP : 0 < P := mul_pos (Nat.cast_pos.mpr hn) (sub_pos.mpr hv)
  have hK : 0 ≤ K := Finset.sum_nonneg fun _ _ ↦ Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  let r := K/P+1
  have hr : 0 < r := add_pos_of_nonneg_of_pos (div_nonneg hK hP.le) one_pos
  have hrK : K < r*P := by
    dsimp [r]
    rw [add_mul,div_mul_cancel₀ _ hP.ne',one_mul]
    exact lt_add_of_pos_right K hP
  refine ⟨r,hr,?_⟩
  have hT : 2*T = P+(n : ℝ)*mean x^2 := by
    unfold T P
    simp_rw [Finset.mul_sum,twice_index_sum,mul_sub,mul_one,Finset.sum_sub_distrib]
    rw [← total,variance_mul hn x,mean_mul x hn]
    ring
  have lower : T/r-K/(2*r^2) ≤ ∑ i, ∑ j ∈ Finset.range (x i), log (1+(j : ℝ)/r) := by
    have hpoint (j : ℕ) : (j : ℝ)/r-(j : ℝ)^2/(2*r^2) ≤ log (1+(j : ℝ)/r) := by
      simpa only [div_pow,div_div, mul_comm (r^2) 2] using
        log_lower_second (show 0 ≤ (j : ℝ)/r by positivity)
    simpa only [Finset.sum_sub_distrib,← Finset.sum_div,T,K] using
      Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦
        Finset.sum_le_sum (s := Finset.range (x i)) (fun j _ ↦ hpoint j))
  have upper : (r+mean x)*log (1+mean x/r)-mean x ≤ mean x^2/(2*r) := by
    have h := mul_le_mul_of_nonneg_left (log_times_upper_second
      (show 0 ≤ mean x/r by positivity)) hr.le
    have eq : r*((1+mean x/r)*log (1+mean x/r)-mean x/r) =
        (r+mean x)*log (1+mean x/r)-mean x := by field_simp [hr.ne']
    rw [eq] at h
    exact h.trans_eq (by field_simp [hr.ne'])
  rw [normalizedProfile hm hr]
  unfold poisson
  rw [← mean_mul x hn, ← mul_add]
  have h' := mul_le_mul_of_nonneg_left upper (Nat.cast_nonneg n)
  have hpos : 0 < T/r-K/(2*r^2)-(n : ℝ)*(mean x^2/(2*r)) := by
    have eq : T/r-K/(2*r^2)-(n : ℝ)*(mean x^2/(2*r)) = (r*P-K)/(2*r^2) := by
      field_simp [hr.ne']
      nlinarith only [congrArg (fun t : ℝ ↦ r*t) hT]
    rw [eq]
    exact div_pos (sub_pos.mpr hrK) (by positivity)
  linarith only [lower,h',hpos]

private theorem poisson_height_strict {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    {r : ℝ} (hr : 0 < r) (hm : 0 < NegBinomial.mean x) (hne : r ≠ NegBinomial.mean x) :
    (∏ i, exp (-r)*r^(x i)/(x i).factorial) < exp (NegBinomial.poisson x) := by
  have hlog (i : Fin n) :
      log (exp (-r)*r^(x i)/(x i).factorial) =
        -r+(x i : ℝ)*log r-log ((x i).factorial : ℝ) := by
    rw [log_div (by positivity) (by positivity), log_mul (by positivity) (by positivity),
      log_exp, log_pow]
  have hp : 0 < ∏ i, exp (-r)*r^(x i)/(x i).factorial :=
    Finset.prod_pos fun i _ ↦ by positivity
  rw [← exp_log hp, exp_lt_exp, log_prod (fun i _ ↦ by positivity)]
  simp_rw [hlog, Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.sum_mul]
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  let u := NegBinomial.mean x
  have hup : 0 < u := hm
  have he : (∑ i, (x i : ℝ)) = (n : ℝ)*u := by
    dsimp [u, NegBinomial.mean, NegBinomial.total]
    rw [mul_div_cancel₀ _ (Nat.cast_pos.mpr hn).ne']
  unfold NegBinomial.poisson NegBinomial.constant NegBinomial.total
  change (n : ℝ)*(-r)+(∑ i, (x i : ℝ))*log r-∑ i, log ((x i).factorial : ℝ) <
    (∑ i, (x i : ℝ))*log u-(n : ℝ)*u-∑ i, log ((x i).factorial : ℝ)
  rw [he]
  have H := log_lt_sub_one_of_pos (div_pos hr hup)
    (fun h ↦ hne (by simpa using (div_eq_iff hup.ne').mp h))
  rw [log_div hr.ne' hup.ne'] at H
  have H' := mul_lt_mul_of_pos_left H (mul_pos (Nat.cast_pos.mpr hn) hup)
  rw [show (n : ℝ)*u*(r/u-1) = n*(r-u) by field_simp [hup.ne']] at H'
  linarith only [H']

private theorem zero_winning_trace {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i = 0)
    {r a b : ℕ → ℝ} (hr : ∀ j, 0 < r j) (ha : ∀ j, 0 < a j) (hb : ∀ j, 0 < b j)
    (hL : Tendsto (fun j ↦ ∏ i, gammaMass (x i) (r j) (a j) (b j)) atTop (𝓝 1))
    (k : ℕ) :
    Tendsto (fun j ↦ gammaMass k (r j) (a j) (b j)) atTop (𝓝 (if k = 0 then 1 else 0)) := by
  have hZ : Tendsto (fun j ↦ gammaMass 0 (r j) (a j) (b j)) atTop (𝓝 1) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le hL tendsto_const_nhds
    · intro j
      simpa only [hx] using sample_mass_bound x ⟨0,hn⟩ (hr j) (ha j) (hb j)
    · exact fun j ↦ mass_le_one 0 (hr j) (ha j) (hb j)
  by_cases hk : k = 0
  · simpa [hk] using hZ
  have hQ j : gammaMass k (r j) (a j) (b j) ≤ 1-gammaMass 0 (r j) (a j) (b j) := by
    have H := sum_le_hasSum ({0,k} : Finset ℕ)
      (fun i _ ↦ (mass_pos i (hr j) (ha j) (hb j)).le)
      (D8BNBinomMixture.count_mass_normalized (hr j) (ha j) (hb j))
    rw [Finset.sum_insert (by simpa using Ne.symm hk),Finset.sum_singleton] at H
    linarith only [H]
  have H := (tendsto_const_nhds (x := (1 : ℝ))).sub hZ
  rw [sub_self] at H
  simpa only [if_neg hk] using
    squeeze_zero (fun j ↦ (mass_pos k (hr j) (ha j) (hb j)).le) hQ H

/-- The zero atom is the unique countwise limit at the all-zero winning
height. On positive-count data any maximizing escape approaches the
optimized count face along a subsequence, with the face chosen by the
empirical variance versus the mean. -/
theorem all_free_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2.1 q.2.2
    let G := (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain
    let μ := NegBinomial.mean x
    let V := NegBinomial.variance x
    ((∀ i, x i = 0) → IsLUB (L '' D) 1 ∧ (∀ z ∈ D, L z < 1) ∧
      ∀ r a b : ℕ → ℝ, (∀ j, (r j,a j,b j) ∈ D) →
        Tendsto (fun j ↦ L (r j,a j,b j)) atTop (𝓝 1) →
        ∀ k, Tendsto (fun j ↦ gammaMass k (r j) (a j) (b j)) atTop
          (𝓝 (if k = 0 then 1 else 0))) ∧
    ((∃ i, 0 < x i) → ∀ r a b : ℕ → ℝ, (∀ j, (r j,a j,b j) ∈ D) →
      (∀ δ M : ℝ, 0 < δ → ∀ᶠ j in atTop,
        ¬ (r j ∈ Icc δ M ∧ a j ∈ Icc δ M ∧ b j ∈ Icc δ M)) →
      ∀ H : ℝ, (∀ z ∈ D, L z ≤ H) →
      Tendsto (fun j ↦ L (r j,a j,b j)) atTop (𝓝 H) →
      H = exp (sSup G) ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((V ≤ μ ∧ ∀ k, Tendsto (fun j ↦ gammaMass k (r (φ j)) (a (φ j)) (b (φ j))) atTop
          (𝓝 (exp (-μ)*μ^k/k.factorial))) ∨
          (μ < V ∧ ∃ q ∈ NegBinomial.domain, IsMaxOn
            (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) NegBinomial.domain q ∧
            ∀ k, Tendsto (fun j ↦ gammaMass k (r (φ j)) (a (φ j)) (b (φ j))) atTop
              (𝓝 (faceMass k q.1 q.2))))) := by
  intro D L G μ V
  constructor
  · intro hx
    exact ⟨(all_zero_height hn x hx).1,(all_zero_height hn x hx).2,
      fun _ _ _ hpos ht k ↦ zero_winning_trace hn x hx (fun j ↦ (hpos j).1)
        (fun j ↦ (hpos j).2.1) (fun j ↦ (hpos j).2.2) ht k⟩
  intro hx r a b hpos he H hH hlim
  let R j := min (r j) (b j)
  let B j := max (r j) (b j)
  have hr j : 0 < R j := lt_min (hpos j).1 (hpos j).2.2
  have ha j : 0 < a j := (hpos j).2.1
  have hb j : 0 < B j := (hpos j).2.2.trans_le (le_max_right _ _)
  have hcan j : R j ≤ B j := (min_le_left _ _).trans (le_max_left _ _)
  have hEq (k j : ℕ) : gammaMass k (R j) (a j) (B j) = gammaMass k (r j) (a j) (b j) := by
    dsimp [R,B]
    rcases le_total (r j) (b j) with h | h
    · rw [min_eq_left h,max_eq_right h]
    · rw [min_eq_right h,max_eq_left h,swap_mass]
  have he' (δ M : ℝ) (hδ : 0 < δ) :
      ∀ᶠ j in atTop, ¬ (R j ∈ Icc δ M ∧ a j ∈ Icc δ M ∧ B j ∈ Icc δ M) := by
    filter_upwards [he δ M hδ] with j hj
    rintro ⟨h₁,h₂,h₃⟩
    apply hj
    rcases le_total (r j) (b j) with h | h
    · exact ⟨by simpa [R,min_eq_left h] using h₁,h₂,by simpa [B,max_eq_right h] using h₃⟩
    · exact ⟨by simpa [B,max_eq_left h] using h₃,h₂,by simpa [R,min_eq_right h] using h₁⟩
  have hFace : exp (sSup G) ≤ H := sup_face_reachable hn x hx
    (fun r hr a ha b hb ↦ hH (r,a,b) ⟨hr,ha,hb⟩)
  have hHp : 0 < H := (exp_pos _).trans_le hFace
  have hm := (NegBinomial.mean_pos_iff hn x).mpr hx
  have hG := nb_sup_bounds hn x hm
  obtain ⟨i,hi⟩ := hx
  have hmass : ∀ᶠ j in atTop, H/2 ≤ gammaMass (x i) (R j) (a j) (B j) := by
    filter_upwards [hlim.eventually (lt_mem_nhds (half_lt_self hHp))] with j hj
    rw [hEq]
    exact hj.le.trans (sample_mass_bound x i (hpos j).1 (hpos j).2.1 (hpos j).2.2)
  obtain ⟨φ,hφ,htrace⟩ := positive_escaping_subsequence hr ha hb hcan he' hi (by positivity) hmass
  have restore (k : ℕ) : (fun j ↦ gammaMass k (R (φ j)) (a (φ j)) (B (φ j))) =
      (fun j ↦ gammaMass k (r (φ j)) (a (φ j)) (b (φ j))) :=
    funext fun j ↦ hEq k (φ j)
  rcases htrace with ⟨s,hs,p,hp,htrace⟩ | ⟨t,ht,htrace⟩
  · have T k := (restore k) ▸ htrace k
    have heq : H = ∏ i, faceMass (x i) s p :=
      tendsto_nhds_unique (hlim.comp hφ.tendsto_atTop)
        (tendsto_finsetProd Finset.univ (fun i _ ↦ T (x i)))
    have Hexp : H = exp (NegBinomial.logLik x s p) := by
      rw [heq,← face_log x hs hp,exp_log (Finset.prod_pos fun i _ ↦ faceMass_pos hs hp (x i))]
    have Hv : μ < V := by
      by_contra! hv
      have hNB := NegBinomial.poisson_supremum hn hm hv
      have hlt := exp_lt_exp.mpr (hNB.1 (s,p) ⟨hs,hp⟩)
      rw [← Hexp,← hNB.2] at hlt
      exact hlt.not_ge hFace
    have hlimB : NegBinomial.logLik x s p ≤ sSup G :=
      le_csSup hG.2.1 ⟨(s,p),⟨hs,hp⟩,rfl⟩
    have hmax : NegBinomial.logLik x s p = sSup G :=
      le_antisymm hlimB (exp_le_exp.mp (Hexp ▸ hFace))
    have hopt : IsMaxOn (fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) NegBinomial.domain (s,p) := by
      intro q hq
      change NegBinomial.logLik x q.1 q.2 ≤ NegBinomial.logLik x s p
      rw [hmax]
      exact le_csSup hG.2.1 ⟨q,hq,rfl⟩
    exact ⟨Hexp.trans (congrArg exp hmax),φ,hφ,Or.inr ⟨Hv,(s,p),⟨hs,hp⟩,hopt,T⟩⟩
  · have T k := (restore k) ▸ htrace k
    have heq : H = ∏ i, exp (-t)*t^(x i)/(x i).factorial :=
      tendsto_nhds_unique (hlim.comp hφ.tendsto_atTop)
        (tendsto_finsetProd Finset.univ (fun i _ ↦ T (x i)))
    have Hmax : H ≤ exp (NegBinomial.poisson x) := heq ▸ poisson_height_bound hn x ht hm
    have Hv : V ≤ μ := by
      by_contra! hv
      obtain ⟨s,hs,hlt⟩ := overdispersed_strict_nb hn x hm hv
      exact ((exp_lt_exp.mpr hlt).trans_le (exp_le_exp.mpr (hG.2.2.1 s hs))).not_ge
        (hFace.trans Hmax)
    have hB := (NegBinomial.poisson_supremum hn hm Hv).2
    have hT : t = μ := by
      by_contra hne
      have hh := poisson_height_strict hn x ht hm hne
      rw [← heq,← hB] at hh
      exact hh.not_ge hFace
    exact ⟨le_antisymm (hB ▸ Hmax) hFace,φ,hφ,Or.inl ⟨Hv,hT ▸ T⟩⟩

end UnivariateML.D8BNBinomEscape
end
