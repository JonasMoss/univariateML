module

public import UnivariateML.Family.Discrete5BNBinom
public import UnivariateML.Family.Base8bBNBinom

import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.MeasureTheory.Integral.Bochner.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
## Deviations

The all-free zero branch is unconditional. Canonicalization preserves all
winners and restores both labels off the seam. The optimized-face comparison
and the Poisson supporting test are separate from the orbit calculation.
-/

@[expose] public section

namespace UnivariateML.D7BNBinom

open Set Filter Real MeasureTheory Discrete3BNBinom
open scoped Topology BigOperators

/-- All zeros have an excluded supremum, with three explicit count-mass
paths to the zero atom. -/
theorem all_free_zero_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i = 0) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ × ℝ ↦ exp (logLikelihood x q.1 q.2.1 q.2.2)
    IsLUB (L '' D) 1 ∧ (∀ q ∈ D, L q < 1) ∧
      ∀ (k : ℕ) (r a b : ℝ), 0 < r → 0 < a → 0 < b →
        let m := Discrete5BNBinom.countMass k
        let z : ℝ := if k = 0 then 1 else 0
        Tendsto (fun t ↦ m t a b) (𝓝[>] 0) (𝓝 z) ∧
        Tendsto (fun t ↦ m r a t) (𝓝[>] 0) (𝓝 z) ∧
        Tendsto (fun t ↦ m r t b) atTop (𝓝 z) := by
  have H := Discrete4BNBinom.all_free_zero_supremum hn x hx
  exact ⟨H.1,H.2,fun k _ _ _ hr ha hb ↦ Discrete5BNBinom.zero_atom_count_paths k hr ha hb⟩

/-- Every upper bound on the unrestricted finite likelihood bounds
each negative-binomial face and each Poisson face. The latter follows
by taking growing NB size at fixed Poisson mean. -/
theorem all_free_face_lower_bounds {n : ℕ} (x : Fin n → ℕ) {H : ℝ}
    (hH : ∀ r > 0, ∀ a > 0, ∀ b > 0,
      (∏ i, Base8bBNBinom.gammaMass (x i) r a b) ≤ H) :
    (∀ b > 0, ∀ p ∈ Ioo (0 : ℝ) 1, (∏ i, Base8bBNBinom.faceMass (x i) b p) ≤ H) ∧
      ∀ μ > 0, (∏ i, exp (-μ)*μ^(x i)/(x i).factorial) ≤ H := by
  let m := Base8bBNBinom.faceMass
  have nb (b : ℝ) (hb : 0 < b) (p : ℝ) (hp : p ∈ Ioo 0 1) : (∏ i, m (x i) b p) ≤ H := by
    let R (t : ℝ) := (1-p)*t
    let A (t : ℝ) := p*t
    have hpos : ∀ᶠ t in atTop, 0 < A t ∧ 0 < R t :=
      (eventually_gt_atTop (0 : ℝ)).mono fun t ht ↦
        ⟨mul_pos hp.1 ht,mul_pos (sub_pos.mpr hp.2) ht⟩
    have hadd (t : ℝ) : A t+R t = t := by dsimp [A,R]; ring
    have ht : Tendsto (fun t ↦ A t+R t) atTop atTop :=
      (tendsto_id : Tendsto (id : ℝ → ℝ) atTop atTop).congr (fun t ↦ (hadd t).symm)
    have hp' : Tendsto (fun t ↦ A t/(A t+R t)) atTop (𝓝 p) := by
      apply tendsto_const_nhds.congr'
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
      rw [hadd]
      exact (mul_div_cancel_right₀ _ ht.ne').symm
    have hm (k : ℕ) : Tendsto (fun t ↦ Base8bBNBinom.gammaMass k (R t) (A t) b) atTop
        (𝓝 (m k b p)) :=
      Base8bBNBinom.held_beta_growing_total hb ⟨hp.1.le,hp.2.le⟩ hpos ht hp' k
    apply le_of_tendsto (tendsto_finsetProd Finset.univ (fun i _ ↦ hm (x i)))
    filter_upwards [hpos] with t ht
    exact hH (R t) ht.2 (A t) ht.1 b hb
  refine ⟨nb,?_⟩
  intro μ hμ
  let p (b : ℝ) := b/(b+μ)
  have ex : Tendsto (fun b : ℝ ↦ p b^b) atTop (𝓝 (exp (-μ))) := by
    rw [exp_neg]
    apply ((tendsto_one_add_div_rpow_exp μ).inv₀ (exp_pos μ).ne').congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with b hb
    have hd : 0 < b+μ := by positivity
    rw [show p b = (1+μ/b)⁻¹ by dsimp [p]; field_simp [hb.ne',hd.ne']]
    rw [inv_rpow (by positivity : 0 ≤ 1+μ/b)]
  have cell (j : ℕ) : Tendsto (fun b : ℝ ↦ (1-p b)*(b+j)/((j : ℝ)+1))
      atTop (𝓝 (μ/((j : ℝ)+1))) := by
    have hi : Tendsto (fun b : ℝ ↦ b⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
    have hNum := ((hi.const_mul (j : ℝ)).const_add 1).const_mul μ
    have hDen := ((hi.const_mul μ).const_add 1).mul_const ((j : ℝ)+1)
    have T := hNum.div hDen (by simp <;> positivity)
    simp only [mul_zero,add_zero,mul_one,one_mul] at T
    apply T.congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with b hb
    have hd : 0 < b+μ := by positivity
    dsimp [p]
    field_simp [hb.ne',hd.ne']
    <;> ring
  have hlim (k : ℕ) : Tendsto (fun b : ℝ ↦ m k b (p b)) atTop
      (𝓝 (exp (-μ)*μ^k/k.factorial)) := by
    have H := ex.mul (tendsto_finsetProd (Finset.range k) (fun j _ ↦ cell j))
    have hf : (∏ j ∈ Finset.range k, ((j : ℝ)+1)) = (k.factorial : ℝ) := by
      exact_mod_cast (Nat.factorial_eq_prod_range_add_one k).symm
    have hprod : (∏ j ∈ Finset.range k, μ/((j : ℝ)+1)) = μ^k/k.factorial := by
      rw [Finset.prod_div_distrib,Finset.prod_const,Finset.card_range,hf]
    rw [hprod, ← mul_div_assoc] at H
    exact H
  apply le_of_tendsto (tendsto_finsetProd Finset.univ (fun i _ ↦ hlim (x i)))
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with b hb
  exact nb b hb (p b) ⟨div_pos hb (add_pos hb hμ),
    (div_lt_one (add_pos hb hμ)).mpr (lt_add_of_pos_right b hμ)⟩

/-- Every canonical maximum, including one on the seam, is a maximum
in the labeled chart. Every labeled maximum is recovered by restoring
the swap. The restored labels coincide exactly on the seam. -/
theorem canonical_maximizers {n : ℕ} (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let C : Set (ℝ × ℝ × ℝ) := {q ∈ D | q.1 ≤ q.2.2}
    let L := fun q : ℝ × ℝ × ℝ ↦ logLikelihood x q.1 q.2.1 q.2.2
    let swap := fun q : ℝ × ℝ × ℝ ↦ (q.2.2,q.2.1,q.1)
    (∀ q ∈ D, IsMaxOn L D q ↔
      ∃ c ∈ C, IsMaxOn L C c ∧ (q = c ∨ q = swap c)) ∧
    (∀ c ∈ C, swap c = c ↔ c.1 = c.2.2) := by
  intro D C L swap
  have hswap {q : ℝ × ℝ × ℝ} (hq : q ∈ D) : swap q ∈ D := ⟨hq.2.2,hq.2.1,hq.1⟩
  have hL (q : ℝ × ℝ × ℝ) : L (swap q) = L q :=
    logLikelihood_swap x q.2.2 q.2.1 q.1
  have hss (q : ℝ × ℝ × ℝ) : swap (swap q) = q := by cases q; rfl
  have hf {q : ℝ × ℝ × ℝ} (hq : q ∈ D) :
      ∃ c ∈ C, (q = c ∨ q = swap c) ∧ L c = L q := by
    rcases le_total q.1 q.2.2 with h | h
    · exact ⟨q,⟨hq,h⟩,Or.inl rfl,rfl⟩
    · exact ⟨swap q,⟨hswap hq,h⟩,Or.inr (hss q).symm,hL q⟩
  refine ⟨fun q hq ↦ ⟨?_, ?_⟩, ?_⟩
  · intro h
    obtain ⟨c,hc,he,hl⟩ := hf hq
    exact ⟨c,hc,fun r hr ↦ (h hr.1).trans_eq hl.symm,he⟩
  · rintro ⟨c,_,hm,he⟩ r hr
    have hqc : L q = L c := he.elim (congrArg L) (fun h ↦ (congrArg L h).trans (hL c))
    obtain ⟨t,ht,_,hl⟩ := hf hr
    exact hl.symm.trans_le ((hm ht).trans_eq hqc.symm)
  · rintro ⟨r,a,b⟩ _
    exact ⟨fun h ↦ (congrArg Prod.fst h).symm,fun h ↦ by change r = b at h; subst r; rfl⟩

/-- The three labeled coordinate derivatives vanish at every
canonical maximum, including at equality of size and beta. -/
theorem canonical_stationary {n : ℕ} (x : Fin n → ℕ)
    {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) (hle : r ≤ b)
    (hm : IsMaxOn
      (fun q : ℝ × ℝ × ℝ ↦ logLikelihood x q.1 q.2.1 q.2.2)
      {q ∈ Ioi (0 : ℝ) ×ˢ Ioi 0 ×ˢ Ioi 0 | q.1 ≤ q.2.2} (r,a,b)) :
    deriv (fun t ↦ logLikelihood x t a b) r = 0 ∧
      deriv (fun t ↦ logLikelihood x r t b) a = 0 ∧
      deriv (fun t ↦ logLikelihood x r a t) b = 0 := by
  let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
  let L := fun q : ℝ × ℝ × ℝ ↦ logLikelihood x q.1 q.2.1 q.2.2
  have hq : (r,a,b) ∈ D := ⟨hr,ha,hb⟩
  have H : IsMaxOn L D (r,a,b) :=
    ((canonical_maximizers x).1 _ hq).mpr ⟨_,⟨hq,hle⟩,hm,Or.inl rfl⟩
  have hrmax : IsMaxOn (fun t ↦ logLikelihood x t a b) (Ioi 0) r :=
    fun _ ht ↦ H (show (_,a,b) ∈ D from ⟨ht,ha,hb⟩)
  have hamax : IsMaxOn (fun t ↦ logLikelihood x r t b) (Ioi 0) a :=
    fun _ ht ↦ H (show (r,_,b) ∈ D from ⟨hr,ht,hb⟩)
  have hbmax : IsMaxOn (fun t ↦ logLikelihood x r a t) (Ioi 0) b :=
    fun _ ht ↦ H (show (r,a,_) ∈ D from ⟨hr,ha,ht⟩)
  exact ⟨(hrmax.isLocalMax (isOpen_Ioi.mem_nhds hr)).deriv_eq_zero,
    (hamax.isLocalMax (isOpen_Ioi.mem_nhds ha)).deriv_eq_zero,
    (hbmax.isLocalMax (isOpen_Ioi.mem_nhds hb)).deriv_eq_zero⟩

private theorem gamma_zero_le_one {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    Gamma (a+b) * Gamma (a+r) / (Gamma a * Gamma (a+r+b)) ≤ 1 := by
  let u := r/(r+b)
  let v := b/(r+b)
  have huv : u+v = 1 := by dsimp [u,v]; field_simp
  have hu : 0 ≤ u := by dsimp [u]; positivity
  have hv : 0 ≤ v := by dsimp [v]; positivity
  have hs : a+r+b ∈ Ioi (0 : ℝ) := by change 0 < a+r+b; positivity
  have h₁ := convexOn_log_Gamma.2 (show a ∈ Ioi (0 : ℝ) from ha) hs hu hv huv
  have h₂ := convexOn_log_Gamma.2 (show a ∈ Ioi (0 : ℝ) from ha) hs hv hu (by linarith)
  simp only [smul_eq_mul,Function.comp_apply] at h₁ h₂
  have e₁ : u*a+v*(a+r+b) = a+b := by dsimp [u,v]; field_simp; ring
  have e₂ : v*a+u*(a+r+b) = a+r := by dsimp [u,v]; field_simp; ring
  rw [e₁] at h₁
  rw [e₂] at h₂
  have H : log (Gamma (a+b)) + log (Gamma (a+r)) ≤
      log (Gamma a) + log (Gamma (a+r+b)) := by
    have hleft : u*log (Gamma a) + v*log (Gamma a) = log (Gamma a) := by
      rw [← add_mul,huv,one_mul]
    have hright : u*log (Gamma (a+r+b)) + v*log (Gamma (a+r+b)) =
        log (Gamma (a+r+b)) := by rw [← add_mul,huv,one_mul]
    linarith only [h₁,h₂,hleft,hright]
  have p₁ := Gamma_pos_of_pos ha
  have p₂ := Gamma_pos_of_pos (show 0 < a+r+b by positivity)
  have p₃ := Gamma_pos_of_pos (add_pos ha hb)
  have p₄ := Gamma_pos_of_pos (add_pos ha hr)
  rw [← log_mul p₃.ne' p₄.ne', ← log_mul p₁.ne' p₂.ne'] at H
  exact (div_le_one (mul_pos p₁ p₂)).mpr
    ((log_le_log_iff (mul_pos p₃ p₄) (mul_pos p₁ p₂)).mp H)

/-- A vanishing numerator shape excludes positive fixed counts uniformly
over the other two parameters, including simultaneous escapes. -/
theorem small_numerator_mass_bound {k : ℕ} (hk : 0 < k) {r a b : ℝ}
    (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    (r ≤ 1 → Base8bBNBinom.gammaMass k r a b ≤ r) ∧
      (b ≤ 1 → Base8bBNBinom.gammaMass k r a b ≤ b) := by
  let F (j : ℕ) := ((r+(j : ℝ))*(b+(j : ℝ))) /
    ((a+r+b+(j : ℝ))*((j : ℝ)+1))
  have hF (j : ℕ) : 0 ≤ F j := by dsimp [F]; positivity
  have hFr (j : ℕ) : F j ≤ (r+(j : ℝ))/((j : ℝ)+1) := by
    dsimp [F]
    apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
    have h := mul_nonneg (add_nonneg ha.le hr.le)
      (show 0 ≤ (r+(j : ℝ))*((j : ℝ)+1) by positivity)
    nlinarith only [h]
  have hFb (j : ℕ) : F j ≤ (b+(j : ℝ))/((j : ℝ)+1) := by
    dsimp [F]
    apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
    have h := mul_nonneg (add_nonneg ha.le hb.le)
      (show 0 ≤ (b+(j : ℝ))*((j : ℝ)+1) by positivity)
    nlinarith only [h]
  have hmass : Base8bBNBinom.gammaMass k r a b ≤ ∏ j ∈ Finset.range k, F j := by
    unfold Base8bBNBinom.gammaMass
    exact mul_le_of_le_one_left (Finset.prod_nonneg fun j _ ↦ hF j)
      (gamma_zero_le_one hr ha hb)
  have hprod (s : ℝ) (hs : s ≤ 1)
      (hbnd : ∀ j : ℕ, F j ≤ (s+(j : ℝ))/((j : ℝ)+1)) :
      (∏ j ∈ Finset.range k, F j) ≤ s := by
    have h0 : 0 ∈ Finset.range k := Finset.mem_range.mpr hk
    rw [← Finset.prod_erase_mul _ F h0]
    have hrest : (∏ j ∈ (Finset.range k).erase 0, F j) ≤ 1 :=
      Finset.prod_le_one₀ (fun j _ ↦ hF j) (fun j _ ↦ (hbnd j).trans
        ((div_le_one (by positivity)).mpr (by linarith)))
    exact (mul_le_of_le_one_left (hF 0) hrest).trans (by simpa using hbnd 0)
  exact ⟨fun hs ↦ hmass.trans (hprod r hs hFr),fun hs ↦ hmass.trans (hprod b hs hFb)⟩

/-- The Poisson supporting expression for two adjacent cells, including
the constant special cases. The weight of the upper cell is `w`. -/
theorem adjacent_poisson_support (j : ℕ) {w : ℝ} (hw : w ∈ Icc 0 1)
    (hμ : 0 < (j : ℝ) + w) :
    let μ := (j : ℝ) + w
    let F := fun t ↦ exp (μ-t) * (t/μ)^j * (1-w+w*(t/μ))
    (∀ t ≥ 0, F t ≤ 1) ∧ (∀ t > 0, t ≠ μ → F t < 1) := by
  intro μ F
  have inner (u : ℝ) (hu : 0 < u) : F u ≤ 1 ∧ (u ≠ μ → F u < 1) := by
    have hv : 0 < u/μ := div_pos hu hμ
    let y := 1-w+w*(u/μ)
    have ha : 0 < y := by
      rcases eq_or_lt_of_le hw.2 with he | h
      · simpa [y,he] using hv
      · exact add_pos_of_pos_of_nonneg (sub_pos.mpr h) (mul_nonneg hw.1 hv.le)
    have hF : 0 < F u := mul_pos (mul_pos (exp_pos _) (pow_pos hv _)) ha
    have hLog : log (F u) = μ-u+(j : ℝ)*log (u/μ)+log y := by
      unfold F
      rw [log_mul (mul_pos (exp_pos _) (pow_pos hv _)).ne' ha.ne',
        log_mul (exp_pos _).ne' (pow_pos hv _).ne', log_exp, log_pow]
    have h1 := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hv)
      (Nat.cast_nonneg (α := ℝ) j)
    have h2 := log_le_sub_one_of_pos ha
    have hs : (j : ℝ)*(u/μ-1) + (y-1) = u-μ := by
      have hdef : (j : ℝ) + w = μ := rfl
      dsimp [y]
      rw [show (j : ℝ)*(u/μ-1) + (1-w+w*(u/μ)-1) = ((j : ℝ)+w)*(u/μ-1) by ring,
        hdef]
      rw [mul_sub, mul_div_cancel₀ _ (show μ ≠ 0 from hμ.ne'),mul_one]
    refine ⟨(log_le_log_iff hF one_pos).mp (by rw [log_one,hLog]; linarith),?_⟩
    intro hne
    apply (log_lt_log_iff hF one_pos).mp
    rw [log_one,hLog]
    have hv' : u/μ ≠ 1 := fun h ↦ hne (by simpa using (div_eq_iff hμ.ne').mp h)
    by_cases hj : j = 0
    · have hw' : w ≠ 0 := by simpa [hj] using hμ.ne'
      have hy : y ≠ 1 := by
        intro h
        have H : w*(u/μ-1) = 0 := by dsimp [y] at h; linarith
        exact hv' (sub_eq_zero.mp ((mul_eq_zero.mp H).resolve_left hw'))
      have H := log_lt_sub_one_of_pos ha hy
      linarith
    · have H := mul_lt_mul_of_pos_left (log_lt_sub_one_of_pos hv hv')
        (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hj) : (0 : ℝ) < j)
      linarith
  refine ⟨?_,fun t ht ↦ (inner t ht).2⟩
  intro t ht
  rcases eq_or_lt_of_le ht with rfl | h
  · have hc : Continuous F := by unfold F; fun_prop
    apply le_of_tendsto (hc.continuousAt.tendsto.mono_left
      (nhdsWithin_le_nhds (s := Ioi (0 : ℝ))))
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ)) (a := (0 : ℝ))] with u hu
    exact (inner u hu).1
  · exact (inner t h).1

/-- For a Poisson mixture, an average mass ratio supported by one and
strictly below one on a set of positive mixing measure gives strict loss
against the single Poisson law. The assumptions state the mixing step
explicitly. -/
theorem poisson_mixture_support {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (μ : ℝ) (ν : Measure ℝ) [IsProbabilityMeasure ν] :
    let Q := fun (i : Fin n) (t : ℝ) ↦ exp (μ-t) * (t/μ)^(x i)
    let D := fun t ↦ (∑ i, Q i t)/n
    (∀ i, Integrable (Q i) ν) →
    (∀ i, 0 < ∫ t, Q i t ∂ν) →
    (∀ᵐ t ∂ν, D t ≤ 1) →
    0 < ν {t | D t < 1} →
    ∑ i, log (∫ t, Q i t ∂ν) < 0 := by
  intro Q D hI hp hbound hstrict
  have hD : Integrable D ν :=
    (integrable_finsetSum Finset.univ (fun i _ ↦ hI i)).div_const (n : ℝ)
  let g := fun t ↦ 1-D t
  have hg : Integrable g ν := (integrable_const (1 : ℝ)).sub hD
  have hga : 0 ≤ᵐ[ν] g := hbound.mono fun t ht ↦ sub_nonneg.mpr ht
  have hs : {t | D t < 1} ⊆ Function.support g :=
    fun _ ht ↦ (sub_pos.mpr ht).ne'
  have hpos := (integral_pos_iff_support_of_nonneg_ae hga hg).mpr
    (hstrict.trans_le (measure_mono hs))
  change 0 < ∫ t, 1-D t ∂ν at hpos
  rw [integral_sub (integrable_const _) hD, integral_const] at hpos
  have hval : ∫ t, D t ∂ν = (∑ i, ∫ t, Q i t ∂ν)/n := by
    unfold D
    rw [integral_div, integral_finsetSum _ (fun i _ ↦ hI i)]
  have hsum : (∑ i, ∫ t, Q i t ∂ν) < (n : ℝ) := by
    have hlt : ∫ t, D t ∂ν < 1 := by simpa using sub_pos.mp hpos
    rw [hval, div_lt_iff₀ (Nat.cast_pos.mpr hn),one_mul] at hlt
    exact hlt
  calc
    _ ≤ ∑ i, ((∫ t, Q i t ∂ν)-1) :=
      Finset.sum_le_sum fun i _ ↦ log_le_sub_one_of_pos (hp i)
    _ < 0 := by simpa [Finset.sum_sub_distrib,sub_lt_zero] using hsum

/-- Each Euler-product summand on the held-alpha diagonal has a
strictly increasing derivative in the log first-cell-ratio coordinate. -/
theorem diagonal_summand_score {a c : ℝ} (ha : 0 < a) (hc : 0 < c) :
    let g := fun t : ℝ ↦ log (1+t^2/(c*(c+2*t)))
    let h := fun t : ℝ ↦ log (t^2/(a+2*t))
    let D := fun t : ℝ ↦ t/(c+t)*(t/(c+2*t))*((a+2*t)/(a+t))
    (∀ t > 0, 0 < deriv h t ∧ deriv g t / deriv h t = D t) ∧
    StrictMonoOn D (Ioi 0) := by
  intro g h D
  constructor
  · intro t ht
    have h₁ : HasDerivAt (fun u : ℝ ↦ log (c+u)) (1/(c+t)) t :=
      ((hasDerivAt_id t).const_add c).log (show c+t ≠ 0 by positivity)
    have h₂ (d : ℝ) (hd : 0 < d) :
        HasDerivAt (fun u : ℝ ↦ log (d+2*u)) (2/(d+2*t)) t := by
      simpa only [mul_one, id] using
        (((hasDerivAt_id t).const_mul 2).const_add d).log (show d+2*t ≠ 0 by positivity)
    have hg : HasDerivAt g (2*(1/(c+t))-2/(c+2*t)) t := by
      apply ((((h₁.const_mul 2).sub_const (log c)).sub (h₂ c hc))).congr_of_eventuallyEq
      apply eventuallyEq_of_mem (Ioi_mem_nhds ht)
      intro u hu
      have hu' : 0 < u := hu
      have hd : 0 < c+2*u := by positivity
      have hcu : 0 < c+u := by positivity
      symm
      change 2*log (c+u)-log c-log (c+2*u) = g u
      unfold g
      rw [show 1+u^2/(c*(c+2*u)) = (c+u)^2/(c*(c+2*u)) by
        field_simp [hc.ne',hd.ne']; ring,
        log_div (pow_pos hcu 2).ne' (mul_pos hc hd).ne',log_mul hc.ne' hd.ne',log_pow]
      ring
    have hh : HasDerivAt h (2*(1/t)-2/(a+2*t)) t := by
      apply (((((hasDerivAt_id t).log ht.ne').const_mul 2).sub (h₂ a ha))).congr_of_eventuallyEq
      apply eventuallyEq_of_mem (Ioi_mem_nhds ht)
      intro u hu
      have hu' : 0 < u := hu
      symm
      change 2*log u-log (a+2*u) = h u
      unfold h
      rw [log_div (pow_pos hu' 2).ne' (by positivity : a+2*u ≠ 0),log_pow]
      norm_num
    have hh' : deriv h t = 2*(a+t)/(t*(a+2*t)) := by
      rw [hh.deriv]
      field_simp [ht.ne', (show 0 < a+2*t by positivity).ne']
      ring
    refine ⟨by rw [hh']; positivity,?_⟩
    rw [hg.deriv,hh']
    dsimp [D]
    field_simp [ht.ne', (show 0 < a+t by positivity).ne',
      (show 0 < a+2*t by positivity).ne', (show 0 < c+t by positivity).ne',
      (show 0 < c+2*t by positivity).ne']
    ring
  · intro x hx y hy hxy
    have hx' : 0 < x := hx
    have hy' : 0 < y := hy
    have h₁ : x/(c+x) < y/(c+y) := by
      apply (div_lt_div_iff₀ (by positivity) (by positivity)).mpr
      nlinarith only [mul_pos hc (sub_pos.mpr hxy)]
    have h₂ : x/(c+2*x) < y/(c+2*y) := by
      apply (div_lt_div_iff₀ (by positivity) (by positivity)).mpr
      nlinarith only [mul_pos hc (sub_pos.mpr hxy)]
    have h₃ : (a+2*x)/(a+x) < (a+2*y)/(a+y) := by
      apply (div_lt_div_iff₀ (by positivity) (by positivity)).mpr
      nlinarith only [mul_pos ha (sub_pos.mpr hxy)]
    exact mul_lt_mul_of_lt_of_le_of_pos_of_nonneg
      (mul_lt_mul_of_lt_of_le_of_pos_of_nonneg h₁ h₂.le (by positivity) (by positivity))
      h₃.le (by positivity) (by positivity)

/-- On a positive integer hold, the complete argmax in either symmetric
chart is the same universally quantified comparison of rational products.
A finite parameter point tied for the top height remains in the set. -/
theorem integer_held_size_beta_maximizers {n B : ℕ} (hn : 0 < n) (hB : 0 < B)
    (x : Fin n → ℕ) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let Q := fun (q : ℝ × ℝ) (k : ℕ) ↦
      ((∏ j ∈ Finset.range B, (q.2 + j)) /
        (∏ j ∈ Finset.range B, (q.2 + q.1 + j))) *
      (((∏ j ∈ Finset.range k, (q.1+j)) *
        (∏ j ∈ Finset.range k, ((B : ℝ)+j))) /
        ((∏ j ∈ Finset.range k, (q.2+q.1+(B : ℝ)+j)) * k.factorial))
    let L := fun q : ℝ × ℝ ↦ ∏ i, Base8bBNBinom.gammaMass (x i) q.1 q.2 B
    let R := fun q : ℝ × ℝ ↦ ∏ i, Base8bBNBinom.gammaMass (x i) B q.2 q.1
    let F := ∏ i, Base8bBNBinom.faceMass (x i) B (NegBinomial.prob x B)
    (∀ q ∈ D, (IsMaxOn L D q ↔
      ∀ t ∈ D, (∏ i, Q t (x i)) ≤ ∏ i, Q q (x i)) ∧
      (IsMaxOn R D q ↔ ∀ t ∈ D, (∏ i, Q t (x i)) ≤ ∏ i, Q q (x i))) ∧
    ((∀ i, x i = 0) → (¬ ∃ q ∈ D, IsMaxOn L D q) ∧ (¬ ∃ q ∈ D, IsMaxOn R D q)) ∧
    ((∃ i, 0 < x i) →
      ((∃ q ∈ D, IsMaxOn L D q) ↔ ∃ q ∈ D, F ≤ L q) ∧
      ((∃ q ∈ D, IsMaxOn R D q) ↔ ∃ q ∈ D, F ≤ R q)) := by
  intro D Q L R F
  have hb : 0 < (B : ℝ) := Nat.cast_pos.mpr hB
  refine ⟨?_,?_,fun hx ↦ ⟨Base8bBNBinom.held_beta_face_comparison hn x hx hb,
    Base8bBNBinom.held_size_face_comparison hn x hx hb⟩⟩
  swap
  · intro hz
    constructor
    · rintro ⟨q,hq,hm⟩
      obtain ⟨⟨i,hi⟩,_⟩ := (Base8bBNBinom.held_beta_criterion hn x hb).mp ⟨q,hq,hm⟩
      simpa [hz i] using hi
    · rintro ⟨q,hq,hm⟩
      obtain ⟨⟨i,hi⟩,_⟩ := (Base8bBNBinom.held_size_criterion hn x hb).mp ⟨q,hq,hm⟩
      simpa [hz i] using hi
  intro q hq
  have hL {t : ℝ × ℝ} (ht : t ∈ D) : L t = ∏ i, Q t (x i) :=
    Finset.prod_congr rfl fun i _ ↦
      (Base8bBNBinom.integer_held_shape_count_mass ht.1 ht.2 (b := B) (x i)).1
  have hR {t : ℝ × ℝ} (ht : t ∈ D) : R t = L t :=
    Finset.prod_congr rfl fun i _ ↦
      (Base8bBNBinom.integer_held_shape_count_mass ht.1 ht.2 (b := B) (x i)).2
  have orderL {t : ℝ × ℝ} (ht : t ∈ D) :
      L t ≤ L q ↔ (∏ i, Q t (x i)) ≤ ∏ i, Q q (x i) := by rw [hL ht,hL hq]
  have orderR {t : ℝ × ℝ} (ht : t ∈ D) :
      R t ≤ R q ↔ (∏ i, Q t (x i)) ≤ ∏ i, Q q (x i) := by
    rw [hR ht,hR hq,orderL ht]
  exact ⟨⟨fun h t ht ↦ (orderL ht).mp (h ht), fun h t ht ↦ (orderL ht).mpr (h t ht)⟩,
    ⟨fun h t ht ↦ (orderR ht).mp (h ht), fun h t ht ↦ (orderR ht).mpr (h t ht)⟩⟩

end UnivariateML.D7BNBinom
end
