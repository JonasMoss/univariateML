module

public import UnivariateML.Family.AF3StudentTwoLevel
public import Mathlib.Data.Fin.VecNotation

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! A critical extreme atom and the common collapse path for all triples. -/

@[expose] public section

namespace UnivariateML.AF3StudentTriple

open Real Set Filter SS3AllFree TwoPieceStudent
open scoped Topology

noncomputable section

private def triple (y z : ℝ) : Fin 3 → ℝ := ![y,y,z]

private theorem triple_counts {y z : ℝ} (h : y ≠ z) :
    TDist.multiplicity (triple y z) y = 2 ∧ TDist.multiplicity (triple y z) z = 1 := by
  classical
  have hy : (Finset.univ.filter fun i ↦ triple y z i = y) = ({0,1} : Finset (Fin 3)) := by
    apply Finset.ext
    intro i
    simp only [Finset.mem_filter,Finset.mem_univ,true_and]
    fin_cases i <;> simp [triple,h,h.symm] <;> decide
  have hz : (Finset.univ.filter fun i ↦ triple y z i = z) = ({2} : Finset (Fin 3)) := by
    apply Finset.ext
    intro i
    simp only [Finset.mem_filter,Finset.mem_univ,true_and]
    fin_cases i <;> simp [triple,h,h.symm] <;> decide
  unfold TDist.multiplicity
  rw [hy,hz]
  decide

private def logContribution (p : ℝ × ℝ × ℝ × ℝ) (y : ℝ) : ℝ :=
  let A := SS3HeldSkew.denominatorInverse p.2.1 p.2.2.1
  logPeak p.2.2.1+log A-
    (p.2.2.1+1)/2*SS3HeldShapeSkew.loss p.2.2.2 ((y-p.1)*A)

private theorem objective_sum {n : ℕ} (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ × ℝ) :
    objective x p = exp (∑ i, logContribution p (x i)) := by
  unfold objective SS3HeldSkew.objective SS3HeldShapeSkew.value SS3HeldShapeSkew.logLik
    logContribution
  dsimp only
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]

private theorem triple_log {y z : ℝ} (h : y ≠ z) {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ domain) :
    2*logContribution p y+logContribution p z < -3*log |z-y| := by
  obtain ⟨hy,hz⟩ := triple_counts h
  have hA (i : Fin 3) : triple y z i = y ∨ triple y z i = z := by
    fin_cases i <;> simp [triple]
  have hb : objective (triple y z) p < |z-y|⁻¹^3 := by
    rcases lt_or_gt_of_ne h with h₁ | h₁
    · rw [abs_of_pos (sub_pos.mpr h₁)]
      apply AF3StudentTwoLevel.critical_two_level_upper (by decide) _ h₁ hA _ hp
      rw [hy,hz]
      decide
    · rw [abs_of_neg (sub_neg.mpr h₁),neg_sub]
      apply AF3StudentTwoLevel.critical_two_level_upper (by decide) _ h₁
        (fun i ↦ (hA i).symm) _ hp
      rw [hy,hz]
      decide
  rw [objective_sum, ← exp_log (inv_pos.mpr (abs_pos.mpr (sub_ne_zero.mpr h.symm))),
    ← exp_nat_mul,log_inv] at hb
  have hh := exp_lt_exp.mp hb
  norm_num [triple,Fin.sum_univ_succ] at hh
  rw [log_abs]
  linarith only [hh]

private theorem collapse_profile_eq {n : ℕ} (x : Fin n → ℝ) (y : ℝ) (left : Bool)
    (he : if left then ∀ i, x i ≤ y else ∀ i, y ≤ x i) :
    SS3Collapse.freeMeanHeight x y 2 (if left then 1 else 0) =
      exp (-3 * ∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ y), log |x i-y|) := by
  classical
  rw [SS3Collapse.freeMeanHeight,AF3StudentCritical.logPeak_two,mul_zero,exp_zero,one_mul]
  have h (i : Fin n) : (if x i = y then 1 else
      (side (if left then 1 else 0) (x i-y)^2/(x i-y)^2)^(((2:ℝ)+1)/2)) =
        if x i ≠ y then exp (-3*log |x i-y|) else 1 := by
    by_cases hi : x i = y
    · simp [hi]
    have hd : x i-y ≠ 0 := sub_ne_zero.mpr hi
    have hs : side (if left then 1 else 0) (x i-y) = 1 := by
      cases left
      · have hx : ∀ i, y ≤ x i := he
        rw [side, if_neg (not_lt_of_ge (sub_nonneg.mpr (hx i)))]
        norm_num
      · have hx : ∀ i, x i ≤ y := he
        rw [side,if_pos (sub_neg.mpr (lt_of_le_of_ne (hx i) hi))]
        norm_num
    rw [if_neg hi,if_pos hi,hs,one_pow]
    rw [rpow_def_of_pos (by positivity : 0 < 1/(x i-y)^2),
      log_div one_ne_zero (pow_ne_zero _ hd),log_one,log_pow,log_abs]
    push_cast
    congr 1
    ring
  simp_rw [h, ← Finset.prod_filter, ← exp_sum, ← Finset.mul_sum]

private theorem triple_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (y : ℝ)
    (hc : TDist.exponent x y 2 = 0) {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ domain) :
    objective x p <
      exp (-3 * ∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ y), log |x i-y|) := by
  classical
  let I := Finset.univ.filter (fun i ↦ x i ≠ y)
  let J := Finset.univ.filter (fun i ↦ x i = y)
  have hCard : (I.card : ℝ)+(J.card : ℝ)=n := by
    have h : I.card+J.card=n := by
      dsimp [I,J]
      rw [add_comm,Finset.card_filter_add_card_filter_not]
      simp
    exact_mod_cast h
  have hC : (J.card : ℝ)=2*(I.card : ℝ) := by
    change (2:ℝ)*(n-(J.card : ℝ))-(J.card : ℝ)=0 at hc
    linarith only [hCard,hc]
  have hI : I.Nonempty := by
    apply Finset.card_pos.mp
    have hp : 0 < (I.card : ℝ) := by
      have hN : 0 < (n : ℝ) := by exact_mod_cast hn
      linarith only [hN,hCard,hC]
    exact_mod_cast hp
  have hS : (∑ i ∈ I, (2*logContribution p y+logContribution p (x i))) <
      ∑ i ∈ I, -3*log |x i-y| :=
    Finset.sum_lt_sum_of_nonempty hI fun i hi ↦
      triple_log ((Finset.mem_filter.mp hi).2).symm hp
  have hJ : (∑ i ∈ J, logContribution p (x i)) = (J.card : ℝ)*logContribution p y := by
    rw [show (∑ i ∈ J, logContribution p (x i)) = ∑ _i ∈ J, logContribution p y from
      Finset.sum_congr rfl fun i hi ↦ by rw [(Finset.mem_filter.mp hi).2]]
    simp [nsmul_eq_mul]
  have hsum : (∑ i ∈ J, logContribution p (x i)) +
      (∑ i ∈ I, logContribution p (x i)) = ∑ i, logContribution p (x i) :=
    Finset.sum_filter_add_sum_filter_not Finset.univ (fun i ↦ x i = y) _
  rw [hJ,hC] at hsum
  rw [Finset.sum_add_distrib,Finset.sum_const,nsmul_eq_mul,← Finset.mul_sum] at hS
  rw [objective_sum]
  apply exp_lt_exp.mpr
  linarith only [hS,hsum]

def collapsePath (y : ℝ) (left : Bool) (t : ℝ) : ℝ × ℝ × ℝ × ℝ :=
  let q := 2+1/t
  let w := if left then 1-1/t else 1/t
  (y,1/(sqrt q*t),q,w)

/-- At a critical extreme atom, regrouping the observations into triples
gives a strict finite upper bound. All the triples reach that bound on
the same feasible collapsing path, including reflected samples. -/
theorem critical_extreme_collapse {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (y : ℝ)
    (left : Bool) (he : if left then ∀ i, x i ≤ y else ∀ i, y ≤ x i)
    (hc : TDist.exponent x y 2 = 0) :
    let B := exp (-3*∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ y), log |x i-y|)
    (∀ᶠ t in atTop, collapsePath y left t ∈ domain) ∧
    Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) ∧
    IsLUB (objective x '' domain) B ∧ ∀ p ∈ domain, objective x p < B := by
  classical
  intro B
  let q (t : ℝ) := 2+1/t
  let w (t : ℝ) := if left then 1-1/t else 1/t
  have hq : Tendsto q atTop (𝓝 2) := by
    simpa only [q,one_div,add_zero] using tendsto_inv_atTop_zero.const_add (2:ℝ)
  have hw : Tendsto w atTop (𝓝 (if left then 1 else 0)) := by
    cases left
    · change Tendsto (fun t : ℝ ↦ 1/t) atTop (𝓝 0)
      simpa only [one_div] using tendsto_inv_atTop_zero
    · change Tendsto (fun t : ℝ ↦ 1-1/t) atTop (𝓝 1)
      simpa only [one_div,sub_zero] using tendsto_inv_atTop_zero.const_sub (1:ℝ)
  have hq' : ∀ᶠ t in atTop, 2 < q t :=
    (eventually_gt_atTop (0:ℝ)).mono fun t ht ↦ lt_add_of_pos_right _ (one_div_pos.mpr ht)
  have hw' : ∀ᶠ t in atTop, w t ∈ Ioo (0:ℝ) 1 := by
    filter_upwards [eventually_gt_atTop (1:ℝ)] with t ht
    have hp : 0 < 1/t := one_div_pos.mpr (zero_lt_one.trans ht)
    have hh : 1/t < 1 := (div_lt_one (zero_lt_one.trans ht)).mpr ht
    cases left
    · exact ⟨hp,hh⟩
    · exact ⟨sub_pos.mpr hh,sub_lt_self _ hp⟩
  have hsmall : Tendsto (fun t : ℝ ↦ (q t-2)*log t) atTop (𝓝 0) := by
    simpa [q,div_eq_mul_inv,mul_comm] using
      (tendsto_pow_log_div_mul_add_atTop 1 0 1 (one_ne_zero : (1:ℝ) ≠ 0))
  have hpath : ∀ᶠ t in atTop, collapsePath y left t ∈ domain := by
    filter_upwards [eventually_gt_atTop (0 : ℝ), hq',hw'] with t ht hqt hwt
    have hQ : 0 < q t := by linarith
    exact ⟨mem_univ _,one_div_pos.mpr (mul_pos (sqrt_pos.mpr hQ) ht),hqt,hwt⟩
  have hlim := ((SS3FreeWidthCollapse.freeMean_collapse x y (by norm_num) hq
    (c := fun _ ↦ y) tendsto_const_nhds (u := id) tendsto_id hw hq' hw').2 rfl hc).2 hsmall
  rw [collapse_profile_eq x y left he] at hlim
  have hlim' : Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) := by
    apply hlim.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ),hq'] with t ht hqt
    have hQ : 0 < q t := by linarith
    have hDen : SS3HeldSkew.denominatorInverse (1/(sqrt (q t)*t)) (q t) = t := by
      unfold SS3HeldSkew.denominatorInverse
      field_simp [ht.ne',(sqrt_pos.mpr hQ).ne']
    change _ = SS3HeldSkew.objective x (w t) (y,1/(sqrt (q t)*t),q t)
    unfold SS3HeldSkew.objective
    rw [hDen] <;> rfl
  have hB (p) (hp : p ∈ domain) : objective x p < B := triple_bound hn x y hc hp
  refine ⟨hpath,hlim',⟨?_,?_⟩,hB⟩
  · rintro _ ⟨p,hp,rfl⟩
    exact (hB p hp).le
  · intro M hM
    exact le_of_tendsto hlim' (hpath.mono fun t ht ↦ hM ⟨_,ht,rfl⟩)

/-- For a two-level sample at minority mass one third, the sharp
collapse height is the reciprocal gap to the sample size, at the
majority endpoint in the corresponding orientation. -/
theorem critical_two_level {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l r : ℝ} (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hm : 3*min (TDist.multiplicity x l) (TDist.multiplicity x r)=n) :
    let left := decide (TDist.multiplicity x l ≤ TDist.multiplicity x r)
    let y := if left then r else l
    let B := (r-l)⁻¹^n
    (∀ᶠ t in atTop, collapsePath y left t ∈ domain) ∧
    Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) ∧
    IsLUB (objective x '' domain) B ∧ ∀ p ∈ domain, objective x p < B := by
  classical
  intro left y B
  have hD : 0 < r-l := sub_pos.mpr hlr
  have hset : (Finset.univ.filter fun i ↦ x i ≠ l) =
      (Finset.univ.filter fun i ↦ x i = r) := by
    ext i
    simp only [Finset.mem_filter,Finset.mem_univ,true_and]
    exact ⟨fun h ↦ (hx i).resolve_left h,fun h ↦ h ▸ hlr.ne'⟩
  have hcounts : TDist.multiplicity x l+TDist.multiplicity x r = n := by
    unfold TDist.multiplicity
    rw [← hset,Finset.card_filter_add_card_filter_not]
    simp
  have hmid (a b : ℝ) (hM : 3*TDist.multiplicity x b = n)
      (hC : TDist.multiplicity x a+TDist.multiplicity x b=n)
      (hset : (Finset.univ.filter fun i ↦ x i ≠ a) =
        (Finset.univ.filter fun i ↦ x i = b))
      (hlog : ∀ i, x i = b → log |x i-a| = log (r-l)) :
      TDist.exponent x a 2 = 0 ∧
        exp (-3 * ∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ a), log |x i-a|) = B := by
    have hℝ : (3:ℝ)*TDist.multiplicity x b=n := by exact_mod_cast hM
    have hC' : (TDist.multiplicity x a : ℝ)+TDist.multiplicity x b=n := by exact_mod_cast hC
    refine ⟨by unfold TDist.exponent; linarith,?_⟩
    rw [hset]
    have he : (∑ i ∈ Finset.univ.filter (fun i ↦ x i = b), log |x i-a|) =
        (TDist.multiplicity x b : ℝ)*log (r-l) := by
      rw [show (∑ i ∈ Finset.univ.filter (fun i ↦ x i = b), log |x i-a|) =
          ∑ _i ∈ Finset.univ.filter (fun i ↦ x i = b), log (r-l) from
        Finset.sum_congr rfl fun i hi ↦ hlog i (Finset.mem_filter.mp hi).2]
      simp [TDist.multiplicity,nsmul_eq_mul]
    rw [he]
    unfold B
    rw [← exp_log (inv_pos.mpr hD),← exp_nat_mul,log_inv]
    congr 1
    linear_combination -log (r-l)*hℝ
  by_cases h : TDist.multiplicity x l ≤ TDist.multiplicity x r
  · have hl : left = true := by simp [left,h]
    have hy : y = r := by simp [y,hl]
    have hset' : (Finset.univ.filter fun i ↦ x i ≠ r) =
        (Finset.univ.filter fun i ↦ x i = l) := by
      ext i
      simp only [Finset.mem_filter,Finset.mem_univ,true_and]
      exact ⟨fun hr ↦ (hx i).resolve_right hr,fun hi ↦ hi ▸ hlr.ne⟩
    have hm' : 3*TDist.multiplicity x l=n := by simpa only [min_eq_left h] using hm
    obtain ⟨hc,hB⟩ := hmid r l hm' (by omega) hset' (fun i hi ↦ by
      rw [hi,abs_of_neg (sub_neg.mpr hlr),neg_sub])
    rw [hl,hy]
    simpa only [hB] using critical_extreme_collapse hn x r true (fun i ↦
      (hx i).elim (fun e ↦ e.le.trans hlr.le) (fun e ↦ e.le)) hc
  · have hl : left = false := by simp [left,h]
    have hy : y = l := by simp [y,hl]
    have hm' : 3*TDist.multiplicity x r=n := by simpa only [min_eq_right (le_of_not_ge h)] using hm
    obtain ⟨hc,hB⟩ := hmid l r hm' hcounts hset (fun i hi ↦ by rw [hi,abs_of_pos hD])
    rw [hl,hy]
    simpa only [hB] using critical_extreme_collapse hn x l false (fun i ↦
      (hx i).elim (fun e ↦ e.ge) (fun e ↦ hlr.le.trans_eq e.symm)) hc


end
end UnivariateML.AF3StudentTriple
end
