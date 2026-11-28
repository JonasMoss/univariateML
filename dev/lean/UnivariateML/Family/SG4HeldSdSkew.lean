module

public import UnivariateML.Family.SG4Chart
public import UnivariateML.Generic.SG4Envelope
public import UnivariateML.Generic.SG4Power
public import UnivariateML.Family.SG3Uniform

set_option linter.style.header false

/-! # Held standard deviation and skew
-/

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML.SG4HeldSdSkew

open SG4Chart

def domain (σ z : ℝ) : Set Chart :=
  (finite ∩ heldSd σ) ∩ {p | p.2.2.2 = z}

private theorem fixed_skew_boundary {σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Ioo (-1 : ℝ) 1) {s : ℕ → Chart} {b : Chart}
    (hb : b ∉ domain σ z) (hs : ∀ k, s k ∈ domain σ z)
    (ht : Tendsto s atTop (𝓝 b)) : ∃ c, b = (c,2*sqrt 3*σ,0,z) := by
  rcases b with ⟨c,S,t,w⟩
  have ht' : Tendsto (fun k ↦ (s k).2.2.1) atTop (𝓝 t) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp ht
  have hS' : Tendsto (fun k ↦ (s k).2.1) atTop (𝓝 S) :=
    (continuous_fst.comp continuous_snd).tendsto _ |>.comp ht
  have hw' : Tendsto (fun k ↦ (s k).2.2.2) atTop (𝓝 w) :=
    (continuous_snd.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp ht
  have hw : w = z := tendsto_nhds_unique hw' ((tendsto_const_nhds (x := z)).congr
    fun k ↦ (hs k).2.symm)
  subst w
  have hfeas (k : ℕ) : s k ∈ finite := (hs k).1.1
  have ht₀ := ge_of_tendsto ht' (.of_forall fun k ↦ (hfeas k).2.2.1.1.le)
  have ht₁ := le_of_tendsto ht' (.of_forall fun k ↦ (hfeas k).2.2.1.2)
  have hS₀ := ge_of_tendsto hS' (.of_forall fun k ↦ (hfeas k).2.1.le)
  have hσ' : S * dispersion t z / 2 = σ := heldSd_preserved hfeas
    (fun k ↦ (hs k).1.2) ht
  have hS : 0 < S := by
    rcases hS₀.eq_or_lt with he | h
    · rw [← he,zero_mul,zero_div] at hσ'
      exact (hσ.ne' hσ'.symm).elim
    · exact h
  have ht₀' : t = 0 := by
    by_contra hn'
    exact hb ⟨⟨⟨mem_univ _,hS,⟨lt_of_le_of_ne ht₀ (Ne.symm hn'),ht₁⟩,hz⟩,hσ'⟩,rfl⟩
  subst t
  have hwidth : S = 2*sqrt 3*σ := by
    rw [dispersion_zero] at hσ'
    have hsqrt : sqrt (3 : ℝ) * sqrt (1/3 : ℝ) = 1 := by
      rw [← sqrt_mul (by norm_num : 0 ≤ (3 : ℝ))]
      norm_num
    calc
      S = (S*sqrt (1/3))*sqrt 3 := by rw [mul_assoc,mul_comm (sqrt (1/3)) _,hsqrt,mul_one]
      _ = _ := by rw [show S*sqrt (1/3)=2*σ by linarith]; ring
  exact ⟨c,by rw [hwidth]⟩

private theorem feasible_positive {n : ℕ} (x : Fin n → ℝ) {σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    ∃ p ∈ domain σ z, 0 < value x p := by
  have hW := dispersion_pos (show 0 ≤ (1 : ℝ) by norm_num) z
  let S := 2*σ / dispersion 1 z
  have hS : 0 < S := div_pos (by positivity) hW
  refine ⟨(0,S,1,z),⟨⟨⟨mem_univ _,hS,by norm_num,hz⟩,?_⟩,rfl⟩,?_⟩
  · change S*dispersion 1 z/2 = σ
    dsimp [S]
    field_simp
  · change (S*normalizer 1)⁻¹ ^ n * exp (-∑ k, ratio (x k) 0 S z ^ (1/(1:ℝ))) > 0
    have hΓ : normalizer 1 = 1 := by norm_num [normalizer]
    rw [hΓ,mul_one]
    exact mul_pos (pow_pos (inv_pos.mpr hS) _) (exp_pos _)

private theorem comparison {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ z F : ℝ} (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) (hF : 0 ≤ F)
    (hupper : ∀ (s : ℕ → Chart) c, (∀ j, s j ∈ domain σ z) →
      Tendsto s atTop (𝓝 (c,2*sqrt 3*σ,0,z)) →
      ∀ A > F, ∀ᶠ j in atTop, value x (s j) < A)
    (hlower : ∀ M, (∀ y ∈ domain σ z, value x y ≤ M) → F ≤ M) :
    let D := domain σ z
    let f := value x
    ((∃ y ∈ D, IsMaxOn f D y) ↔ ∃ y ∈ D, F ≤ f y) ∧
    ((¬ ∃ y ∈ D, IsMaxOn f D y) →
      IsLUB (f '' D) F ∧ 0 < F ∧
      ∀ p : ℕ → Chart, ∀ b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ closure D \ D) :=
  SG4Envelope.criterion_failure (D := domain σ z) (f := value x) (F := F)
    ((continuous_value x).mono fun _ h ↦ h.1.1)
    (fun a ha ↦ by
      obtain ⟨K,hK,_,hs⟩ := heldSd_superlevel hn x hσ ha
      exact ⟨K,hK,fun q hq ↦ hs ⟨hq.1.1,hq.2⟩⟩) hF
    (fun s b hb hs ht ↦ by
      obtain ⟨c,rfl⟩ := fixed_skew_boundary hσ hz hb hs ht
      exact hupper s c hs ht) hlower
    (feasible_positive x hσ hz)

/-- If two observations are farther apart than the uniform width,
a finite fit attains at held positive sd and held interior skew. -/
theorem attains_outside {n : ℕ} (x : Fin n → ℝ) {σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Ioo (-1 : ℝ) 1) (i j : Fin n)
    (hspan : 2*sqrt 3*σ < x j-x i) :
    ∃ p ∈ domain σ z, IsMaxOn (value x) (domain σ z) p := by
  have hn : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le i.val) i.isLt
  let S := 2*sqrt 3*σ
  have hS : 0 < S := by dsimp [S]; positivity
  refine (comparison hn x hσ hz (F := 0) le_rfl ?_ ?_).1.mpr ?_
  · intro s c hs ht A hA
    have hfeas (k : ℕ) : s k ∈ finite := (hs k).1.1
    suffices Tendsto (value x ∘ s) atTop (𝓝 0) from this.eventually (gt_mem_nhds hA)
    rcases lt_or_ge (c+S*((1+z)/2)) (x j) with h | h
    · exact uniform_outside_right x hS ⟨hz.1.le,hz.2.le⟩ hfeas ht j h
    · have hl : x i < c-S*((1-z)/2) := by dsimp [S] at *; nlinarith [hspan,h]
      exact uniform_outside_left x hS ⟨hz.1.le,hz.2.le⟩ hfeas ht i hl
  · intro M hM
    obtain ⟨q,hq,hval⟩ := feasible_positive x hσ hz
    exact hval.le.trans (hM q hq)
  · obtain ⟨q,hq,hval⟩ := feasible_positive x hσ hz
    exact ⟨q,hq,hval.le⟩

private theorem small_power {b : ℝ} (hb₀ : 0 < b) (hb₁ : b < 1) :
    Tendsto (fun t : ℝ ↦ b^(1/t)/t^2) (𝓝[>] 0) (𝓝 0) := by
  have hb : 0 < -log b := neg_pos.mpr (log_neg hb₀ hb₁)
  have ht : Tendsto (fun t : ℝ ↦ 1/t) (𝓝[>] 0) atTop := by
    simpa only [one_div] using (tendsto_inv_nhdsGT_zero (𝕜 := ℝ))
  apply ((tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 2 (-log b) hb).comp ht).congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t _
  simp only [Function.comp_def,rpow_two,div_pow,one_pow,neg_neg,rpow_def_of_pos hb₀]
  ring

/-- At a strictly supporting uniform interval, the finite peak gain at
held sd beats the likelihood of the uniform face. -/
theorem beats_uniform_inside {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ z c : ℝ} (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hx : ∀ i, x i ∈ Ioo (c-(2*sqrt 3*σ)*((1-z)/2)) (c+(2*sqrt 3*σ)*((1+z)/2))) :
    ∃ p ∈ domain σ z, (2*sqrt 3*σ)⁻¹ ^ n < value x p := by
  let S (t : ℝ) := 2*σ / dispersion t z
  let S₀ := 2*sqrt 3*σ
  have hS (t : ℝ) (ht : 0 ≤ t) : 0 < S t := div_pos (by positivity) (dispersion_pos ht z)
  have hS₀ : 0 < S₀ := by dsimp [S₀]; positivity
  have hzero : sqrt (1/3 : ℝ) * sqrt 3 = 1 := by
    rw [← sqrt_mul (by norm_num : 0 ≤ (1/3 : ℝ))]
    norm_num
  have hSface : S 0 = S₀ := by
    dsimp [S,S₀]
    rw [dispersion_zero]
    apply (div_eq_iff (sqrt_pos.mpr (by norm_num : (0 : ℝ) < 1/3)).ne').mpr
    calc 2*σ = 2*σ*(sqrt (1/3)*sqrt 3) := by rw [hzero,mul_one]
         _ = _ := by ring
  let R (i : Fin n) (t : ℝ) := ratio (x i) c (S t) z
  have hcS : ContinuousAt S 0 := continuousAt_const.div
    (continuous_dispersion (le_refl (0 : ℝ)) z) (dispersion_pos (le_refl (0 : ℝ)) z).ne'
  have hl : 0 < S 0*((1-z)/2) := mul_pos (hS 0 (le_refl (0 : ℝ))) (by linarith [hz.2])
  have hr : 0 < S 0*((1+z)/2) := mul_pos (hS 0 (le_refl (0 : ℝ))) (by linarith [hz.1])
  have hR (i : Fin n) : ContinuousAt (R i) 0 := by
    unfold R ratio
    fun_prop (disch := first | exact hl.ne' | exact hr.ne')
  have hR₀ (i : Fin n) : R i 0 < 1 := by
    change ratio (x i) c (S 0) z < 1
    unfold ratio
    rw [max_lt_iff]
    exact ⟨(div_lt_iff₀ hl).mpr (by rw [hSface]; linarith [(hx i).1]),
      (div_lt_iff₀ hr).mpr (by rw [hSface]; linarith [(hx i).2])⟩
  obtain ⟨i,_,hi⟩ := Finset.exists_max_image Finset.univ (fun i ↦ R i 0)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  obtain ⟨b,hb,hb₁⟩ := exists_between (max_lt zero_lt_one (hR₀ i))
  have hb₀ : 0 < b := (le_max_left _ _).trans_lt hb
  have hsmall : ∀ᶠ t in 𝓝[>] (0 : ℝ), ∀ j, R j t < b := by
    rw [Filter.eventually_all]
    intro j
    have hj := ((hi j (Finset.mem_univ _)).trans (le_max_right _ _)).trans_lt hb
    exact ((hR j).tendsto.eventually (gt_mem_nhds hj)).filter_mono nhdsWithin_le_nhds
  have hshape : ∀ᶠ t in 𝓝[>] (0 : ℝ), t ∈ Ioo 0 1 := Ioo_mem_nhdsGT zero_lt_one
  obtain ⟨t,ht,hs,hdec⟩ := (hshape.and
    (hsmall.and ((small_power hb₀ hb₁).eventually (gt_mem_nhds
      (show (0 : ℝ) < 1/16 by norm_num))))).exists
  have ht' : t ∈ Ioc (0 : ℝ) 1 := ⟨ht.1,ht.2.le⟩
  let p : Chart := (c,S t,t,z)
  have hp : p ∈ finite := ⟨mem_univ _,hS t ht.1.le,ht',hz⟩
  refine ⟨p,⟨⟨hp,?_⟩,rfl⟩,?_⟩
  · change (2*σ / dispersion t z) * dispersion t z / 2 = σ
    field_simp [(dispersion_pos ht.1.le z).ne']
  have hpen (j : Fin n) : (R j t)^(1/t) ≤ t^2/16 := by
    have hR_nonneg : 0 ≤ R j t := ratio_nonneg (hS t ht.1.le) hz
    exact (rpow_le_rpow hR_nonneg (hs j).le (one_div_pos.mpr ht.1).le).trans
      (by have h := (div_lt_iff₀ (sq_pos_of_pos ht.1)).mp hdec
          linarith)
  have hsum : ∑ j, (R j t)^(1/t) ≤ (n : ℝ)*(t^2/16) := by
    simpa using Finset.sum_le_sum (s := Finset.univ) (fun j _ ↦ hpen j)
  let P := dispersion t z / (2*σ*normalizer t)
  have hΓ : 0 < normalizer t := Gamma_pos_of_pos (by positivity [ht.1])
  have hP : 0 < P := div_pos (dispersion_pos ht.1.le z) (by positivity)
  have hPe : (S t*normalizer t)⁻¹ = P := by
    dsimp [S,P]
    field_simp [(dispersion_pos ht.1.le z).ne']
  have hU : S₀⁻¹ = sqrt (1/3) / (2*σ) := by
    apply (eq_div_iff (by positivity : (2 : ℝ)*σ ≠ 0)).mpr
    dsimp [S₀]
    apply (mul_left_cancel₀ (sqrt_pos.mpr (by norm_num : (0 : ℝ) < 3)).ne')
    rw [mul_comm _ (sqrt (1/3)),hzero]
    field_simp
  have hg := log_peak_gain ht' z
  have hlog : t^2/8 ≤ log P-log S₀⁻¹ := by
    rw [hU,log_div (sqrt_pos.mpr (by norm_num : (0:ℝ) < 1/3)).ne'
      (by positivity : (2:ℝ)*σ ≠ 0)]
    dsimp [P]
    rw [log_div (dispersion_pos ht.1.le z).ne' (by positivity : (2:ℝ)*σ*normalizer t ≠ 0),
      log_mul (by positivity : (2:ℝ)*σ ≠ 0) hΓ.ne']
    rw [log_div (dispersion_pos ht.1.le z).ne' hΓ.ne'] at hg
    linarith
  change S₀⁻¹ ^ n < (S t*normalizer t)⁻¹ ^ n * exp (-∑ j, (R j t)^(1/t))
  rw [hPe,← exp_log (inv_pos.mpr hS₀),← exp_log hP,← exp_nat_mul,← exp_nat_mul,
    ← exp_add]
  apply exp_lt_exp.mpr
  have hnR : 0 < (n : ℝ) := by exact_mod_cast hn
  nlinarith [mul_le_mul_of_nonneg_left hlog hnR.le,mul_pos hnR (sq_pos_of_pos ht.1)]

/-- Every interior-range sample, including constant samples, attains when
sd and skew are held. The hypothesis gives a strictly supporting interval. -/
theorem attains_inside {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ z c : ℝ} (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1)
    (hx : ∀ i, x i ∈ Ioo (c-(2*sqrt 3*σ)*((1-z)/2)) (c+(2*sqrt 3*σ)*((1+z)/2))) :
    ∃ p ∈ domain σ z, IsMaxOn (value x) (domain σ z) p := by
  let S := 2*sqrt 3*σ
  let F := S⁻¹ ^ n
  have hS : 0 < S := by dsimp [S]; positivity
  obtain ⟨p,hp,hval⟩ := beats_uniform_inside hn x hσ hz hx
  exact (comparison hn x hσ hz (F := F) (pow_nonneg (inv_nonneg.mpr hS.le) _)
    (fun s _ hs ht ↦ uniform_peak_upper x hS (fun j ↦ (hs j).1.1) ht)
    (fun M hM ↦ hval.le.trans (hM p hp))).1.mpr ⟨p,hp,hval.le⟩

open Classical in
/-- The number of observations at a given sample level. -/
noncomputable def count {n : ℕ} (x : Fin n → ℝ) (a : ℝ) : ℝ :=
  ((Finset.univ.filter fun i ↦ x i = a).card : ℝ)

/-- A level that occurs in the sample has positive multiplicity. -/
theorem count_pos {n : ℕ} (x : Fin n → ℝ) (i : Fin n) : 0 < count x (x i) := by
  classical
  unfold count
  exact_mod_cast Finset.card_pos.mpr ⟨i,by simp⟩

/-- Decompose the sample loss by two distinct levels and their complement. -/
theorem sum_levels {n : ℕ} (x : Fin n → ℝ) {L H : ℝ} (hh : L ≠ H) (f : ℝ → ℝ) :
    ∑ i, f (x i) = count x L*f L + count x H*f H +
      ∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ L ∧ x i ≠ H), f (x i) := by
  classical
  have hconst (a : ℝ) :
      ∑ i ∈ Finset.univ.filter (fun i ↦ x i = a), f (x i) = count x a * f a := by
    calc
      _ = ∑ _i ∈ Finset.univ.filter (fun i ↦ x i = a), f a := by
        apply Finset.sum_congr rfl
        intro i hi
        rw [(Finset.mem_filter.mp hi).2]
      _ = _ := by simp [count,nsmul_eq_mul]
  rw [← hconst L,← hconst H]
  simp only [Finset.sum_filter]
  rw [← Finset.sum_add_distrib,← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  by_cases hL : x i = L
  · simp [hL,hh]
  · by_cases hH : x i = H
    · simp [hH,hh.symm]
    · simp [hL,hH]

noncomputable def contactHeight (S w A B : ℝ) (n : ℕ) : ℝ :=
  S⁻¹ ^ n * exp (-(exp (-eulerMascheroniConstant)*(A/w)^w*(B/(1-w))^(1-w)))

private noncomputable def alpha (w A t : ℝ) := (w/A)^(t/(1-t))
private noncomputable def denom (w A B t : ℝ) := w*alpha w A t+(1-w)*alpha (1-w) B t
private noncomputable def penalty (w A B t : ℝ) :=
  (sqrt 3 * dispersion t (1-2*w))^(1/t) / (denom w A B t)^((1-t)/t)

private theorem penalty_limit {w A B : ℝ} (hw : w ∈ Ioo 0 1) (hA : 0 < A) (hB : 0 < B) :
    Tendsto (penalty w A B) (𝓝[>] 0)
      (𝓝 (exp (-eulerMascheroniConstant)*(A/w)^w*(B/(1-w))^(1-w))) := by
  exact SG3Uniform.weighted_extreme_penalty_limit hw hA hB

private theorem power_den_pos {w A B t : ℝ} (hw : w ∈ Ioo 0 1) (hA : 0 < A) (hB : 0 < B) :
    0 < denom w A B t :=
  add_pos (mul_pos hw.1 (rpow_pos_of_pos (div_pos hw.1 hA) _))
    (mul_pos (sub_pos.mpr hw.2) (rpow_pos_of_pos (div_pos (sub_pos.mpr hw.2) hB) _))

private theorem exponents {t : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1) :
    1 / (1/t-1) = t/(1-t) ∧ 1/t-1 = (1-t)/t := by
  have h₂ : 1-t ≠ 0 := (sub_pos.mpr ht.2).ne'
  have h : 1/t-1 = (1-t)/t := by field_simp [ht.1.ne']
  exact ⟨by rw [h,one_div,inv_div],h⟩

private theorem weighted_bound {q : Chart} {σ z L H A B : ℝ}
    (hp : q ∈ domain σ z) (ht : q.2.2.1 < 1) (hA : 0 < A) (hB : 0 < B)
    (hspan : H-L = 2*sqrt 3*σ) :
    let t := q.2.2.1
    let w := (1-z)/2
    penalty w A B t ≤
      A*ratio L q.1 q.2.1 z ^ (1/t) + B*ratio H q.1 q.2.1 z ^ (1/t) := by
  intro t w
  have hf := hp.1.1
  have hz : z ∈ Ioo (-1 : ℝ) 1 := hp.2 ▸ hf.2.2.2
  have hw : w ∈ Ioo (0 : ℝ) 1 := ⟨by dsimp [w]; linarith [hz.2],
    by dsimp [w]; linarith [hz.1]⟩
  have hw' : 0 < 1-w := sub_pos.mpr hw.2
  have he : 1 < 1/t := (lt_div_iff₀ hf.2.2.1.1).mpr (by simpa using ht)
  have hsigma : q.2.1*dispersion t z/2 = σ := by
    have h := hp.1.2
    change q.2.1*dispersion t q.2.2.2/2 = σ at h
    rwa [hp.2] at h
  have hW : (H-L)/q.2.1 = sqrt 3*dispersion t z := by
    rw [hspan]
    apply (div_eq_iff hf.2.1.ne').mpr
    linear_combination -2*sqrt 3*hsigma
  have hsum : (H-L)/q.2.1 ≤ w*ratio L q.1 q.2.1 z+(1-w)*ratio H q.1 q.2.1 z := by
    have hwz : 1-w=(1+z)/2 := by dsimp [w]; ring
    have hL : (q.1-L)/q.2.1 ≤ w*ratio L q.1 q.2.1 z := by
      calc
        _ = w*((q.1-L)/(q.2.1*w)) := by field_simp [hf.2.1.ne',hw.1.ne']
        _ ≤ _ := mul_le_mul_of_nonneg_left (le_max_left _ _) hw.1.le
    have hH : (H-q.1)/q.2.1 ≤ (1-w)*ratio H q.1 q.2.1 z := by
      calc
        _ = (1-w)*((H-q.1)/(q.2.1*(1-w))) := by field_simp
        _ ≤ _ := by rw [hwz]; exact mul_le_mul_of_nonneg_left (le_max_right _ _) (by linarith)
    rw [show H-L=(q.1-L)+(H-q.1) by ring,add_div]
    exact add_le_add hL hH
  have h := SG4Power.two_term_bound he hw.1 hw.2 hA hB
    (ratio_nonneg hf.2.1 hz (x := L) (c := q.1))
    (ratio_nonneg hf.2.1 hz (x := H) (c := q.1))
  dsimp only at h
  obtain ⟨h₁,h₂⟩ := exponents ⟨hf.2.2.1.1,ht⟩
  rw [h₁,h₂] at h
  refine le_trans ?_ h
  unfold penalty denom alpha
  rw [show 1-2*w=z by dsimp [w]; ring]
  apply div_le_div_of_nonneg_right _ (rpow_nonneg (power_den_pos hw hA hB).le _)
  apply rpow_le_rpow (mul_nonneg (sqrt_nonneg _) (dispersion_pos hf.2.2.1.1.le z).le) _
    (one_div_pos.mpr hf.2.2.1.1).le
  rwa [← hW]

/-- The held-weight contact penalty bounds likelihood along every
uniform sequence at exact width contact, regardless of join drift. -/
theorem contact_upper {n : ℕ} (x : Fin n → ℝ) {σ z : ℝ} (hσ : 0 < σ)
    {i j : Fin n} (hspan : x j-x i = 2*sqrt 3*σ) {s : ℕ → Chart} {c : ℝ}
    (hs : ∀ k, s k ∈ domain σ z) (hlim : Tendsto s atTop (𝓝 (c,2*sqrt 3*σ,0,z))) :
    let w := (1-z)/2
    ∀ U > contactHeight (2*sqrt 3*σ) w (count x (x i)) (count x (x j)) n,
      ∀ᶠ k in atTop, value x (s k) < U := by
  intro w U hU
  let R := 2*sqrt 3*σ
  let A := count x (x i)
  let B := count x (x j)
  let t (k : ℕ) := (s k).2.2.1
  have hA : 0 < A := count_pos x i
  have hB : 0 < B := count_pos x j
  have hR : 0 < R := by dsimp [R]; positivity
  have hLH : x i ≠ x j := by intro he; rw [he,sub_self] at hspan; exact hR.ne' hspan.symm
  have hw (k : ℕ) : (s k).2.2.2 = z := (hs k).2
  have hfeas (k : ℕ) : s k ∈ finite := (hs k).1.1
  have hz : z ∈ Ioo (-1 : ℝ) 1 := hw 0 ▸ (hfeas 0).2.2.2
  have hw' : w ∈ Ioo (0 : ℝ) 1 := ⟨by dsimp [w]; linarith [hz.2],
    by dsimp [w]; linarith [hz.1]⟩
  have ht : Tendsto t atTop (𝓝 (0 : ℝ)) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hlim
  have ht' : Tendsto t atTop (𝓝[>] (0 : ℝ)) :=
    tendsto_nhdsWithin_iff.mpr ⟨ht,.of_forall fun k ↦ (hfeas k).2.2.1.1⟩
  have hS : Tendsto (fun k ↦ (s k).2.1) atTop (𝓝 R) :=
    (continuous_fst.comp continuous_snd).tendsto _ |>.comp hlim
  have hΓ : Tendsto (fun k ↦ normalizer (t k)) atTop (𝓝 1) :=
    normalizer_limit_zero.comp ht
  have hpeak := ((hS.mul hΓ).inv₀ (mul_pos hR one_pos).ne').pow n
  rw [mul_one] at hpeak
  have hP := (penalty_limit hw' hA hB).comp ht'
  have h := (hpeak.mul hP.neg.rexp).eventually (gt_mem_nhds hU)
  filter_upwards [h,ht.eventually (gt_mem_nhds zero_lt_one)] with k hk hkt
  refine lt_of_le_of_lt ?_ hk
  let f (a : ℝ) := ratio a (s k).1 (s k).2.1 z ^ (1/t k)
  have hf (a : ℝ) : 0 ≤ f a := rpow_nonneg (ratio_nonneg (hfeas k).2.1 hz) _
  have hb := weighted_bound (hs k) hkt hA hB hspan
  have hs' : penalty w A B (t k) ≤ ∑ i, f (x i) := by
    rw [sum_levels x hLH f]
    exact hb.trans (le_add_of_nonneg_right (Finset.sum_nonneg fun a _ ↦ hf (x a)))
  unfold value likelihood
  rw [hw k]
  exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg hs'))
    (pow_nonneg (inv_nonneg.mpr (mul_pos (hfeas k).2.1
      (Gamma_pos_of_pos (by positivity [(hfeas k).2.2.1.1]))).le) _)

/-- The optimized exact-width contact likelihood is reachable at the supported interval. -/
theorem contact_reaches {n : ℕ} (x : Fin n → ℝ) {σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Ioo (-1 : ℝ) 1) {i j : Fin n}
    (hspan : x j-x i = 2*sqrt 3*σ) (hx : ∀ k, x k ∈ Icc (x i) (x j)) :
    SG4Envelope.Reaches (domain σ z) (value x)
      (x i+(2*sqrt 3*σ)*((1-z)/2),2*sqrt 3*σ,0,z)
      (contactHeight (2*sqrt 3*σ) ((1-z)/2) (count x (x i)) (count x (x j)) n) := by
  classical
  let L := x i
  let H := x j
  let Q := 2*sqrt 3*σ
  have hQ : 0 < Q := by dsimp [Q]; positivity
  have hdiff : H-L = Q := hspan
  have hLH : L < H := sub_pos.mp (hdiff.symm ▸ hQ)
  let w := (1-z)/2
  have hw : w ∈ Ioo (0 : ℝ) 1 := ⟨by dsimp [w]; linarith [hz.2],
    by dsimp [w]; linarith [hz.1]⟩
  have hw₁ : 0 < 1-w := sub_pos.mpr hw.2
  have hwz : 1-w = (1+z)/2 := by dsimp [w]; ring
  let A := count x L
  let B := count x H
  have hA : 0 < A := count_pos x i
  have hB : 0 < B := count_pos x j
  let S (t : ℝ) := 2*σ / dispersion t z
  let a (t : ℝ) := alpha w A t
  let b (t : ℝ) := alpha (1-w) B t
  let d (t : ℝ) := denom w A B t
  let c (t : ℝ) := L+Q*w*a t/d t
  let p (t : ℝ) : Chart := (c t,S t,t,z)
  let r (t : ℝ) := sqrt 3*dispersion t z
  let s : Finset (Fin n) := Finset.univ.filter fun k ↦ x k ≠ L ∧ x k ≠ H
  have hS (t : ℝ) (ht : 0 ≤ t) : 0 < S t := div_pos (by positivity) (dispersion_pos ht z)
  have ha (t : ℝ) : 0 < a t := rpow_pos_of_pos (div_pos hw.1 hA) _
  have hb (t : ℝ) : 0 < b t := rpow_pos_of_pos (div_pos hw₁ hB) _
  have hd (t : ℝ) : 0 < d t := power_den_pos hw hA hB
  have hc₁ (t : ℝ) : L < c t := lt_add_of_pos_right L
    (div_pos (mul_pos (mul_pos hQ hw.1) (ha t)) (hd t))
  have hc₂ (t : ℝ) : H-c t = Q*(1-w)*b t/d t := by
    dsimp [c]
    rw [sub_add_eq_sub_sub,hdiff,eq_div_iff (hd t).ne']
    change (Q-Q*w*a t/d t)*d t = _
    rw [sub_mul,div_mul_cancel₀ _ (hd t).ne']
    change Q*(w*a t+(1-w)*b t)-Q*w*a t = _
    ring
  have hr (t : ℝ) (ht : 0 ≤ t) : Q = S t*r t := by
    dsimp [S,r,Q]
    field_simp [(dispersion_pos ht z).ne']
  have hct (t : ℝ) (ht : t ∈ Ioo (0 : ℝ) 1) : p t ∈ domain σ z := by
    refine ⟨⟨⟨mem_univ _,hS t ht.1.le,⟨ht.1,ht.2.le⟩,hz⟩,?_⟩,rfl⟩
    change (2*σ/dispersion t z)*dispersion t z/2 = σ
    field_simp [(dispersion_pos ht.1.le z).ne']
  have hzero : sqrt (1/3 : ℝ) * sqrt 3 = 1 := by
    rw [← sqrt_mul (by norm_num : 0 ≤ (1/3 : ℝ))]
    norm_num
  have hS₀ : S 0 = Q := by
    dsimp [S,Q]
    rw [dispersion_zero]
    apply (div_eq_iff (sqrt_pos.mpr (by norm_num : (0 : ℝ) < 1/3)).ne').mpr
    calc 2*σ = 2*σ*(sqrt (1/3)*sqrt 3) := by rw [hzero,mul_one]
         _ = _ := by ring
  have hcS : ContinuousAt S 0 := continuousAt_const.div
    (continuous_dispersion (le_refl (0 : ℝ)) z) (dispersion_pos (le_refl (0 : ℝ)) z).ne'
  have halpha (v N : ℝ) (h : 0 < v/N) : ContinuousAt (alpha v N) 0 := by
    unfold alpha
    have hu : ContinuousAt (fun t : ℝ ↦ t/(1-t)) 0 := by fun_prop (disch := norm_num)
    exact (continuous_const_rpow h.ne').continuousAt.comp (f := fun t : ℝ ↦ t/(1-t)) hu
  have hca : ContinuousAt a 0 := halpha w A (div_pos hw.1 hA)
  have hcb : ContinuousAt b 0 := halpha (1-w) B (div_pos hw₁ hB)
  have hcd : ContinuousAt d 0 := by change ContinuousAt (fun t ↦ w*a t+(1-w)*b t) 0; fun_prop
  have hc₀ : c 0 = L+Q*w := by simp [c,a,d,denom,alpha]
  have hcc : ContinuousAt c 0 := by unfold c; fun_prop (disch := exact (hd 0).ne')
  have hratio (k : Fin n) (hk : k ∈ s) :
      Tendsto (fun t ↦ ratio (x k) (c t) (S t) z ^ (1/t)) (𝓝[>] 0) (𝓝 0) := by
    have hkh := (Finset.mem_filter.mp hk).2
    have hL : L < x k := lt_of_le_of_ne (hx k).1 (Ne.symm hkh.1)
    have hH : x k < H := lt_of_le_of_ne (hx k).2 hkh.2
    let g (t : ℝ) := ratio (x k) (c t) (S t) z
    have hg : ContinuousAt g 0 := by
      have h₁ : 0 < S 0*((1-z)/2) := mul_pos (hS 0 (le_refl _)) hw.1
      have h₂ : 0 < S 0*((1+z)/2) := mul_pos (hS 0 (le_refl _)) (hwz ▸ hw₁)
      unfold g ratio
      fun_prop (disch := first | exact h₁.ne' | exact h₂.ne')
    have hg₀ : g 0 < 1 := by
      dsimp [g,ratio]
      rw [hS₀,hc₀,← hwz,max_lt_iff]
      refine ⟨(div_lt_iff₀ (mul_pos hQ hw.1)).mpr ?_,
        (div_lt_iff₀ (mul_pos hQ hw₁)).mpr ?_⟩
      · linarith
      · nlinarith [hdiff,hH]
    obtain ⟨k₀,hk₀,hk₁⟩ := exists_between (max_lt zero_lt_one hg₀)
    have hkpos : 0 < k₀ := (le_max_left _ _).trans_lt hk₀
    have hh : Tendsto (fun t : ℝ ↦ k₀^(1/t)) (𝓝[>] 0) (𝓝 0) := by
      simpa only [Function.comp_def,one_div] using
        (tendsto_rpow_atTop_of_base_lt_one k₀ (by linarith) hk₁).comp tendsto_inv_nhdsGT_zero
    have hnear := ((hg.tendsto.eventually
      (gt_mem_nhds ((le_max_right _ _).trans_lt hk₀))).filter_mono
        (nhdsWithin_le_nhds (s := Ioi (0 : ℝ))))
    have hpos := self_mem_nhdsWithin (s := Ioi (0 : ℝ)) (a := (0 : ℝ))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    · filter_upwards [hpos] with t ht
      exact rpow_nonneg (ratio_nonneg (hS t ht.le) hz) _
    · filter_upwards [hpos,hnear] with t ht ht'
      exact rpow_le_rpow (ratio_nonneg (hS t ht.le) hz) ht'.le (one_div_pos.mpr ht).le
  have hterms (t : ℝ) (ht : t ∈ Ioo (0 : ℝ) 1) :
      A*ratio L (c t) (S t) z^(1/t)+B*ratio H (c t) (S t) z^(1/t) =
        penalty w A B t := by
    have hSt := hS t ht.1.le
    have hcHt := sub_pos.mp (hc₂ t ▸ div_pos (mul_pos (mul_pos hQ hw₁) (hb t)) (hd t))
    have ha' : ratio L (c t) (S t) z = r t*a t/d t := by
      unfold ratio
      rw [← hwz,max_eq_left ((div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hc₁ t).le)
          (mul_pos hSt hw₁).le).trans (div_nonneg (sub_nonneg.mpr (hc₁ t).le)
            (mul_pos hSt hw.1).le))]
      change (L+Q*w*a t/d t-L)/(S t*w) = _
      rw [hr t ht.1.le]
      field_simp [(hd t).ne',hSt.ne',hw.1.ne']
      ring
    have hb' : ratio H (c t) (S t) z = r t*b t/d t := by
      unfold ratio
      rw [← hwz,max_eq_right ((div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hcHt.le)
          (mul_pos hSt hw.1).le).trans (div_nonneg (sub_nonneg.mpr hcHt.le)
            (mul_pos hSt hw₁).le)),hc₂,hr t ht.1.le]
      field_simp [(hd t).ne',hSt.ne',hw₁.ne']
    rw [ha',hb']
    have he : 1 < 1/t := (lt_div_iff₀ ht.1).mpr (by simpa using ht.2)
    have H := SG4Power.two_term_eq he hw.1 hw.2 hA hB
      (mul_nonneg (sqrt_nonneg _) (dispersion_pos ht.1.le z).le : 0 ≤ r t)
    dsimp only at H
    obtain ⟨h₁,h₂⟩ := exponents ht
    rw [h₁,h₂] at H
    simpa only [a,b,d,alpha,denom,penalty,r,show 1-2*w=z by dsimp [w]; ring] using H
  have hshape : ∀ᶠ t in 𝓝[>] (0 : ℝ), t ∈ Ioo 0 1 := Ioo_mem_nhdsGT zero_lt_one
  have hsum := tendsto_finsetSum s (fun k hk ↦ hratio k hk)
  simp only [Finset.sum_const_zero] at hsum
  have htot : Tendsto (fun t ↦ ∑ k, ratio (x k) (c t) (S t) z^(1/t)) (𝓝[>] 0)
      (𝓝 (exp (-eulerMascheroniConstant)*(A/w)^w*(B/(1-w))^(1-w))) := by
    have h := (penalty_limit hw hA hB).add hsum
    rw [add_zero] at h
    apply h.congr'
    filter_upwards [hshape] with t ht
    change penalty w A B t+(∑ k ∈ s, ratio (x k) (c t) (S t) z^(1/t)) = _
    rw [sum_levels x hLH.ne (fun y ↦ ratio y (c t) (S t) z^(1/t)),hterms t ht]
  have hSw : Tendsto S (𝓝[>] 0) (𝓝 Q) := hS₀ ▸ hcS.tendsto.mono_left nhdsWithin_le_nhds
  have hΓ := normalizer_limit_zero.mono_left (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
  have hpeak := ((hSw.mul hΓ).inv₀ (mul_pos hQ one_pos).ne').pow n
  rw [mul_one] at hpeak
  have hfin : Tendsto (value x ∘ p) (𝓝[>] 0) (𝓝 (contactHeight Q w A B n)) :=
    hpeak.mul htot.neg.rexp
  let τ (j : ℕ) := ((j : ℝ)+2)⁻¹
  have hτ₀ : Tendsto τ atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp
      (tendsto_atTop_add_const_right atTop (2 : ℝ) tendsto_natCast_atTop_atTop)
  have hτ (j : ℕ) : τ j ∈ Ioo (0 : ℝ) 1 := by
    have h : (1 : ℝ) < (j : ℝ)+2 := by linarith [Nat.cast_nonneg (α := ℝ) j]
    exact ⟨inv_pos.mpr (zero_lt_one.trans h),inv_lt_one_of_one_lt₀ h⟩
  have hτ' : Tendsto τ atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hτ₀,.of_forall fun j ↦ (hτ j).1⟩
  have hcl := hcc.tendsto.comp hτ₀
  rw [hc₀] at hcl
  exact ⟨p ∘ τ,fun j ↦ hct (τ j) (hτ j),
    hcl.prodMk_nhds ((hSw.comp hτ').prodMk_nhds (hτ₀.prodMk_nhds tendsto_const_nhds)),
    hfin.comp hτ'⟩

private theorem contact_lower {n : ℕ} (x : Fin n → ℝ) {σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Ioo (-1 : ℝ) 1) {i j : Fin n}
    (hspan : x j-x i = 2*sqrt 3*σ) (hx : ∀ k, x k ∈ Icc (x i) (x j)) :
    ∀ M, (∀ p ∈ domain σ z, value x p ≤ M) →
      contactHeight (2*sqrt 3*σ) ((1-z)/2) (count x (x i)) (count x (x j)) n ≤ M := by
  intro M hM
  obtain ⟨p,hp,_,hv⟩ := contact_reaches x hσ hz hspan hx
  exact le_of_tendsto hv (.of_forall fun j ↦ hM (p j) (hp j))

/-- With sd and skew held, all off-contact samples attain. At exact
contact a finite witness must reach the count-weighted uniform trace.
If none does, the trace is the supremum and every convergent maximizing
subsequence ends at the uniform interval on the sample range. -/
theorem criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ z : ℝ} (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) :
    ∃ i j : Fin n, (∀ k, x k ∈ Icc (x i) (x j)) ∧
      let R := x j-x i
      let S := 2*sqrt 3*σ
      let w := (1-z)/2
      let F := contactHeight S w (count x (x i)) (count x (x j)) n
      let D := domain σ z
      let f := value x
      ((∃ p ∈ D, IsMaxOn f D p) ↔ R ≠ S ∨ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) → R = S ∧ IsLUB (f '' D) F ∧
        ∀ p : ℕ → Chart, ∀ b, (∀ k, p k ∈ D) → Tendsto p atTop (𝓝 b) →
          Tendsto (f ∘ p) atTop (𝓝 F) → b = (x i+S*w,S,0,z)) := by
  let k₀ : Fin n := ⟨0,hn⟩
  have hne : (Finset.univ : Finset (Fin n)).Nonempty := ⟨k₀,Finset.mem_univ k₀⟩
  obtain ⟨i,_,hi⟩ := Finset.exists_min_image Finset.univ x hne
  obtain ⟨j,_,hj⟩ := Finset.exists_max_image Finset.univ x hne
  have hx (k : Fin n) : x k ∈ Icc (x i) (x j) := ⟨hi k (Finset.mem_univ k),hj k (Finset.mem_univ k)⟩
  refine ⟨i,j,hx,?_⟩
  intro R S w F D f
  have hS : 0 < S := by dsimp [S]; positivity
  by_cases he : R = S
  · have hF : 0 < F := mul_pos (pow_pos (inv_pos.mpr hS) _) (exp_pos _)
    have hc := comparison hn x hσ hz hF.le
      (fun s _ hs ht ↦ contact_upper x hσ he hs ht) (contact_lower x hσ hz he hx)
    refine ⟨by simpa only [he,ne_eq,not_true_eq_false,false_or] using hc.1,?_⟩
    intro hn'
    obtain ⟨hLub,_,hcluster⟩ := hc.2 hn'
    refine ⟨he,hLub,?_⟩
    intro p b hp hb hval
    obtain ⟨c,rfl⟩ := fixed_skew_boundary hσ hz (hcluster p b hb hp hval).2 hp hb
    have hs := uniform_support x hS ⟨hz.1.le,hz.2.le⟩ (fun k ↦ (hp k).1.1) hb hF hval
    have hjoin : c = x i+S*w := by
      have hl := (hs i).1
      have hh := (hs j).2
      dsimp [R,w] at he ⊢
      nlinarith [he,hl,hh]
    rw [hjoin]
  · have ha : ∃ p ∈ D, IsMaxOn f D p := by
      rcases lt_or_gt_of_ne he with h | h
      · let c := x i+(R-S)/2+S*w
        apply attains_inside hn x hσ hz (c := c)
        intro k
        rcases hx k with ⟨hl,hh⟩
        constructor <;> dsimp [c,R,S,w] at * <;> nlinarith
      · exact attains_outside x hσ hz i j h
    exact ⟨⟨fun _ ↦ Or.inl he,fun _ ↦ ha⟩,fun h ↦ (h ha).elim⟩


end UnivariateML.SG4HeldSdSkew
end
