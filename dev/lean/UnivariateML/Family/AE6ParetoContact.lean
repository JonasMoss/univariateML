module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.AE3GB2
public import UnivariateML.Family.Endpoint3FellerParetoHeldScale
public import UnivariateML.Family.Endpoint3ParetoIV

set_option linter.style.header false

/-! Joint finite maximum comparisons including the unit-power contact.

For each fixed hold the only branch where contact has positive density is
the unit lower-end exponent. In that branch the pointwise comparison
against strict thresholds is available for each upper shape.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.AE6ParetoContact

noncomputable section

variable {n : ℕ}

private def coords (m : ℝ) : (Fin 2 → ℝ) ≃ (ℝ × ℝ) :=
  (finTwoArrowEquiv ℝ).trans
    { toFun := fun p ↦ (p.1, m - p.2)
      invFun := fun p ↦ (p.1, m - p.2)
      left_inv := fun _ ↦ Prod.ext rfl (sub_sub_cancel _ _)
      right_inv := fun _ ↦ Prod.ext rfl (sub_sub_cancel _ _) }

private theorem beta_eq {l u : ℝ} (hl : 0 < l) (hu : 0 < u) :
    Beta.logBeta (l, u) = log (Gamma l) + log (Gamma u) - log (Gamma (l + u)) := by
  unfold Beta.logBeta Beta.normalizer
  dsimp only [Prod.fst, Prod.snd]
  rw [log_div (mul_pos (Gamma_pos_of_pos hl) (Gamma_pos_of_pos hu)).ne'
     (Gamma_pos_of_pos (add_pos hl hu)).ne', log_mul (Gamma_pos_of_pos hl).ne'
     (Gamma_pos_of_pos hu).ne']

private theorem logLik_eq {x : Fin n → ℝ} (w : Fin n → ℕ) (m : ℝ)
    (hmin : ∀ i, m ≤ x i) {c l s : ℝ} (hc : 0 < c) (hl : 0 < l) (hs : 0 < s)
    {v : ℝ × ℝ} (hu : 0 < v.1) (ht : 0 < v.2) :
    AE3WeightedChart.likelihood (AE3GB2.movingKernel c l s)
      (AE3GB2.movingNormalizer c l s) w ((coords m).symm v) x =
      Endpoint2FellerPareto.interiorLogLik (expanded w (fun i ↦ x i - m)) l v.1 c s v.2 := by
  let q := (coords m).symm v
  let f (t : ℝ) := AE3GB2.movingNormalizer c l s q + AE3GB2.movingKernel c l s (q,t)
  rw [AE3WeightedChart.likelihood, ← AE6Counts.sum_expanded w x f]
  unfold Endpoint2FellerPareto.interiorLogLik Endpoint2FellerPareto.logLik
  apply Finset.sum_congr rfl
  intro j _
  let y := expanded w x j
  have hy : m ≤ y := hmin _
  have hq0 : q 0 = v.1 := rfl
  have hq1 : q 1 = m - v.2 := rfl
  have hp : 0 < v.2 + (y - m) := by linarith
  have he : y - (m - v.2) = v.2 + (y - m) := by ring
  have hr : ((v.2 + (y - m)) / s) ^ c =
      exp (-c * log s) * exp (c * log (v.2 + (y - m))) := by
    rw [rpow_def_of_pos (div_pos hp hs), log_div hp.ne' hs.ne', ← exp_add]
    congr 1
    ring
  have hcoef : (c * l + c * v.1) / c = l + v.1 := by
    rw [← mul_add, mul_div_cancel_left₀ _ hc.ne']
  change f y = log c - log s - (log (Gamma l) + log (Gamma v.1) - log (Gamma (l + v.1))) +
    (c * l - 1) * log ((v.2 + (y - m)) / s) -
      (c * l + c * v.1) / c * log (1 + ((v.2 + (y - m)) / s) ^ c)
  simp only [f, AE3GB2.movingKernel, AE3GB2.movingNormalizer, ExpSumSeparation.gb2Kernel,
    hq0, hq1, he, beta_eq hl hu, hcoef, hr, log_div hp.ne' hs.ne']
  ring

private theorem interior_unique {w : Fin n → ℕ} (hw : ∀ i, 0 < w i)
    (hn : 5 ≤ n) {c l s : ℝ} (hc : 0 < c) (hl : 0 < l) (hs : 0 < s) (hreg : 1 < l * c) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun v : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g l v.1 c s v.2
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ ∃ p ∈ D, IsMaxOn L D p := by
  filter_upwards [AE3GB2.fpareto_held_scale_shape2_shape3_ae_unique c l s hn w hw]
    with x h m hmin htop g D L
  have ht (v : ℝ × ℝ) :
      UniqueAE.Winner (AE3WeightedChart.domain (AE3GB2.movingSupport c l s))
        (AE3WeightedChart.likelihood (AE3GB2.movingKernel c l s)
          (AE3GB2.movingNormalizer c l s) w) x ((coords m).symm v) ↔
        v ∈ D ∧ IsMaxOn L D v := by
    apply AE6Counts.winner_equiv (coords m) id strictMono_id _ _ v
    · intro q
      obtain ⟨i, hi⟩ := htop
      change (∀ j, 0 < q.1 ∧ m - q.2 < x j ∧ 0 < c ∧
        0 < l ∧ 0 < s ∧ 1 < l * c) ↔ (0 < q.1 ∧ 0 < q.2)
      constructor
      · intro hh
        exact ⟨(hh i).1, by linarith [(hh i).2.1]⟩
      · intro hh j
        exact ⟨hh.1, by linarith [hmin j, hh.2], hc, hl, hs, hreg⟩
    · intro q hq
      exact logLik_eq w m hmin hc hl hs hq.1 hq.2
  exact AE6Counts.existsUnique_iff_exists fun p q hp hq ↦
    (coords m).symm.injective (h _ _ ((ht p).mpr hp) ((ht q).mpr hq))

private theorem minimum_gaps {w : Fin n → ℕ} (hw : ∀ i, 0 < w i)
    {x : Fin n → ℝ} {m : ℝ} (hmin : ∀ i, m ≤ x i) (hzero : ∃ i, x i = m) :
    let g := expanded w (fun i ↦ x i - m)
    (∀ j, 0 ≤ g j) ∧ (∃ j, g j = 0) ∧ ((∃ j, 0 < g j) ↔ ∃ j, m < x j) :=
  ⟨fun _ ↦ sub_nonneg.mpr (hmin _),
   (AE6Counts.exists_expanded_iff hw _ (· = 0)).mpr
     (by obtain ⟨i, hi⟩ := hzero; exact ⟨i, sub_eq_zero.mpr hi⟩),
   (AE6Counts.exists_expanded_iff hw _ (0 < ·)).trans (by simp only [sub_pos])⟩

private theorem contact_only {g : Fin n → ℝ} (hg : ∀ i, 0 ≤ g i) (hz : ∃ i, g i = 0)
    {c l s : ℝ} (hc : 0 < c) (hs : 0 < s) (hunit : c * l = 1)
    {q : ℝ × ℝ} (hq : q ∈ Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ))
    (hm : IsMaxOn (fun v : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g l v.1 c s v.2)
      (Ioi 0 ×ˢ Ici 0) q) : q.2 = 0 := by
  apply ((Endpoint3FellerPareto.fixed_regular_threshold_uniqueness hg hz
    (K := log c - log s - (log (Gamma l) + log (Gamma q.1) - log (Gamma (l + q.1))))
    (mul_pos hc hq.1) hc hs).1 hunit).2 q.2 hq.2
  intro t ht
  exact hm (show (q.1, t) ∈ Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ) from ⟨hq.1, ht⟩)

private theorem unit_conclusion {g : Fin n → ℝ} (hg : ∀ i, 0 ≤ g i) (hz : ∃ i, g i = 0)
    (hne : ∃ i, 0 < g i) {c l s : ℝ} (hc : 0 < c) (hl : 0 < l) (hs : 0 < s)
    (hunit : c * l = 1) :
    let D := Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ)
    let L := fun v : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g l v.1 c s v.2
    (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → p.2 = 0 := by
  intro D L
  have h (p : ℝ × ℝ) (hp : p ∈ D) (hm : IsMaxOn L D p) := contact_only hg hz hc hs hunit hp hm
  obtain ⟨p, ⟨hp, hm, _⟩, hu⟩ :=
    Endpoint3FellerParetoHeldScale.unit_lower_power_unique hg hz hne hl hc hs hunit
  exact ⟨⟨p, ⟨hp, hm⟩, fun q hq ↦ hu q ⟨hq.1, hq.2, h q hq.1 hq.2⟩⟩, h⟩

/-- With scale, power and lower beta shape held, the domain includes the
minimum contact precisely at unit lower-end exponent. At unit exponent
every other threshold loses, and above it generic uniqueness holds. -/
theorem fpareto (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {c l s : ℝ} (hc : 0 < c) (hl : 0 < l) (hs : 0 < s) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c * l = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g l v.1 c s v.2
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 ≤ c * l ∧ ∃ i, m < x i) ∧
      (c * l = 1 → (∃ i, m < x i) → (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
        ∀ p ∈ D, IsMaxOn L D p → p.2 = 0)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c * l = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g l v.1 c s v.2
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ 1 ≤ c * l ∧ ∃ i, m < x i) := by
  have criterion (x : Fin n → ℝ) (m : ℝ) (hmin : ∀ i, m ≤ x i) (hzero : ∃ i, x i = m) :
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c * l = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g l v.1 c s v.2
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 ≤ c * l ∧ ∃ i, m < x i) ∧
      (c * l = 1 → (∃ i, m < x i) → (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
        ∀ p ∈ D, IsMaxOn L D p → p.2 = 0) := by
    intro g D L
    obtain ⟨hg, hz, hp⟩ := minimum_gaps hw hmin hzero
    refine ⟨(Endpoint3FellerParetoHeldScale.criterion hg hz hl hc hs).trans
      (and_congr_right fun _ ↦ hp), ?_⟩
    intro he hne
    simpa only [D, he, ite_true] using unit_conclusion hg hz (hp.mpr hne) hc hl hs he
  refine ⟨criterion, fun hn ↦ ?_⟩
  rcases lt_trichotomy (c * l) 1 with hlt | he | hgt
  · exact Eventually.of_forall fun x m hm hz ↦
      iff_of_false (fun h ↦ hlt.not_ge ((criterion x m hm hz).1.mp h.exists).1)
        (fun h ↦ hlt.not_ge h.1)
  · exact Eventually.of_forall fun x m hm hz ↦
      ⟨fun h ↦ (criterion x m hm hz).1.mp h.exists,
       fun h ↦ ((criterion x m hm hz).2 he h.2).1⟩
  · filter_upwards [interior_unique hw hn hc hl hs (by rwa [mul_comm])]
      with x h m hm hz g D L
    have hD : D = Ioi 0 ×ˢ Ioi 0 := by simp [D, hgt.ne']
    rw [hD]
    exact (h m hm hz).trans (by simpa only [ite_eq_right hgt.ne'] using (criterion x m hm hz).1)

private theorem pareto_eq {g : Fin n → ℝ} {u c s t : ℝ} (hu : 0 < u) :
    Endpoint2FellerPareto.interiorLogLik g 1 u c s t =
      Endpoint3ParetoIV.thresholdLogLik g u c s t := by
  have hΓ : Gamma (1 + u) = u * Gamma u := by
    simpa only [add_comm] using Gamma_add_one hu.ne'
  unfold Endpoint2FellerPareto.interiorLogLik Endpoint3ParetoIV.thresholdLogLik
  simp only [mul_one, Gamma_one, log_one, zero_add, hΓ,
    log_mul hu.ne' (Gamma_pos_of_pos hu).ne']
  congr 1
  ring

private theorem pareto_max_equiv {g : Fin n → ℝ} {c s : ℝ}
    {D : Set (ℝ × ℝ)} (hD : ∀ v ∈ D, 0 < v.1) {p : ℝ × ℝ} (hp : p ∈ D) :
    IsMaxOn (fun v ↦ Endpoint2FellerPareto.interiorLogLik g 1 v.1 c s v.2) D p ↔
      IsMaxOn (fun v ↦ Endpoint3ParetoIV.thresholdLogLik g v.1 c s v.2) D p := by
  simp only [isMaxOn_iff]
  constructor <;> intro h v hv
  · simpa only [pareto_eq (hD v hv), pareto_eq (hD p hp)] using h v hv
  · rw [pareto_eq (hD v hv), pareto_eq (hD p hp)]
    exact h v hv

/-- Pareto IV with scale and power held includes closed minimum contact at
unit power. The unit contact dominates strict thresholds pointwise, while
the strict-power branch is unique almost everywhere from five free levels. -/
theorem pareto4 (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {c s : ℝ} (hc : 0 < c) (hs : 0 < s) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint3ParetoIV.thresholdLogLik g v.1 c s v.2
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 ≤ c ∧ ∃ i, m < x i) ∧
      (c = 1 → (∃ i, m < x i) → (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
        ∀ p ∈ D, IsMaxOn L D p → p.2 = 0)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint3ParetoIV.thresholdLogLik g v.1 c s v.2
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ 1 ≤ c ∧ ∃ i, m < x i) := by
  obtain ⟨hc', hu⟩ := fpareto w hw hc (l := 1) one_pos hs
  simp only [mul_one] at hc' hu
  have he (g : Fin (Fintype.card (Σ i, Fin (w i))) → ℝ) :
      let D := Ioi (0 : ℝ) ×ˢ (if c = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun p : ℝ × ℝ ↦ Endpoint3ParetoIV.thresholdLogLik g p.1 c s p.2
      let K := fun p : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g 1 p.1 c s p.2
      ∀ p, (p ∈ D ∧ IsMaxOn K D p) ↔ (p ∈ D ∧ IsMaxOn L D p) := by
    intro D L K p
    exact and_congr_right fun hp ↦ pareto_max_equiv (D := D) (fun _ hq ↦ hq.1) hp
  constructor
  · intro x m hm hz g D L
    obtain ⟨h, ht⟩ := hc' x m hm hz
    refine ⟨(exists_congr (he g)).symm.trans h, fun h₁ h₂ ↦ ?_⟩
    obtain ⟨hp, hq⟩ := ht h₁ h₂
    exact ⟨(existsUnique_congr (he g)).mp hp,
      fun p hD hL ↦ hq p hD ((he g p).mpr ⟨hD, hL⟩).2⟩
  intro hn
  filter_upwards [hu hn] with x hx m hm hz g D L
  exact (existsUnique_congr (he g)).symm.trans (hx m hm hz)

end

end UnivariateML.AE6ParetoContact

end
