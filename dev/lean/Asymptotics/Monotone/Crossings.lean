module

public import Asymptotics.Threshold.Joint
import Mathlib.Topology.Algebra.Module.Cardinality

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Monotone

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A feasible upper set with a strictly decreasing score and a zero at b.
Infeasibility on the left acts as a positive infinite score. -/
theorem root_tail {T F : Set ℝ} {score : ℝ → ℝ} {b a : ℝ}
    (hupper : ∀ x ∈ F, ∀ y ∈ T, x ≤ y → y ∈ F)
    (hanti : StrictAntiOn score F) (hb : b ∈ F) (hz : score b = 0)
    (ha : a ∈ T) :
    a < b ↔ a ∉ F ∨ 0 < score a := by
  by_cases hf : a ∈ F
  · simp only [hf, not_true_eq_false, false_or]
    constructor
    · intro h
      simpa [hz] using hanti hf hb h
    · intro h
      by_contra! hn
      rcases hn.eq_or_lt with he | he
      · subst a
        linarith
      · have := hanti hb hf he
        linarith
  · have h : a < b := lt_of_not_ge (fun h ↦ hf (hupper b hb a ha h))
    simp [hf,h]

/-- A dense set of thresholds suffices, including the complement of any
countable exceptional set. No atomlessness assumption on the limit. -/
theorem distribution_of_dense_tails {Q : Measure ℝ} [IsProbabilityMeasure Q]
    {Y : ℕ → Ω → ℝ} (hY : ∀ n, AEMeasurable (Y n) P)
    (D : Set ℝ) (hD : Dense D)
    (h : ∀ t ∈ D, Tendsto (fun n ↦ P.real (Y n ⁻¹' Ioi t)) atTop (𝓝 (Q.real (Ioi t)))) :
    TendstoInDistribution Y atTop id (fun _ ↦ P) Q := by
  refine ⟨hY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure ℝ := ⟨P.map (Y n), inferInstance⟩
  let q : ProbabilityMeasure ℝ := ⟨Q, inferInstance⟩
  have hq : (⟨Q.map id, inferInstance⟩ : ProbabilityMeasure ℝ) = q := Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  have htail (t : ℝ) (ht : t ∈ D) :
      Tendsto (fun n ↦ (μ n : Measure ℝ).real (Ioi t)) atTop (𝓝 (Q.real (Ioi t))) := by
    convert h t ht using 1
    ext n
    exact congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable (hY n) measurableSet_Ioi)
  have hm (M : Measure ℝ) [IsProbabilityMeasure M] {a b : ℝ} (hab : a < b) :
      M.real (Ioc a b) = (M : Measure ℝ).real (Ioi a) - (M : Measure ℝ).real (Ioi b) := by
    rw [← Ioi_sdiff_Ioi, measureReal_sdiff (Ioi_subset_Ioi hab.le) measurableSet_Ioi]
  apply (isPiSystem_Ioc (fun a : D ↦ (a : ℝ)) (fun a : D ↦ (a : ℝ))).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨a, b, _, rfl⟩
    exact measurableSet_Ioc
  · intro u hu x hx
    obtain ⟨⟨a, b⟩, hab, hsub⟩ := (nhds_basis_Ioo x).mem_iff.mp (hu.mem_nhds hx)
    obtain ⟨c, ⟨hac, hcx⟩, hc⟩ := hD.inter_open_nonempty _ isOpen_Ioo (nonempty_Ioo.mpr hab.1)
    obtain ⟨d, ⟨hxd, hdb⟩, hd⟩ := hD.inter_open_nonempty _ isOpen_Ioo (nonempty_Ioo.mpr hab.2)
    exact ⟨Ioc c d, ⟨⟨c,hc⟩, ⟨d,hd⟩, hcx.trans hxd, rfl⟩,
      mem_of_superset (Ioo_mem_nhds hcx hxd) Ioo_subset_Ioc_self,
      fun y hy ↦ hsub ⟨hac.trans hy.1, hy.2.trans_lt hdb⟩⟩
  · rintro _ ⟨a, b, hab, rfl⟩
    change a < b at hab
    change Tendsto (fun n ↦ μ n (Ioc a b)) atTop (𝓝 (q (Ioc a b)))
    have ht := (htail a a.property).sub (htail b b.property)
    change Tendsto (fun n ↦ (μ n : Measure ℝ).real (Ioi a) -
      (μ n : Measure ℝ).real (Ioi b)) atTop (𝓝 (Q.real (Ioi a) - Q.real (Ioi b))) at ht
    have he (M : ProbabilityMeasure ℝ) :
        ((M : Measure ℝ).real (Ioi a) - (M : Measure ℝ).real (Ioi b)).toNNReal = M (Ioc a b) := by
      rw [← hm (M : Measure ℝ) hab, ProbabilityMeasure.toNNReal_measureReal_eq_coeFn]
    have ht' := (continuous_real_toNNReal.continuousAt.tendsto.comp ht).congr (fun n ↦ he (μ n))
    change Tendsto (fun n ↦ μ n (Ioc a b)) atTop (𝓝
      (((q : Measure ℝ).real (Ioi a) - (q : Measure ℝ).real (Ioi b)).toNNReal)) at ht'
    rwa [he q] at ht'


/-- The events need agree with the estimator tails only almost surely,
eventually at each test threshold. -/
theorem limit_of_crossings {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → ℝ) (t : ℝ) (r : ℕ → ℝ)
    (hu : ∀ n, AEMeasurable (u n) P)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (E : ℕ → ℝ → Set Ω) (D : Set ℝ) (hD : Dense D)
    (he : ∀ v ∈ D, ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      (w ∈ E n v ↔ t + v / r n < u n w))
    (hc : ∀ v ∈ D, Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 (Q.real (Ioi v)))) :
    TendstoInDistribution (fun n w ↦ r n * (u n w - t))
      atTop id (fun _ ↦ P) Q := by
  apply distribution_of_dense_tails (fun n ↦ (hu n).sub_const t |>.const_mul _) D hD
  intro v hv
  refine (hc v hv).congr' ?_
  filter_upwards [hr,he v hv] with n hn h
  apply congrArg ENNReal.toReal
  apply measure_congr
  filter_upwards [h] with w hw
  change w ∈ E n v ↔ v < r n * (u n w - t)
  rw [hw, ← div_lt_iff₀' hn]
  constructor <;> intro hh <;> linarith



/-- Two events that differ only on a vanishing-probability bad event
have the same probability limit. No measurability of the bad event is
needed for this outer-measure estimate. -/
theorem event_limit_of_agree_off (A B bad : ℕ → Set Ω) (q : ℝ)
    (hA : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 q))
    (hbad : Tendsto (fun n ↦ P.real (bad n)) atTop (𝓝 0))
    (he : ∀ᶠ n in atTop, ∀ w ∉ bad n, w ∈ A n ↔ w ∈ B n) :
    Tendsto (fun n ↦ P.real (B n)) atTop (𝓝 q) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa using hA.sub hbad) (by simpa using hA.add hbad)
  · filter_upwards [he] with n hn
    have hsub : A n ⊆ B n ∪ bad n := by
      intro w hw
      by_cases hb : w ∈ bad n
      · exact Or.inr hb
      · exact Or.inl ((hn w hb).mp hw)
    have h := (measureReal_mono (μ := P) hsub).trans (measureReal_union_le _ _)
    linarith
  · filter_upwards [he] with n hn
    have hsub : B n ⊆ A n ∪ bad n := by
      intro w hw
      by_cases hb : w ∈ bad n
      · exact Or.inr hb
      · exact Or.inl ((hn w hb).mpr hw)
    exact (measureReal_mono hsub).trans (measureReal_union_le _ _)

/-- Direct estimating-equation theorem: the criterion's maximizing root
may fail on a vanishing-probability event. An interior truth and diverging
rate ensure every fixed local test point eventually lies in the domain. -/
theorem limit_of_roots {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → ℝ) (t : ℝ) (T : Set ℝ) (ht : T ∈ 𝓝 t)
    (r : ℕ → ℝ) (hr : Tendsto r atTop atTop)
    (hu : ∀ n, AEMeasurable (u n) P)
    (score : ℕ → Ω → ℝ → ℝ) (F : ℕ → Ω → Set ℝ)
    (bad : ℕ → Set Ω)
    (hbad : Tendsto (fun n ↦ P.real (bad n)) atTop (𝓝 0))
    (hroot : ∀ᶠ n in atTop, ∀ w ∉ bad n, u n w ∈ F n w ∧
      score n w (u n w) = 0 ∧ StrictAntiOn (score n w) (F n w) ∧
      (∀ x ∈ F n w, ∀ y ∈ T, x ≤ y → y ∈ F n w))
    (D : Set ℝ) (hD : Dense D)
    (hc : ∀ v ∈ D, Tendsto (fun n ↦ P.real {w |
      t+v/r n ∉ F n w ∨ 0 < score n w (t+v/r n)}) atTop (𝓝 (Q.real (Ioi v)))) :
    TendstoInDistribution (fun n w ↦ r n * (u n w-t))
      atTop id (fun _ ↦ P) Q := by
  apply distribution_of_dense_tails (fun n ↦ (hu n).sub_const t |>.const_mul _) D hD
  intro v hv
  apply event_limit_of_agree_off _ _ bad _ (hc v hv) hbad
  have hloc : Tendsto (fun n ↦ t+v/r n) atTop (𝓝 t) := by
    simpa using (tendsto_const_nhds (x := t)).add ((tendsto_const_nhds (x := v)).div_atTop hr)
  filter_upwards [hroot, hloc.eventually ht, hr.eventually (eventually_gt_atTop 0)] with n hn hT hrn
  intro w hw
  obtain ⟨hb,hz,ha,hupper⟩ := hn w hw
  change (t+v/r n ∉ F n w ∨ 0 < score n w (t+v/r n)) ↔ v < r n * (u n w-t)
  rw [← root_tail hupper ha hb hz hT, ← div_lt_iff₀' hrn]
  constructor <;> intro hh <;> linarith

private theorem ioc_inside (D : Set ℝ) (hD : Dense D) {u : Set ℝ} {x : ℝ} (hx : u ∈ 𝓝 x) :
    ∃ a b : D, (a : ℝ) < b ∧ Ioc (a : ℝ) b ∈ 𝓝 x ∧ Ioc (a : ℝ) b ⊆ u := by
  obtain ⟨⟨a, b⟩, hab, hsub⟩ := (nhds_basis_Ioo x).mem_iff.mp hx
  obtain ⟨c, ⟨hac,hcx⟩,hc⟩ := hD.inter_open_nonempty _ isOpen_Ioo (nonempty_Ioo.mpr hab.1)
  obtain ⟨d, ⟨hxd,hdb⟩,hd⟩ := hD.inter_open_nonempty _ isOpen_Ioo (nonempty_Ioo.mpr hab.2)
  exact ⟨⟨c,hc⟩, ⟨d,hd⟩, hcx.trans hxd,
    mem_of_superset (Ioo_mem_nhds hcx hxd) Ioo_subset_Ioc_self,
    fun y hy ↦ hsub ⟨hac.trans hy.1, hy.2.trans_lt hdb⟩⟩

private theorem rectangle_mass (M : Measure (ℝ × ℝ)) [IsProbabilityMeasure M]
    {a b c d : ℝ} (hab : a < b) (hcd : c < d) :
    M.real (Ioc (a : ℝ) b ×ˢ Ioc (c : ℝ) d) =
      M.real (Ioi a ×ˢ Ioi c) - M.real (Ioi a ×ˢ Ioi d) -
        (M.real (Ioi b ×ˢ Ioi c) - M.real (Ioi b ×ˢ Ioi d)) := by
  have h₁ (s : Set ℝ) (hs : MeasurableSet s) :
      M.real (s ×ˢ Ioc c d) = M.real (s ×ˢ Ioi c) - M.real (s ×ˢ Ioi d) := by
    have he : s ×ˢ Ioi c \ (s ×ˢ Ioi d) = s ×ˢ Ioc c d := by
      rw [prod_sdiff_prod, sdiff_self, empty_prod, union_empty, Ioi_sdiff_Ioi]
    rw [← he, measureReal_sdiff (prod_mono_right (Ioi_subset_Ioi hcd.le))
      (hs.prod measurableSet_Ioi)]
  have he : Ioi a ×ˢ Ioc c d \ (Ioi b ×ˢ Ioc c d) = Ioc (a : ℝ) b ×ˢ Ioc (c : ℝ) d := by
    rw [prod_sdiff_prod, sdiff_self, prod_empty, empty_union, Ioi_sdiff_Ioi]
  rw [← he, measureReal_sdiff (prod_mono_left (Ioi_subset_Ioi hab.le))
    (measurableSet_Ioi.prod measurableSet_Ioc), h₁ _ measurableSet_Ioi, h₁ _ measurableSet_Ioi]

/-- Convergence of upper-right quadrant probabilities on dense threshold sets implies joint weak convergence. -/
theorem distribution_of_dense_joint_tails {Q : Measure (ℝ × ℝ)} [IsProbabilityMeasure Q]
    {Y : ℕ → Ω → ℝ × ℝ} (hY : ∀ n, AEMeasurable (Y n) P)
    (D C : Set ℝ) (hD : Dense D) (hC : Dense C)
    (h : ∀ s ∈ D, ∀ t ∈ C, Tendsto (fun n ↦ P.real (Y n ⁻¹' (Ioi s ×ˢ Ioi t))) atTop
      (𝓝 (Q.real (Ioi s ×ˢ Ioi t)))) :
    TendstoInDistribution Y atTop id (fun _ ↦ P) Q := by
  refine ⟨hY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure (ℝ × ℝ) := ⟨P.map (Y n), inferInstance⟩
  let q : ProbabilityMeasure (ℝ × ℝ) := ⟨Q, inferInstance⟩
  have hq : (⟨Q.map id, inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) = q :=
    Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  have htail (s : D) (t : C) :
      Tendsto (fun n ↦ (μ n : Measure (ℝ × ℝ)).real (Ioi (s : ℝ) ×ˢ Ioi (t : ℝ))) atTop
        (𝓝 (Q.real (Ioi (s : ℝ) ×ˢ Ioi (t : ℝ)))) := by
    apply (h s s.property t t.property).congr
    intro n
    exact (congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable (hY n)
      (measurableSet_Ioi.prod measurableSet_Ioi))).symm
  apply ((isPiSystem_Ioc (fun a : D ↦ (a : ℝ)) (fun a : D ↦ (a : ℝ))).prod
    (isPiSystem_Ioc (fun a : C ↦ (a : ℝ)) (fun a : C ↦ (a : ℝ)))).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_, ⟨a, b, _, rfl⟩, _, ⟨c, d, _, rfl⟩, rfl⟩
    exact measurableSet_Ioc.prod measurableSet_Ioc
  · intro u hu x hx
    obtain ⟨v, hv, w, hw, hsub⟩ := mem_nhds_prod_iff.mp (hu.mem_nhds hx)
    obtain ⟨a, b, hab, h₁, h₂⟩ := ioc_inside D hD hv
    obtain ⟨c, d, hcd, h₃, h₄⟩ := ioc_inside C hC hw
    exact ⟨Ioc (a : ℝ) b ×ˢ Ioc (c : ℝ) d, ⟨_, ⟨a, b, hab, rfl⟩, _, ⟨c, d, hcd, rfl⟩, rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_, h₁, _, h₃, subset_rfl⟩, (prod_mono h₂ h₄).trans hsub⟩
  · rintro _ ⟨_, ⟨a, b, hab, rfl⟩, _, ⟨c, d, hcd, rfl⟩, rfl⟩
    have ht := ((htail a c).sub (htail a d)).sub ((htail b c).sub (htail b d))
    have he (M : ProbabilityMeasure (ℝ × ℝ)) :=
      rectangle_mass (M : Measure (ℝ × ℝ)) hab hcd
    have ht' : Tendsto (fun n ↦ (μ n : Measure (ℝ × ℝ)).real (Ioc (a : ℝ) b ×ˢ Ioc (c : ℝ) d)) atTop
        (𝓝 (Q.real (Ioc (a : ℝ) b ×ˢ Ioc (c : ℝ) d))) := by
      rw [rectangle_mass Q hab hcd]
      exact ht.congr fun n ↦ (he (μ n)).symm
    change Tendsto (fun n ↦ (μ n : Measure (ℝ × ℝ)).real (Ioc (a : ℝ) b ×ˢ Ioc (c : ℝ) d)) atTop
      (𝓝 ((q : Measure (ℝ × ℝ)).real (Ioc (a : ℝ) b ×ˢ Ioc (c : ℝ) d))) at ht'
    have hc := continuous_real_toNNReal.continuousAt.tendsto.comp ht'
    simpa only [Function.comp_def, ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using hc

/-- Joint transfer for upper-right quadrants, without an independence hypothesis. -/
theorem joint_limit_of_crossings {Q : Measure (ℝ × ℝ)} [IsProbabilityMeasure Q]
    (u z : ℕ → Ω → ℝ) (t : ℝ) (r : ℕ → ℝ)
    (hu : ∀ n, AEMeasurable (u n) P) (hz : ∀ n, AEMeasurable (z n) P)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (E : ℕ → ℝ → Set Ω) (D C : Set ℝ) (hD : Dense D) (hC : Dense C)
    (he : ∀ v ∈ D, ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      (w ∈ E n v ↔ t + v / r n < u n w))
    (hc : ∀ v ∈ D, ∀ a ∈ C, Tendsto (fun n ↦ P.real (E n v ∩ {w | a < z n w}))
      atTop (𝓝 (Q.real (Ioi v ×ˢ Ioi a)))) :
    TendstoInDistribution (fun n w ↦ (r n * (u n w - t), z n w))
      atTop id (fun _ ↦ P) Q := by
  apply distribution_of_dense_joint_tails
    (fun n ↦ ((hu n).sub_const t |>.const_mul _).prodMk (hz n)) D C hD hC
  intro v hv a ha
  refine (hc v hv a ha).congr' ?_
  filter_upwards [hr, he v hv] with n hn h
  apply congrArg ENNReal.toReal
  apply measure_congr
  filter_upwards [h] with w hw
  change (w ∈ E n v ∧ a < z n w) ↔ (v < r n * (u n w - t) ∧ a < z n w)
  rw [hw, ← div_lt_iff₀' hn]
  constructor <;> intro hh <;> exact ⟨by linarith [hh.1],hh.2⟩

omit [IsProbabilityMeasure P] in
/-- Sign brackets yield consistency even if the root characterization
only holds with probability tending to one. -/
theorem consistent_of_signs (u : ℕ → Ω → ℝ) (t : ℝ) (T : Set ℝ)
    (score : ℕ → Ω → ℝ → ℝ) (F : ℕ → Ω → Set ℝ)
    (h : ∀ ε > 0, ∃ l r : ℝ, l ∈ T ∧ r ∈ T ∧ t-ε < l ∧ l < t ∧ t < r ∧ r < t+ε ∧
      Tendsto (fun n ↦ P {w | ¬ (l ∉ F n w ∨ 0 < score n w l) ∨
        ¬ (r ∈ F n w ∧ score n w r < 0)}) atTop (𝓝 0))
    (hroot : Tendsto (fun n ↦ P {w | ¬ (u n w ∈ F n w ∧
      score n w (u n w) = 0 ∧ AntitoneOn (score n w) (F n w) ∧
      (∀ x ∈ F n w, ∀ y ∈ T, x ≤ y → y ∈ F n w))}) atTop (𝓝 0)) :
    Consistent P u t := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  obtain ⟨l,r,hlT,hrT,hl,hlt,htr,hr,hs⟩ := h ε hε
  have ht := hroot.add hs
  simp only [add_zero] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := {w | ¬ (u n w ∈ F n w ∧
      score n w (u n w) = 0 ∧ AntitoneOn (score n w) (F n w) ∧
      (∀ x ∈ F n w, ∀ y ∈ T, x ≤ y → y ∈ F n w))} ∪
      {w | ¬ (l ∉ F n w ∨ 0 < score n w l) ∨
        ¬ (r ∈ F n w ∧ score n w r < 0)}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hb
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at hb
  obtain ⟨⟨hu,hz,ha,hup⟩,hleft,hright⟩ := hb
  have hlow : l < u n w := by
    by_contra! hle
    have hlf := hup _ hu _ hlT hle
    have hpos : 0 < score n w l := by tauto
    have hle' := ha hu hlf hle
    linarith
  have hupp : u n w < r := by
    by_contra! hge
    have hh := ha hright.1 hu hge
    linarith [hright.2]
  change ε ≤ ‖u n w-t‖ at hw
  rw [Real.norm_eq_abs] at hw
  exact (not_lt_of_ge hw) (abs_lt.mpr ⟨by linarith,by linarith⟩)

/-- Countable exceptional thresholds may be omitted. -/
theorem limit_of_crossings_countable {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → ℝ) (t : ℝ) (r : ℕ → ℝ)
    (hu : ∀ n, AEMeasurable (u n) P)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (E : ℕ → ℝ → Set Ω) (N : Set ℝ) (hN : N.Countable)
    (he : ∀ v ∉ N, ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      (w ∈ E n v ↔ t + v / r n < u n w))
    (hc : ∀ v ∉ N, Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 (Q.real (Ioi v)))) :
    TendstoInDistribution (fun n w ↦ r n * (u n w - t))
      atTop id (fun _ ↦ P) Q :=
  limit_of_crossings u t r hu hr E Nᶜ (hN.dense_compl (𝕜 := ℝ)) he hc



/-- A normalized score with a Gaussian expansion produces the desired
crossings if the probability of infeasible test points tends to zero. -/
theorem gaussian_crossing (score Z R : ℕ → Ω → ℝ) (v κ : ℝ) (_hκ : 0 < κ)
    (τ : ℝ≥0) (hnull : (gaussianReal 0 τ) {κ*v} = 0) (F : ℕ → Set Ω)
    (hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) (gaussianReal 0 τ))
    (hR : TendstoInMeasure P R atTop (fun _ ↦ 0))
    (hm : ∀ n, AEMeasurable (R n) P)
    (hexp : ∀ n w, score n w = Z n w - κ*v + R n w)
    (hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P.real (F n ∪ {w | 0 < score n w})) atTop
      (𝓝 ((gaussianReal 0 τ).real (Ioi (κ*v)))) := by
  have hsum : TendstoInDistribution (fun n w ↦ Z n w + R n w) atTop id (fun _ ↦ P) (gaussianReal 0 τ) := by
    have h := hZ.continuous_comp_prodMk_of_tendstoInMeasure_const (g := fun p : ℝ × ℝ ↦ p.1 + p.2) (by fun_prop) hR hm
    exact h.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun w ↦ by simp)
  have hb : (gaussianReal 0 τ).map id (frontier (Ioi (κ*v))) = 0 := by
    rw [Measure.map_id, frontier_Ioi, hnull]
  have hh := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hsum.tendsto hb
  have ht := (ENNReal.tendsto_toReal (measure_ne_top ((gaussianReal 0 τ).map id) (Ioi (κ*v)))).comp hh
  rw [Measure.map_id] at ht
  have he : Tendsto (fun n ↦ P.real {w | 0 < score n w}) atTop
      (𝓝 ((gaussianReal 0 τ).real (Ioi (κ*v)))) := by
    refine ht.congr fun n ↦ ?_
    change ((P.map (fun w ↦ Z n w + R n w)) (Ioi (κ*v))).toReal = P.real {w | 0 < score n w}
    rw [Measure.map_apply_of_aemeasurable (hsum.forall_aemeasurable n) measurableSet_Ioi]
    apply congrArg ENNReal.toReal
    apply congrArg (fun S : Set Ω ↦ P S)
    ext w
    change κ*v < Z n w + R n w ↔ 0 < score n w
    rw [hexp]
    constructor <;> intro h <;> linarith
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' he (by simpa only [add_zero] using he.add hF)
  · exact Eventually.of_forall fun n ↦ measureReal_mono (subset_union_right)
  · exact Eventually.of_forall fun n ↦ by
      rw [union_comm]
      exact measureReal_union_le _ _



/-- Gaussian specialization of the crossing transfer, with a separate
remainder at each fixed local shift. -/
theorem gaussian_limit (u Z : ℕ → Ω → ℝ) (t κ : ℝ) (hκ : 0 < κ)
    (r : ℕ → ℝ) (hu : ∀ n, AEMeasurable (u n) P)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (τ : ℝ≥0)
    (score R : ℝ → ℕ → Ω → ℝ) (F : ℝ → ℕ → Set Ω)
    (hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) (gaussianReal 0 τ))
    (hR : ∀ v, TendstoInMeasure P (R v) atTop (fun _ ↦ 0))
    (hm : ∀ v n, AEMeasurable (R v n) P)
    (hexp : ∀ v n w, score v n w = Z n w - κ*v + R v n w)
    (hF : ∀ v, Tendsto (fun n ↦ P.real (F v n)) atTop (𝓝 0))
    (he : ∀ v, ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      (w ∈ F v n ∪ {w | 0 < score v n w} ↔ t + v/r n < u n w)) :
    TendstoInDistribution (fun n w ↦ r n * (u n w - t)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (τ / ⟨κ^2, sq_nonneg κ⟩)) := by
  apply limit_of_crossings u t r hu hr (fun n v ↦ F v n ∪ {w | 0 < score v n w})
    ({0} : Set ℝ)ᶜ (dense_compl_singleton 0) (fun v _ ↦ he v)
  intro v hv
  have hnull : (gaussianReal 0 τ) {κ*v} = 0 := by
    by_cases hτ : τ = 0
    · rw [hτ, gaussianReal_zero_var, Measure.dirac_apply]
      have hv0 : v ≠ 0 := hv
      have hne : (0 : ℝ) ∉ ({κ*v} : Set ℝ) := by
        simp [eq_comm, mul_ne_zero hκ.ne' hv0]
      exact indicator_of_notMem hne _
    · let := nullSingletonClass_gaussianReal (μ := 0) hτ
      exact measure_singleton _
  have h := gaussian_crossing (score v) Z (R v) v κ hκ τ hnull (F v) hZ (hR v) (hm v)
    (hexp v) (hF v)
  have eq : (gaussianReal 0 (τ / ⟨κ^2,sq_nonneg κ⟩)).real (Ioi v) =
      (gaussianReal 0 τ).real (Ioi (κ*v)) := by
    rw [← show (gaussianReal 0 τ).map (fun x ↦ x/κ) =
        gaussianReal 0 (τ / ⟨κ^2,sq_nonneg κ⟩) from by
          rw [gaussianReal_map_div_const, zero_div]; congr 2, measureReal_def,
      Measure.map_apply (by fun_prop) measurableSet_Ioi, measureReal_def]
    apply congrArg ENNReal.toReal
    apply congrArg (fun S : Set ℝ ↦ gaussianReal 0 τ S)
    ext x
    change v < x/κ ↔ κ*v < x
    rw [lt_div_iff₀ hκ, mul_comm]
  rw [eq]
  exact h

end Asymptotics.Monotone

end
