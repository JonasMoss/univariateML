module

public import Asymptotics.Families.FKMLUniformPoleBounds
public import Asymptotics.Families.FKMLUniformPoleSpacing
public import Asymptotics.Families.FKMLUniformFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Refined clearances for free FKML fits

At any untied maximum the spatial pole at the extreme supplies almost all
the score needed to offset the width penalty. The other observations
contribute at most a constant times the normalized reciprocal gap sum.

## Deviations
The pathwise statement assumes convergence of the scaled score and sample
spacings. It requires neither uniqueness nor an interior opposite endpoint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Pole

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m S : ℝ}
  (y : IIDSample P (Strong.law (param m S))) {n : ℕ} {w : Ω} {f : Bool → Bool}
  {j : Bool} {q : Chart}

def slack (j : Bool) (n : ℕ) (w : Ω) (q : Chart) :=
  reach j q - Uniform.radius y q.1.1 j n w

theorem distance_eq (j : Bool) (n : ℕ) (w : Ω) (q : Chart) (x : ℝ) :
    distance j q x = slack y j n w q + (orient j m x - -Uniform.radius y m j n w) := by
  cases j <;> simp [distance, slack, orient, Uniform.radius] <;> ring

private theorem decompose (hn : 0 < n) (hq : q ∈ freeDomain f)
    (ha : shape j q ∈ upper) (hb : shape (!j) q ∈ upper)
    (hp : Positive y n w q) (ht : 0 < slack y j n w q)
    (hu : Function.Injective (fun k ↦ y.obs k w))
    (hm : IsMaxOn (extendedTotal y logE n w) (freeDomain f) q) :
    ∃ p ∈ Ioc (0 : ℝ) 1, slack y j n w q = q.1.2 * gap (shape j q) (shape (!j) q) p ∧
      (n : ℝ) - (1 - shape j q) * 16 * q.1.2 * sums y j n w ≤ force (shape j q) (shape (!j) q) p ∧
      force (shape j q) (shape (!j) q) p ≤ n + n * ((1 - shape (!j) q) * 4) := by
  let a := shape j q
  let b := shape (!j) q
  let r := -Uniform.radius y m j n w
  let X := fun k : Fin n ↦ orient j m (y.obs k w)
  obtain ⟨hl, k, hk⟩ := radius_spec y j m hn w
  have hw (i : Fin n) : r ≤ X i := by unfold r X; linarith [hl i]
  have hk' : X k = r := by unfold r X; linarith
  have hd (i : Fin n) : 0 < distance j q (y.obs i w) := by
    rw [distance_eq y j n w]
    exact add_pos_of_pos_of_nonneg ht (sub_nonneg.mpr (hw i))
  obtain ⟨p, hP, hE⟩ := balance y hq (half_pos ha) (half_pos hb) hp hd hm
  have hs := hq.1.1
  have hA : 0 ≤ 1 - a := sub_nonneg.mpr ha.2
  have hB : 0 ≤ 1 - b := sub_nonneg.mpr hb.2
  have heg (i : Fin n) : q.1.2 * gap a b (p i) = slack y j n w q + (X i - r) :=
    (hP i).2.symm.trans (distance_eq y j n w q _)
  have hgap (i : Fin n) : 0 < gap a b (p i) := gap_pos ha hb (hP i).1
  have hbounds (i : Fin n) := coefficients ha hb (hP i).1
  let F := fun i ↦ force a b (p i)
  let O := fun i ↦ (1 - b) * opp a b (p i)
  let C := (1 - a) * 16 * q.1.2
  have hO (i) : 0 ≤ O i := mul_nonneg hB (hbounds i).2.1
  have hF (i) : 0 ≤ F i := div_nonneg (mul_nonneg hA (hbounds i).1.1) (hgap i).le
  have hF' (i) : F i ≤ (if i = k then F k else 0) + C * reciprocal r (X i) := by
    by_cases he : i = k
    · subst i
      rw [ite_eq_left rfl]
      exact le_add_of_nonneg_right (mul_nonneg (by unfold C; positivity) (reciprocal_nn _ _))
    have hh : r < X i := (hw i).lt_of_ne (by
      intro h
      have heq := h.symm.trans hk'.symm
      apply he
      apply Fin.ext
      apply hu
      cases j <;> simpa [X, orient] using heq)
    rw [ite_eq_right he, zero_add, reciprocal, ite_eq_left hh, ← div_eq_mul_inv]
    unfold F force C
    rw [div_le_div_iff₀ (hgap i) (sub_pos.mpr hh)]
    have h := mul_le_mul_of_nonneg_left (hbounds i).1.2 hA
    rw [mul_assoc ((1 - a) * 16), heg]
    exact (mul_le_mul_of_nonneg_right h (sub_pos.mpr hh).le).trans
      (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left ht.le) (by positivity))
  have he : ∑ i, F i - ∑ i, O i = n := by
    rw [← Finset.sum_sub_distrib]
    exact (Finset.sum_congr rfl fun i _ ↦ (split_pole a b (p i) (hgap i).ne').symm).trans hE
  have hi := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hF' i)
  rw [Finset.sum_add_distrib, ← Finset.mul_sum] at hi
  simp only [Finset.sum_ite_eq', Finset.mem_univ, ite_true] at hi
  have ho := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦
    mul_le_mul_of_nonneg_left (hbounds i).2.2 hB
  change ∑ i, O i ≤ ∑ _i : Fin n, (1 - b) * 4 at ho
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at ho
  refine ⟨p k, (hP k).1, ?_, ?_, ?_⟩
  · simpa only [hk', sub_self, add_zero] using (heg k).symm
  · change (n : ℝ) - C * (∑ i, reciprocal r (X i)) ≤ F k
    linarith [Finset.sum_nonneg (s := Finset.univ) (fun i _ ↦ hO i)]
  change F k ≤ n + n * ((1 - b) * 4)
  linarith [Finset.single_le_sum (f := F) (fun i _ ↦ hF i) (Finset.mem_univ k)]

private theorem active {N : ℕ → ℕ} {Q : ℕ → Chart} {v : ℝ}
    (hn : Tendsto N atTop atTop) (hu : Function.Injective (fun k ↦ y.obs k w))
    (hA : Tendsto (fun i ↦ shape j (Q i)) atTop (𝓝 1))
    (hB : Tendsto (fun i ↦ shape (!j) (Q i)) atTop (𝓝 1))
    (hs : Tendsto (fun i ↦ (Q i).1.2) atTop (𝓝 S))
    (hv : Tendsto (fun i ↦ √(N i : ℝ) * (1 - shape j (Q i))) atTop (𝓝 v))
    (hr : Tendsto (fun i ↦ sums y j (N i) w / ((N i : ℝ) * √(N i : ℝ))) atTop (𝓝 0))
    (hf : ∀ᶠ i in atTop, Q i ∈ freeDomain f ∧ shape j (Q i) ∈ upper ∧
      shape (!j) (Q i) ∈ upper ∧ Positive y (N i) w (Q i) ∧
      IsMaxOn (extendedTotal y logE (N i) w) (freeDomain f) (Q i))
    (hd : ∀ᶠ i in atTop, 0 < slack y j (N i) w (Q i)) :
    Tendsto (fun i ↦ √(N i : ℝ) * (N i : ℝ) * slack y j (N i) w (Q i)) atTop (𝓝 (S * v)) := by
  let A := fun i ↦ shape j (Q i)
  let B := fun i ↦ shape (!j) (Q i)
  have h := (hf.and (hd.and (hn.eventually (eventually_gt_atTop 0)))).mono
    fun i hi ↦ decompose y hi.2.2 hi.1.1 hi.1.2.1 hi.1.2.2.1 hi.1.2.2.2.1 hi.2.1 hu hi.1.2.2.2.2
  obtain ⟨T, hT⟩ := eventually_iff_exists_mem.mp h
  choose! p hp hgap hl hh using fun i (hi : i ∈ T) ↦ hT.2 i hi
  have hpt := hT.1
  have hN : Tendsto (fun i ↦ (N i : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have hN' := hN.eventually (eventually_gt_atTop 0)
  have ht : Tendsto (fun i ↦ force (A i) (B i) (p i) / (N i : ℝ)) atTop (𝓝 1) := by
    have h1 := ((((hv.mul_const 16).mul hs).mul hr).const_sub 1)
    have h2 := (((hB.const_sub 1).mul_const 4).const_add 1)
    rw [mul_zero, sub_zero] at h1
    rw [sub_self, zero_mul, add_zero] at h2
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' h1 h2 ?_ ?_
    · filter_upwards [hpt, hN'] with i hi hn'
      rw [le_div_iff₀ hn']
      refine le_trans ?_ (hl i hi)
      field_simp
      exact le_rfl
    filter_upwards [hpt, hN'] with i hi hn'
    rw [div_le_iff₀ hn']
    exact (hh i hi).trans (by linarith)
  have hm := force_limit hN hA hB hv (by
    filter_upwards [hpt, hf] with i hi hi'
    exact ⟨hi'.2.1, hi'.2.2.1, hp i hi⟩) ht
  refine (hs.mul hm).congr' ?_
  filter_upwards [hpt] with i hi
  rw [hgap i hi]
  ring

private theorem both {N : ℕ → ℕ} {Q : ℕ → Chart} {v : ℝ}
    (hn : Tendsto N atTop atTop) (hu : Function.Injective (fun k ↦ y.obs k w))
    (hA : Tendsto (fun i ↦ shape j (Q i)) atTop (𝓝 1))
    (hB : Tendsto (fun i ↦ shape (!j) (Q i)) atTop (𝓝 1))
    (hs : Tendsto (fun i ↦ (Q i).1.2) atTop (𝓝 S))
    (hv : Tendsto (fun i ↦ √(N i : ℝ) * (1 - shape j (Q i))) atTop (𝓝 v))
    (hr : Tendsto (fun i ↦ sums y j (N i) w / ((N i : ℝ) * √(N i : ℝ))) atTop (𝓝 0))
    (hf : ∀ᶠ i in atTop, Q i ∈ freeDomain f ∧ shape j (Q i) ∈ upper ∧
      shape (!j) (Q i) ∈ upper ∧ Positive y (N i) w (Q i) ∧
      IsMaxOn (extendedTotal y logE (N i) w) (freeDomain f) (Q i)) :
    Tendsto (fun i ↦ √(N i : ℝ) * (N i : ℝ) * slack y j (N i) w (Q i)) atTop (𝓝 (S * v)) := by
  rw [tendsto_def]
  intro U hU
  by_contra hn'
  obtain ⟨u, hu', hbad⟩ := extraction_of_frequently_atTop
    (show ∃ᶠ i in atTop, √(N i : ℝ) * (N i : ℝ) * slack y j (N i) w (Q i) ∉ U from
      not_eventually.mp hn')
  have ht := hu'.tendsto_atTop
  have hd : ∀ᶠ i in atTop, 0 < slack y j (N (u i)) w (Q (u i)) := by
    filter_upwards [ht.eventually hf, ht.eventually (hn.eventually (eventually_gt_atTop 0)),
      ht.eventually ((hv.const_mul S).eventually hU)] with i hi hn0 hgood
    obtain ⟨k, hk⟩ := (radius_spec y j (Q (u i)).1.1 hn0 w).2
    have hh := (density_pos_iff hi.1.1).mp (hi.2.2.2.1 k)
    have hh' : side (Q (u i)).1.2 (shape j (Q (u i)))
        (Uniform.radius y (Q (u i)).1.1 j (N (u i)) w) := by
      rw [← hk]
      cases j <;> simp only [shape, orient, Bool.false_eq_true, ite_false, ite_true, neg_sub]
      · exact hh.1
      · exact hh.2
    rcases hh' with h|h|⟨h, h1⟩
    · exact ((half_pos hi.2.1).not_ge h).elim
    · exact sub_pos.mpr h
    exfalso
    apply hbad i
    rw [slack, reach, ← h, sub_self, mul_zero]
    simpa only [sub_self, mul_zero, h1] using! hgood
  have he := active y (Q := Q ∘ u) (N := N ∘ u) (j := j) (hn.comp ht) hu
    (hA.comp ht) (hB.comp ht) (hs.comp ht) (hv.comp ht) (hr.comp ht) (ht.eventually hf) hd
  obtain ⟨i, hi⟩ := (he.eventually hU).exists
  exact hbad i hi

/-- In physical units the clearance times n to the power 3 / 2 converges
along every convergent input subsequence to S times the limiting deficit. -/
theorem clearance_path [IsProbabilityMeasure P] (hs : 0 < S) (f : Bool → Bool)
    (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w)) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
      Tendsto (fun i ↦ inputs y (N i) w) atTop (𝓝 z) → ∀ j : Bool,
      Tendsto (fun i ↦ √(N i : ℝ) * (N i : ℝ) * slack y j (N i) w (q (N i) w)) atTop
        (𝓝 (S * solution f (pair z.2) j)) := by
  have ht : param m S ∈ freeDomain f := by
    refine ⟨Uniform.mem m hs, ⟨trivial, trivial⟩, ?_, ?_⟩ <;>
      unfold mask <;> split <;> simp [allowed, param]
  let := Strong.probability ht.1
  let : NullSingletonClass (Strong.law (param m S)) := by unfold Strong.law; infer_instance
  filter_upwards [hf, Strong.consistent ht.1 y,
    StrongExcludes.observations y (Strong.positive ht.1),
    distinct_of_atomless y, report_paths y f _ hs (fit_sandwich y hs f q hf),
    ae_all_iff.mpr (spacing_control y hs)] with w hw hc hx hu hpath hgap N hN z hz j
  have hn := hN.tendsto_atTop
  let Q := fun i ↦ q (N i) w
  have hq : Tendsto Q atTop (𝓝 (param m S)) := (hc (fun n ↦ q n w) (fun _ ↦ 0)
    tendsto_const_nhds (by
      filter_upwards [hw] with n h
      exact ⟨h.1.1, by simpa using isMaxOn_iff.mp h.2 _ ht⟩)).comp hn
  have ha (b : Bool) : Tendsto (fun i ↦ shape b (Q i)) atTop (𝓝 1) := by
    cases b
    · exact hq.snd_nhds.fst_nhds
    · exact hq.snd_nhds.snd_nhds
  have hv : Tendsto (fun i ↦ √(N i : ℝ) * deficit (Q i) j) atTop
      (𝓝 (solution f (pair z.2) j)) :=
    tendsto_pi_nhds.mp (hpath N hN z hz).1.snd_nhds.fst_nhds j
  have hh (b : Bool) : ∀ᶠ i in atTop, shape b (Q i) ∈ upper := by
    filter_upwards [(ha b).eventually (lt_mem_nhds (by norm_num : (1 / 2 : ℝ)<1)),
      hn.eventually hw] with i hi hi'
    refine ⟨hi.le, ?_⟩
    cases b
    · exact hi'.1.1.2.1.2
    · exact hi'.1.1.2.2.2
  refine both y (f := f) (Q := Q) hn hu (ha j) (ha (!j)) hq.fst_nhds.snd_nhds ?_ ?_ ?_
  · have he := hv.mul (ha j)
    rw [mul_one] at he
    refine he.congr' ?_
    filter_upwards [hh j] with i hi
    have h := half_pos hi
    unfold deficit
    field_simp
  · apply hgap j N hn (pick j z.1)
    have h := hz.fst_nhds
    cases j
    · refine h.fst_nhds.congr fun i ↦ ?_
      simp only [inputs, spacing, Uniform.radius, Bool.false_eq_true, ite_false]; ring
    · refine h.snd_nhds.congr fun i ↦ ?_
      simp only [inputs, spacing, Uniform.radius, ite_true]; ring
  filter_upwards [hn.eventually hw, hh j, hh (!j)] with i hi hl hr
  refine ⟨hi.1, hl, hr, ?_, hi.2⟩
  have hm := hi.2
  have he : extendedTotal y logE (N i) w = fun p ↦ ∑ k : Fin (N i), logE (y.obs k w) p := by
    funext p
    exact (Fin.sum_univ_eq_sum_range (fun k ↦ logE (y.obs k w) p) (N i)).symm
  rw [he, max_log_iff (show freeDomain f ⊆ domain from inter_subset_left) hi.1] at hm
  have hpos := (Finset.prod_pos (s := Finset.univ) (fun k : Fin (N i) ↦ fun _ ↦ hx k)).trans_le
    (isMaxOn_iff.mp hm _ ht)
  intro k
  exact (density_pos_iff hi.1.1).mpr ((product_pos_iff (fun l : Fin (N i) ↦ y.obs l w)
    hi.1.1).mp hpos k)

end Asymptotics.FKMLGlobal.Uniform.Cone.Pole
