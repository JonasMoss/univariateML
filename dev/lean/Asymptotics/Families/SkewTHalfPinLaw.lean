module

public import Asymptotics.Families.SkewTHalfBulkLip
public import Asymptotics.Families.SkewTHalfPenaltyLip
public import Asymptotics.Families.SkewTHalfPin

set_option linter.style.header false

/-! # Normalized cost of moving to an inverse-df boundary

Keep the winning displacement and transition width fixed, adjusting
the slant as necessary. On a smooth path the edge gain lost on moving
to the boundary is bounded by a path-dependent constant times the
inverse-df displacement. On a hard path the loss is eventually zero.
This is negligible compared with the root-n slope of the hard likelihood
even when the fitted coordinate is arbitrarily close to the boundary.

## Deviations

The result is one-sided. It controls the possible improvement in the
hard likelihood. It requires the exact global comparison with high
probability and applies at the Cauchy and normal boundaries.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfPinLaw
open TwoPieceStudentRegular (V)
open HalfStudentFiniteTruth (Q)
open HalfSkewStudentConfine (D truth)
open LeftEMGEdgeWindow (Point smooth gap_upper_ae)
open LeftEMGEdgeUnique (good good_ae)
open SkewTHalfProfile SkewTHalfQuantile SkewTHalfRace SkewTHalfLocalization
open SkewTHalfPin SkewTHalfRegret SkewTHalfAgreement SkewTHalfUnique
open SkewTHalfBulk (Good gain)
open SkewTHalfAttainment (globalFit)
open SkewTHalfWin (data)

variable {b t : ℝ} {x : ℕ → ℝ} {N : ℕ → ℕ} {q : ℕ → V}

private theorem smooth_bound (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hface : t ∈ ({0,1} : Set ℝ)) (hx : x ∈ good) (hN : Tendsto N atTop atTop)
    (hy : Good b t (N := N) (fun j ↦ obs b t (N j) x))
    (hq : Tendsto q atTop (𝓝 (truth b t))) (hf : ∀ᶠ j in atTop, q j ∈ D)
    {z : ℕ → Point} {p : Point} (hp : p ∈ smooth) (hz : Tendsto z atTop (𝓝 p)) :
    ∃ K > (0 : ℝ), ∀ᶠ j in atTop,
      sample (c b t) (N j) (obs b t (N j) x) (q j) (z j) -
      sample (c b t) (N j) (obs b t (N j) x) (pin t (q j)) (z j) ≤ K * |q j 3 - t| := by
  have hw : 0 < p.2 := hp
  have hr : Tendsto (fun j ↦ q j 1) atTop (𝓝 b) :=
    ((PiLp.continuous_apply 2 _ 1).tendsto _).comp hq
  have hk : Tendsto (fun j ↦ q j 3) atTop (𝓝 t) :=
    ((PiLp.continuous_apply 2 _ 3).tendsto _).comp hq
  have hk' := hf.mono fun _ h ↦ h.2.2
  let m (j : ℕ) := low (N j) (obs b t (N j) x)
  let l (j : ℕ) := m j + (z j).1 / (N j * c b t)
  have hc := c_pos hb t
  have hm : Tendsto m atTop (𝓝 0) := (low_limit hb ht hx.1).comp hN
  have hδ := hz.fst_nhds.div_atTop
    (((tendsto_natCast_atTop_atTop (R := ℝ)).comp hN).atTop_mul_const hc)
  have hl : Tendsto l atTop (𝓝 0) := by simpa only [l, Function.comp_def, add_zero] using hm.add hδ
  have hbound : ∀ᶠ j in atTop, (N j : ℝ) * |l j - m j| ≤ (|p.1| + 1) / c b t := by
    filter_upwards [hN.eventually (eventually_gt_atTop 0),
      hz.fst_nhds.abs.eventually (gt_mem_nhds (lt_add_one _))] with j hn hj
    have hn' : 0 < (N j : ℝ) := by positivity
    unfold l
    rw [add_sub_cancel_left,abs_div,abs_of_pos (mul_pos hn' hc)]
    calc
      _ = |(z j).1| / c b t := by field_simp
      _ ≤ _ := div_le_div_of_nonneg_right (le_of_lt hj) hc.le
  obtain ⟨C,hC,hG⟩ := SkewTHalfBulkLip.path hb ht hN hy hr hk hk' hm hl hbound
  obtain ⟨B,hB⟩ := depth_lower hb ht hx.1 hx.2.1
  obtain ⟨K,hK,hP⟩ := SkewTHalfPenaltyLip.moving hc hb hface hw hN hr hk hk'
    hz.fst_nhds hz.snd_nhds (Z := fun j ↦ depth b t (N j) x) (x := x)
    (fun i ↦ (depth_limit hb ht hx.1 i).comp hN) (.of_forall fun j ↦ hB (N j))
  refine ⟨C + K, by positivity, ?_⟩
  filter_upwards [hf, hN.eventually (eventually_gt_atTop 0), hG, hP,
    hz.snd_nhds.eventually (lt_mem_nhds hw)] with j hj hn hg ht' hw'
  have hj' : 0 < (z j).2 := hw'
  rw [sample_eq _ hn _ hj, sample_eq _ hn _ (pin_mem ht hj)]
  simp only [trial, ite_eq_left hj', show pin t (q j) 1 = q j 1 from rfl,
    show pin t (q j) 3 = t from rfl]
  rw [SkewTHalfLocalization.split hb ht hn hx.1, SkewTHalfLocalization.split hb ht hn hx.1]
  simp only [l,m,low,dite_eq_left hn] at hg
  linarith only [(abs_le.mp hg).2, ht']

private theorem cost_bound {y : ℕ → ℝ} {K : ℝ} (hK : 0 < K)
    (hN : Tendsto N atTop atTop) (h : ∀ᶠ j in atTop,
      0 ≤ y j ∧ y j ≤ K * |q j 3 - t|) :
    Tendsto (fun j ↦ y j / (sqrt (N j) * |q j 3 - t|)) atTop (𝓝 0) := by
  have hu := (tendsto_const_nhds (x := K)).div_atTop
    ((tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).comp hN)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    (h.mono fun j hj ↦ div_nonneg hj.1 (by positivity)) ?_
  filter_upwards [h] with j hj
  by_cases he : q j 3 = t
  · simp only [he,sub_self,abs_zero,mul_zero,div_zero]
    exact div_nonneg hK.le (sqrt_nonneg _)
  exact (div_le_div_of_nonneg_right hj.2 (by positivity)).trans
    (le_of_eq (mul_div_mul_right _ _ (abs_ne_zero.mpr (sub_ne_zero.mpr he))))

theorem path (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hface : t ∈ ({0,1} : Set ℝ)) :
    ∀ᵐ x ∂stdExpSpace, ∀ N : ℕ → ℕ, Tendsto N atTop atTop →
      Good b t (N := N) (fun j ↦ obs b t (N j) x) → ∀ q : ℕ → V,
      Tendsto q atTop (𝓝 (truth b t)) → (∀ᶠ j in atTop, win (obs b t (N j) x) (q j)) →
      Tendsto (fun j ↦ cost t (N j) (obs b t (N j) x) (q j)) atTop (𝓝 0) := by
  filter_upwards [good_ae gap_upper_ae,agreement hb ht] with x hx ha
  intro N hN hy q hq hf
  let y (j : ℕ) := obs b t (N j) x
  let z (j : ℕ) := point (c b t) (low (N j) (y j)) (N j) (q j)
  have hz := ha N hN hy q hq hf
  have hvalid : ∀ᶠ j in atTop,
      z j ∈ insert 0 smooth ∧ (z j = 0 ↔ q j 2 = 1) := by
    filter_upwards [hf,hN.eventually (eventually_gt_atTop 0)] with j hj hn
    have hp := profile (c_pos hb t) hn hj.1 hj.2.1 hj.2.2.1 hj.2.2.2
    simp only [z,y,low,dite_eq_left hn]
    exact ⟨hp.1,hp.2.2⟩
  have hshift : ∃ K > (0 : ℝ), ∀ᶠ j in atTop,
      sample (c b t) (N j) (y j) (q j) (z j) -
      sample (c b t) (N j) (y j) (pin t (q j)) (z j) ≤ K * |q j 3 - t| := by
    rcases (winner_spec ht x hx).1 with he | hp
    · refine ⟨1,one_pos,?_⟩
      have hi : Tendsto (fun j ↦ if q j 2 = 1 then (1 : ℝ) else 0) atTop (𝓝 1) := by
        simpa only [target, report, he, ite_true] using hz.snd_nhds.snd_nhds.snd_nhds
      filter_upwards [hvalid,hi.eventually (lt_mem_nhds zero_lt_one)] with j hj hpos
      have hq' : q j 2 = 1 := by by_contra hn; simp [hn] at hpos
      rw [hj.2.mpr hq']
      unfold sample
      split <;> simp [trial]
    · exact smooth_bound hb ht hface hx hN hy hq (hf.mono fun _ h ↦ h.1) hp
        hz.snd_nhds.fst_nhds
  obtain ⟨K,hK,hshift⟩ := hshift
  apply cost_bound (q := q) (t := t)
    (y := fun j ↦ regret (N j) (y j) (q j) (pin t (q j))) hK hN
  filter_upwards [hf,hvalid,hshift,hN.eventually (eventually_gt_atTop 0)] with j hj hv hs hn
  exact ⟨le_max_left _ _, (regret_le (c_pos hb t) hn hj (pin_mem ht hj.1) hv.1).trans
    (max_le (by positivity) hs)⟩

theorem vanishes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hface : t ∈ ({0,1} : Set ℝ))
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ cost t n (data s n ω) (m.estimate n ω)) atTop
      (fun _ ↦ 0) :=
  transfer hb ht s m hf (path hb ht hface)

end Asymptotics.SkewTHalfPinLaw
