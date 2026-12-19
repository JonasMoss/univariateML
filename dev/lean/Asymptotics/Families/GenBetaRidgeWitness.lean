module

public import Asymptotics.Families.GenBetaRidgeContest
public import Asymptotics.Families.GenBetaRidgeHeight

set_option linter.style.header false

/-! # A signed retained excursion near every high winner

A winning power above the higher level has a nearby point on the window
mesh. The lower threshold rules out the omitted part of the mesh with
high probability. Interpolation on the retained block then preserves the
sign selected by the fitted shape and gives a signed exceedance.

## Deviations

The location comparison is with a point in the witnessing block. The
specific lattice point giving the exceedance can differ from that point.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def NearbyWitness {n : ℕ} (z : Fin n → ℝ) (a q u δ : ℝ) :=
  ∃ j : RaceIndex n, 0 < signs j.1 * (q - 1) ∧ level u n < signedPoint z j ∧
    ∃ t ∈ Icc (origin n j.2.1) (origin n j.2.1 + blockLength n),
      |log a / log n - t / log n| ≤ δ

private theorem sign_witness {q x y u e : ℝ} (hq : 0 < (q - 1) * x)
    (hx : u + e < |x|) (hy : |x - y| ≤ e) :
    ∃ b, 0 < signs b * (q - 1) ∧ u < signs b * y := by
  rcases mul_pos_iff.mp hq with ⟨hq, hp⟩ | ⟨hq, hn⟩
  · rw [abs_of_pos hp] at hx
    exact ⟨true, by simpa [signs] using hq, by simp [signs]; linarith [(abs_le.mp hy).2]⟩
  · rw [abs_of_neg hn] at hx
    exact ⟨false, by simpa [signs] using hq, by simp [signs]; linarith [(abs_le.mp hy).1]⟩

private theorem witness_of_mesh {n : ℕ} {z : Fin n → ℝ} {q a u δ : ℝ}
    (ha : 0 < a) (ht : log a ∈ window n) (hsign : 0 < (q - 1) * scan z a)
    (hx : level u n + (1 / radius n + 1 / radius n) < |scan z a|)
    (hl : 1 ≤ log n) (hδ : 1 ≤ δ * log n) (hr0 : 1 ≤ radius n)
    (hm : ∀ x ∈ window n, |scan z (exp x) -
      scan z (exp (windowPoint n (meshIndex (10 * radius n) (meshWidth n) x)))| ≤ 1 / radius n)
    (hi : ∀ b, ∀ t ∈ Icc (origin n b) (origin n b + blockLength n),
      ∃ j, |scan z (exp t) - scan z (retainedPower n b j)| ≤ 1 / radius n)
    (hg : ∀ j, |scan z (exp (gapPoint n j))| ≤ level u n)
    (hc : ∀ t ∈ window n, (∃ b, t ∈ Icc (origin n b) (origin n b + blockLength n)) ∨
      omitted n t) :
    ∃ j : RaceIndex n, 0 < signs j.1 * (q - 1) ∧
      level u n < signs j.1 * scan z (retainedPower n j.2.1 j.2.2) ∧
      ∃ t ∈ Icc (origin n j.2.1) (origin n j.2.1 + blockLength n),
        |log a / log n - t / log n| ≤ δ := by
  have hpos := zero_lt_one.trans_le hl
  let k := meshIndex (10 * radius n) (meshWidth n) (log a)
  let t := windowPoint n k
  have hh : 0 < meshWidth n := by unfold meshWidth; positivity
  have hk : k < windowCount n ∧ t ≤ log a ∧ log a < t + meshWidth n :=
    meshIndex_spec hh (show log a ∈ Icc (10 * radius n) (log n - 10 * radius n) from ht)
  have hm' : |scan z a - scan z (exp t)| ≤ 1 / radius n := by
    have haux := hm (log a) ht
    rw [exp_log ha] at haux
    exact haux
  have hmem : t ∈ window n := meshPoint_mem (ht.1.trans ht.2) hh hk.1
  rcases hc t hmem with ⟨b, hb⟩ | ho
  · obtain ⟨j, hj⟩ := hi b t hb
    change |scan z (exp t) - scan z (retainedPower n b j)| ≤ 1 / radius n at hj
    have hy : |scan z a - scan z (retainedPower n b j)| ≤
        1 / radius n + 1 / radius n :=
      (abs_sub_le _ (scan z (exp t)) _).trans (add_le_add hm' hj)
    obtain ⟨e, hq, hu⟩ := sign_witness hsign hx hy
    refine ⟨(e, b, j), hq, hu, t, hb, ?_⟩
    have hh' : meshWidth n ≤ 1 := (div_le_one (by positivity : 0 < sqrt (log n))).mpr
      (one_le_sqrt.mpr hl)
    rw [← sub_div, abs_of_nonneg (div_nonneg (sub_nonneg.mpr hk.2.1) hpos.le),
      div_le_iff₀ hpos]
    linarith only [hk.2.2, hh', hδ]
  · have ht' : |scan z (exp t)| ≤ level u n := hg ⟨⟨k, hk.1⟩, ho⟩
    have ha := (abs_sub_abs_le_abs_sub _ _).trans hm'
    have hr : 0 ≤ 1 / radius n := by positivity
    linarith only [ht', ha, hx, hr]

theorem witness (s : IIDSample P (expMeasure 1)) {u v : ℝ} (huv : u < v) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, let z := fun j : Fin i.1 ↦ s.obs j i.2
      ∀ a l q, Winner z a l q → centering i.1 + v < (scan z a)^2 / 2 →
        NearbyWitness z a q u δ := by
  obtain ⟨_, _, _, hs⟩ := selection s
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [hs 1 one_pos, scan_mesh_window s, retained_interpolation s,
    gap_sample s u gapPoint gap_spec, highProbability_atTop P window_cover,
    highProbability_atTop P (large_level_gap huv), highProbability_atTop P (level_sq v),
    highProbability_atTop P (central_window info_pos),
    highProbability_atTop P (hlog.eventually (eventually_ge_atTop 1)),
    highProbability_atTop P ((hlog.const_mul_atTop hd).eventually (eventually_ge_atTop 1))]
    with i hw hm hi hg hc hgap he hn hl hδ
  intro z a l q hwin hhigh
  have h := (hw.2 a l q hwin).comparison
  have ht := h.central
  change 1 ≤ log i.1 at hl
  change 1 ≤ δ * log i.1 at hδ
  have hlevel : level v i.1 < |scan z a| := by
    apply lt_of_pow_lt_pow_left₀ 2 (abs_nonneg _)
    rw [sq_abs, he]
    unfold centering at hhigh
    linarith only [hhigh]
  have hx := hgap.trans_lt hlevel
  rw [show 2 / radius i.1 = 1 / radius i.1 + 1 / radius i.1 by ring] at hx
  exact witness_of_mesh hwin.1 ht h.same_sign hx hl hδ hn.2.1 hm hi hg hc.2

#print axioms witness

end
end Asymptotics.GenBetaRidge
end
