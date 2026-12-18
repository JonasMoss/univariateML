module

public import Asymptotics.Families.TukeyContactReflection
public import Asymptotics.Families.TukeyJumpVariation
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# The two competing contact likelihoods

## Deviations

The density is evaluated on closed support at the fitted contacts.
The sampling law gives full mass to the open support.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular.Contact
open UnivariateML.LocScaleTukeyLambda
open UnivariateML.Endpoint
variable {n : ℕ} {l : ℝ}

def ell (h : 0 < l) (x : ℝ) := log (weight l (clampedCDF h x))

def lower (hn : 0 < n) (l : ℝ) (x : Fin n → ℝ) := sampleMax hn x - 1 / l
def upper (hn : 0 < n) (l : ℝ) (x : Fin n → ℝ) := sampleMin hn x + 1 / l

def gain (hn : 0 < n) (h : 0 < l) (x : Fin n → ℝ) :=
  ∑ i, (ell h (x i - upper hn l x) - ell h (x i - lower hn l x))

def inside (l : ℝ) (x : Fin n → ℝ) := ∀ i, x i ∈ Ioo (-1 / l) (1 / l)

theorem inside_meas (n : ℕ) (l : ℝ) : MeasurableSet {x : Fin n → ℝ | inside l x} := by
  unfold inside
  rw [ofPred_forall]
  exact MeasurableSet.iInter fun i ↦ measurableSet_Ioo.preimage (measurable_pi_apply i)

theorem gain_meas (hn : 0 < n) (h : 0 < l) : Measurable (gain hn h) := by
  have he : Measurable (ell h) := by
    unfold ell
    simpa [clampedDensity] using (clampedDensity_measurable h one_pos 0).log
  exact Finset.measurable_fun_sum _ fun i _ ↦
    (he.comp ((measurable_pi_apply i).sub ((lo_meas hn).add_const _))).sub
      (he.comp ((measurable_pi_apply i).sub ((hi_meas hn).sub_const _)))

theorem signs (hn : 0 < n) {x : Fin n → ℝ} (hx : inside l x) :
    lower hn l x < 0 ∧ 0 < upper hn l x := by
  obtain ⟨i, hi⟩ := (min_spec hn x).2
  obtain ⟨j, hj⟩ := (max_spec hn x).2
  unfold lower upper
  rw [← hi, ← hj]
  exact ⟨sub_neg.mpr (hx j).2, by linarith [(hx i).1, show -1 / l = -(1 / l) by ring]⟩

theorem ell_neg (h : 0 < l) {z : ℝ} (hz : z ∈ Icc (-1 / l) (1 / l)) :
    ell h (-z) = ell h z := by
  have hu := clampedCDF_mem h z
  have hq : quantile l (1 - clampedCDF h z) = -z := by
    rw [reflect_quantile', clampedCDF_tight h hz]
  unfold ell
  rw [clampedCDF_graph h (show 1 - clampedCDF h z ∈ Icc 0 1 from
    ⟨by linarith [hu.2], by linarith [hu.1]⟩) hq]
  simp only [weight, sub_sub_cancel, mul_comm, add_comm]

theorem flip_inside (hn : 0 < n) {x : Fin n → ℝ} (hx : inside l x) :
    inside l (flip hn x) := by
  intro i
  have hs := signs hn hx
  unfold lower upper at hs
  unfold flip
  constructor <;> linarith [(min_spec hn x).1 i, (max_spec hn x).1 i,
    show -1 / l = -(1 / l) by ring]

theorem gain_flip (hn : 0 < n) (h : 0 < l) {x : Fin n → ℝ} (hx : inside l x) :
    gain hn h (flip hn x) = -gain hn h x := by
  unfold gain
  rw [← Finset.sum_neg_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  unfold upper lower
  rw [(extrema_flip hn x).1, (extrema_flip hn x).2, flip,
    show sampleMin hn x + sampleMax hn x - x i - (sampleMin hn x + 1 / l) =
      -(x i - (sampleMax hn x - 1 / l)) by ring,
    show sampleMin hn x + sampleMax hn x - x i - (sampleMax hn x - 1 / l) =
      -(x i - (sampleMin hn x + 1 / l)) by ring]
  have hs := signs hn hx
  unfold lower upper at hs
  rw [ell_neg, ell_neg, neg_sub]
  all_goals constructor <;> linarith [(min_spec hn x).1 i, (max_spec hn x).1 i,
    (hx i).1, (hx i).2, show -1 / l = -(1 / l) by ring]

theorem crossing {S : Set ℝ} {f : ℝ → ℝ} (hf : StrictConvexOn ℝ S f)
    {a b x y : ℝ} (hab : a < b) (hxy : x < y) (hx : x - b ∈ S) (hy : y - a ∈ S) :
    f (y - b) - f (y - a) < f (x - b) - f (x - a) := by
  let d := y - x + (b - a)
  have hd : 0 < d := by unfold d; linarith
  have hne : x - b ≠ y - a := by linarith
  have ht := div_pos (sub_pos.mpr hxy) hd
  have hu := div_pos (sub_pos.mpr hab) hd
  have hs : (y - x)/d + (b - a)/d = 1 := by rw [← add_div]; exact div_self hd.ne'
  have h1 := hf.2 hx hy hne ht hu hs
  have h2 := hf.2 hx hy hne hu ht (by rw [add_comm, hs])
  simp only [smul_eq_mul] at h1 h2
  rw [show (y-x)/d * (x-b) + (b-a)/d * (y-a) = x-a by field_simp; unfold d; ring] at h1
  rw [show (b-a)/d * (x-b) + (y-x)/d * (y-a) = y-b by field_simp; unfold d; ring] at h2
  linarith [congrArg (· * f (x-b)) hs, congrArg (· * f (y-a)) hs]

theorem section_null (k : Fin n) {S : Set (Fin n → ℝ)} (hm : MeasurableSet S)
    (hu : ∀ x ∈ S, ∀ y ∈ S, (∀ j, j ≠ k → x j = y j) → ¬ x k < y k) :
    volume S = 0 := by
  cases n with
  | zero => exact Fin.elim0 k
  | succ n =>
    let e := MeasurableEquiv.piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) k
    have h := (volume_preserving_piFinSuccAbove (fun _ ↦ ℝ) k).symm
    rw [← h.measure_preimage hm.nullMeasurableSet, show (volume :
      Measure (ℝ × (Fin n → ℝ))) = volume.prod volume from rfl,
      Measure.prod_apply_symm (hm.preimage e.symm.measurable)]
    have aux (z : Fin n → ℝ) : ({a | e.symm (a, z) ∈ S} : Set ℝ).Subsingleton := by
      have le (a b : ℝ) (ha : e.symm (a,z) ∈ S) (hb : e.symm (b,z) ∈ S) : b ≤ a := by
        have hh := hu _ ha _ hb (by
          intro j hj
          obtain ⟨r, rfl⟩ := Fin.exists_succAbove_eq hj
          change k.insertNth (α := fun _ ↦ ℝ) a z _ = k.insertNth (α := fun _ ↦ ℝ) b z _
          simp)
        change ¬ k.insertNth (α := fun _ ↦ ℝ) a z k < k.insertNth (α := fun _ ↦ ℝ) b z k at hh
        simpa using hh
      exact fun a ha b hb ↦ le_antisymm (le b a hb ha) (le a b ha hb)
    rw [← lintegral_zero (μ := (volume : Measure (Fin n → ℝ)))]
    exact lintegral_congr fun z ↦ (aux z).measure_zero _


/-- A third coordinate breaks the tie. Its section of the tie event has
at most one point, even allowing repeated observations. -/
theorem ties_null (hn : 0 < n) (hn3 : 3 ≤ n) (hl : 1 < l) (h2 : l < 2) :
    volume {x : Fin n → ℝ | inside l x ∧ gain hn (by linarith : 0 < l) x = 0} = 0 := by
  let h : 0 < l := by linarith
  let S (p : Fin n × Fin n) := {x : Fin n → ℝ | (inside l x ∧ gain hn h x = 0) ∧
    x p.1 = sampleMin hn x ∧ x p.2 = sampleMax hn x}
  refine measure_mono_null (t := ⋃ p, S p) ?_ (measure_iUnion_null fun p ↦ ?_)
  · intro x hx
    obtain ⟨i, hi⟩ := (min_spec hn x).2
    obtain ⟨j, hj⟩ := (max_spec hn x).2
    exact mem_iUnion.mpr ⟨(i,j), hx, hi, hj⟩
  obtain ⟨k, _, hk⟩ := Finset.exists_mem_notMem_of_card_lt_card
    (show ({p.1, p.2} : Finset (Fin n)).card < Finset.univ.card from
      Finset.card_le_two.trans_lt (by simpa using (show 2 < n by omega)))
  simp only [Finset.mem_insert, Finset.mem_singleton, not_or] at hk
  apply section_null k
  · exact ((inside_meas n l).inter (measurableSet_eq_fun (gain_meas hn h) measurable_const)).inter
      ((measurableSet_eq_fun (measurable_pi_apply _) (lo_meas hn)).inter
        (measurableSet_eq_fun (measurable_pi_apply _) (hi_meas hn)))
  rintro x ⟨⟨hx, gx⟩, ix, jx⟩ y ⟨⟨hy, gy⟩, iy, jy⟩ he hxy
  have ea : lower hn l y = lower hn l x := by
    unfold lower
    rw [← jy, ← jx, he _ (Ne.symm hk.2)]
  have eb : upper hn l y = upper hn l x := by
    unfold upper
    rw [← iy, ← ix, he _ (Ne.symm hk.1)]
  have hs := signs hn hx
  have hu : x k - upper hn l x ∈ Icc (-1 / l) (1 / l) := by
    refine ⟨?_, by linarith [(hx k).2, hs.2]⟩
    unfold upper
    linarith [(min_spec hn x).1 k, show -1 / l = -(1 / l) by ring]
  have hv : y k - lower hn l x ∈ Icc (-1 / l) (1 / l) := by
    refine ⟨by linarith [(hy k).1, hs.1], ?_⟩
    rw [← ea]
    unfold lower
    linarith [(max_spec hn y).1 k]
  have gg : gain hn h y < gain hn h x := by
    unfold gain
    rw [ea, eb]
    have hc := crossing (jump_log_strictConvex hl h2) (hs.1.trans hs.2) hxy hu hv
    refine Finset.sum_lt_sum (fun i _ ↦ ?_) ⟨k, Finset.mem_univ _, hc⟩
    by_cases hi : i = k
    · subst i
      exact hc.le
    · rw [he i hi]
  exact gg.ne (gy.trans gx.symm)

end Asymptotics.TukeyLambdaRegular.Contact
end
end
