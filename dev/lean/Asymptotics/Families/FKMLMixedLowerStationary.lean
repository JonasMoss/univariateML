module

public import Asymptotics.Families.FKMLMixedLowerWindow
public import Asymptotics.Families.FKMLMixedGainBase
public import Asymptotics.Families.FKMLMultiTrial
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A slow-shape step at a slack mixed FKML maximum

Along the slow coordinate the left endpoint is fixed and the other
tail remains unbounded. This supplies a real local maximum on a
two-sided interval, even when the fitted slack is arbitrarily small.

## Deviations
These comparisons require the opposite shape to be free and strictly
negative. The quadratic loss bound is invoked on a bounded window.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

variable {d : Bool} {p : ℕ → ℝ}

def RealMax (q : Chart) (p : ℕ → ℝ) (f : Free) (n : ℕ) (z : Chart) :=
  z ∈ domain ∩ multiHolds f q ∧ ∀ v ∈ domain ∩ multiHolds f q,
    (∀ i < n, 0 < density (physical q (p i)) v) → logTotal q p n v ≤ logTotal q p n z

omit [IsProbabilityMeasure P] in
theorem real_max (d : Bool) (hq : q ∈ domain) (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1)
    (hz : z ∈ domain ∩ multiRegion d f q)
    (hm : IsMaxOn (extendedTotal (observed s hq) logE n w) (domain ∩ multiRegion d f q) z)
    (hp : ∀ i < n, 0 < density (physical (orient d q) ((fromSide s d).obs i w)) (orient d z)) :
    RealMax (orient d q) (fun i ↦ (fromSide s d).obs i w) f n (orient d z) := by
  refine ⟨⟨orient_domain d hz.1,hz.2⟩,?_⟩
  intro v hv hpos
  have h₀ : orient d (orient d v) = v := by cases d <;> simp [orient]
  have h₁ : orient d v ∈ domain ∩ multiRegion d f q :=
    ⟨orient_domain d hv.1,by rw [multiRegion,mem_preimage,h₀];exact hv.2⟩
  have he (a : Chart) (ha : a ∈ domain)
      (h : ∀ i < n, 0 < density (physical (orient d q) ((fromSide s d).obs i w)) (orient d a)) :
      extendedTotal (observed s hq) logE n w a = (logTotal (orient d q)
        (fun i ↦ (fromSide s d).obs i w) n (orient d a) : EReal) := by
    have hid (i : ℕ) : density (physical (orient d q) ((fromSide s d).obs i w)) (orient d a)
        = density ((observed s hq).obs i w) a := by
      rw [fromSide_obs s d hw,orient_density d q ha]
      rfl
    rw [total_real _ _ _ _ (by intro i hi; rw [← hid]; exact h i hi)]
    simp only [logTotal,hid]
  have h := isMaxOn_iff.mp hm _ h₁
  rw [he _ h₁.1 (by rw [h₀];exact hpos),he _ hz.1 hp,h₀,EReal.coe_le_coe_iff] at h
  exact h

theorem step (hz : z ∈ domain ∩ multiHolds f q) (hf : f.slow = true)
    (hl : ∀ i < n, lower z < physical q (p i)) (hr : z.2.2 + r ∈ Ico (-1 : ℝ) 0) :
    move z (r • axis) ∈ domain ∩ multiHolds f q ∧
      ∀ i < n, 0 < density (physical q (p i)) (move z (r • axis)) := by
  rw [move_slow]
  let v : Chart := (z.1,z.2.1,z.2.2+r)
  have hv : v ∈ domain := ⟨hz.1.1,hz.1.2.1,hr.1,hr.2.le.trans zero_le_one⟩
  obtain ⟨ha,hb,hc,_⟩ := multiHolds_iff.mp hz.2
  refine ⟨⟨hv,multiHolds_iff.mpr ⟨ha,hb,hc,by simp [hf]⟩⟩,?_⟩
  intro i hi
  have hh := hl i hi
  unfold lower at hh
  have h₁ : v.1.1-physical q (p i) < v.1.2/v.2.1 := by
    change z.1.1-_ < z.1.2/z.2.1
    linarith
  obtain ⟨u,hu,he⟩ := interior_witness hv (Or.inr h₁) (Or.inl hr.2.le)
  rw [← he,density_on hv hu]
  exact weight_pos hv hu

theorem station (hm : RealMax q p f n z) (hf : f.slow = true)
    (hl : ∀ i < n, lower z < physical q (p i)) (hz : z.2.2 ∈ Ioo (-1 : ℝ) 0)
    {B : ℝ} {W : ℕ → ℝ} (hW : (∑ i ∈ Finset.range n, W i) ≤ B * n)
    (hg : ∀ i < n, Good z (physical q (p i)) r (W i)) :
    logTotal q p n z ≤ logTotal q p n (move z (r • axis)) + B*n*r^2 := by
  let L := fun h : ℝ ↦ ∑ i ∈ Finset.range n, changeLog z (physical q (p i)) h
  have hloc : IsLocalMax L 0 := by
    have hc : Tendsto (fun h ↦ z.2.2+h) (𝓝 0) (𝓝 z.2.2) := by
      simpa only [add_zero] using (show Continuous (fun h : ℝ ↦ z.2.2+h) from by fun_prop).tendsto 0
    filter_upwards [hc.eventually (Ioo_mem_nhds hz.1 hz.2)] with h hh
    obtain ⟨hv,hp⟩ := step hm.1 hf hl (show z.2.2+h ∈ Ico (-1 : ℝ) 0 from ⟨hh.1.le,hh.2⟩)
    simpa only [L,changeLog,zero_smul,move_zero,logTotal] using hm.2 _ hv hp
  unfold Good at hg
  choose! D hd using hg
  have hs := hloc.hasDerivAt_eq_zero (HasDerivAt.fun_sum (u:=Finset.range n)
    fun i hi ↦ (hd i (Finset.mem_range.mp hi)).1)
  have hsum := Finset.sum_le_sum (s:=Finset.range n) fun i hi ↦
    (hd i (Finset.mem_range.mp hi)).2
  rw [Finset.sum_add_distrib,Finset.sum_add_distrib,← Finset.mul_sum,hs,mul_zero,add_zero,
    ← Finset.sum_mul] at hsum
  simp only [changeLog,zero_smul,move_zero] at hsum
  exact hsum.trans (add_le_add le_rfl (mul_le_mul_of_nonneg_right hW (sq_nonneg _)))

end Asymptotics.FKMLMixed.Lower
