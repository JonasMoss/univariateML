module

public import Asymptotics.Families.FKMLPhysicalJoint
public import Asymptotics.Families.FKMLCriticalHeld
public import Asymptotics.Families.FKMLMultiPhysical
import Mathlib.Tactic

set_option linter.style.header false

/-! # Original coefficient errors on the regular–critical line

Issue #142. Use the same conversion as on the regular–fractional region.
When only one free coefficient moves the endpoint, its critical rate is
visible in the endpoint displacement. Recover it at that rate even when
the regular shape is also free.

## Deviations
None. The lower regular shape bound is included.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLMixed
namespace Asymptotics.FKMLCritical

local notation "c" => (1/2 : ℝ)
abbrev Block := ℝ × ℝ × ℝ × ℝ × ℝ

/-- Restore the signed location and original shape order. -/
def physicalBlock (d : Bool) (p : Chart) (z : Block) :=
  let v : Chart := ((z.2.1,z.2.2.1),z.2.2.2)
  (z.1,FKMLUnits.lengths p.1.2 (if d then FKMLUnits.unreflect v else v))

def criticalRates (d : Bool) (f : Free) (n : ℕ) : Chart :=
  let x := √(n:ℝ)
  let y := criticalRate n
  let m := if f.scale || f.fast then x else y
  let s := if f.loc || f.fast then x else y
  let a := if f.loc || f.scale then x else y
  ((m,s),if d then x else a,if d then a else x)

def promote (d : Bool) (f : Free) (p : Chart) (z : Block) (a : ℝ) : Block :=
  let v := (orient d p).2.1
  (z.1,if f.scale || f.fast then z.2.1 else -z.1/v,
    if f.loc || f.fast then z.2.2.1 else z.1,
    if f.loc || f.scale then z.2.2.2.1 else -a*z.1,z.2.2.2.2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : Chart} {Q : ℕ → Ω → Chart}

private theorem isolated (f : Free) {q z : Chart} (hs : 0 < q.1.2)
    (ht : 0 < q.2.1) (ha : 0 < z.2.1) (hz : z ∈ multiHolds f q) (K N : ℝ) :
    let h := K * shift q z
    (if f.scale || f.fast then N * ((z.1.1-q.1.1)/q.1.2) else -h/q.2.1) =
      (if f.scale || f.fast then N else K) * (z.1.1-q.1.1) / q.1.2 ∧
    (if f.loc || f.fast then N * (z.1.2/q.1.2-1) else h) =
      (if f.loc || f.fast then N else K) * (z.1.2-q.1.2) / q.1.2 ∧
    (if f.loc || f.scale then N * (z.2.1-q.2.1) else -z.2.1*h) =
      (if f.loc || f.scale then N else K) * (z.2.1-q.2.1) := by
  obtain ⟨hl,hσ,hf,_⟩ := multiHolds_iff.mp hz
  dsimp only
  refine ⟨?_,?_,?_⟩
  · split
    · ring
    rename_i h
    simp only [Bool.or_eq_true,not_or,Bool.not_eq_true] at h
    simp only [shift,lower,unit,hσ h.1,hf h.2]
    field_simp
    ring
  · split
    · field_simp
    rename_i h
    simp only [Bool.or_eq_true,not_or,Bool.not_eq_true] at h
    simp only [shift,lower,unit,hl h.1,hf h.2]
    field_simp
    ring
  split
  · rfl
  rename_i h
  simp only [Bool.or_eq_true,not_or,Bool.not_eq_true] at h
  simp only [shift,lower,unit,hl h.1,hσ h.2]
  field_simp
  ring

omit [MeasurableSpace Ω] in
private theorem physical_eq (d : Bool) (f : Free) (hp : p ∈ domain) (ht : 0 < (orient d p).2.1)
    {n : ℕ} {w : Ω} (ha : 0 < (orient d (Q n w)).2.1)
    (hz : Q n w ∈ multiRegion d f p) :
    physicalBlock d p (promote d f p (endpointErrors d p Q (displacement d p Q) n w)
      (orient d (Q n w)).2.1) =
      (displacement d p Q n w, FKMLUnits.errors (criticalRates d f n) p (Q n w)) := by
  have hi := isolated f (orient_domain d hp).1 ht ha hz (criticalRate n) (√(n:ℝ))
  dsimp only at hi
  simp only [physicalBlock,promote,endpointErrors,displacement,hi.1,hi.2.1,hi.2.2]
  have hs := hp.1
  cases d <;> simp [orient,FKMLUnits.lengths,FKMLUnits.unreflect,criticalRates,
    FKMLUnits.errors,mul_div_cancel₀ _ hs.ne']
  split_ifs <;> ring

variable [IsProbabilityMeasure P]

theorem physical_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hp : p ∈ domain)
    (ht : (orient d p).2.1 = c) (hr : (orient d p).2.2 ∈ Ico (-1 : ℝ) c)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp d f Q) :
    TendstoInDistribution (fun n w ↦ (displacement d p Q n w,
      FKMLUnits.errors (criticalRates d f n) p (Q n w))) atTop
      (fun z : ℝ × V ↦ physicalBlock d p (promote d f p
        (physicalTangent (orient d p).2.1 (if f.active then z.1 else 0) (project hr f z.2))
        (orient d p).2.1)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info c (orient d p).2.2))) := by
  have ht0 : 0 < (orient d p).2.1 := by rw [ht]; norm_num
  have hl := endpoint_physical_of_limit s d false f hp ht0 (by simp) hm h
    FKMLUnits.root_critical (H := displacement d p Q) (by
      filter_upwards [eventually_gt_atTop 1] with n hn w
      rw [displacement,← mul_assoc,div_mul_cancel₀ _ (FKMLDouble.rate_pos hn).ne'])
    (regime_limit s d f hp ht hr hm h)
  let a := fun n w ↦ (orient d (Q n w)).2.1
  have ha (n) : AEMeasurable (a n) P := by
    cases d
    · exact (hm n).snd.fst
    exact (hm n).snd.snd
  have hc := multi_coordinates s d f hp ht0 h
  have hv : TendstoInMeasure P a atTop (fun _ ↦ (orient d p).2.1) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (ha n).aestronglyMeasurable)
    exact hc.mono fun _ hw ↦ hw.1.snd_nhds.fst_nhds
  have hg : Continuous (fun z : Block × ℝ ↦ physicalBlock d p (promote d f p z.1 z.2)) := by
    unfold physicalBlock promote FKMLUnits.lengths FKMLUnits.unreflect
    split_ifs <;> fun_prop
  have H := hl.continuous_comp_prodMk_of_tendstoInMeasure_const hg hv ha
  have hm' (n : ℕ) : AEMeasurable (fun w ↦ (displacement d p Q n w,
      FKMLUnits.errors (criticalRates d f n) p (Q n w))) P := by
    have he : Continuous (FKMLUnits.errors (criticalRates d f n) p) := by
      unfold FKMLUnits.errors
      fun_prop
    exact (hl.forall_aemeasurable n).fst.prodMk (he.measurable.comp_aemeasurable (hm n))
  refine limit_of_sub_tendstoInMeasure H hm' ?_
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hm' n).sub (H.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hc,h] with w hw hfit
  apply tendsto_const_nhds.congr'
  filter_upwards [hw.1.snd_nhds.fst_nhds.eventually_const_lt ht0,hfit] with n hn hf
  exact (sub_eq_zero.mpr (physical_eq (Q := Q) d f hp ht0 hn hf.1.2).symm).symm

end Asymptotics.FKMLCritical
