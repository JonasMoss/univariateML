module

public import Asymptotics.Families.HuberWindowChoice

set_option linter.style.header false

/-! # Joint Huber window law for all three fitted parameters

Every measurable choice maximizing over all locations, all positive
scales and the prescribed cutoff window has the same limit. The gain
is over the best unrestricted face fit. A simultaneous comparison
identifies the entire gain curve and covers all nuisance maximizers.

## Deviations

The cutoff window is fixed. The gain curve is extended to exceptional
samples via a deterministic compact rectangle. The exceptional event
has outer probability tending to zero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberWindow
noncomputable section

open HuberProfile HuberFaceScore Face
open GB2Cubic (Window Paths lo width)
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

open CubicGaussian
variable [IsProbabilityMeasure P] {s : IIDSample P ν} {J : Mat} {Z : ℕ → Ω → V}
  {L : ℕ → Log} {G : ℕ → Ω → Paths} {T j : ℝ} {C : Window → Window → ℝ}
  {r : ℝ → ℝ} {N : Measure V} [IsProbabilityMeasure N]

def Exact (f : Window → ℝ × ℝ → ℝ) (F : Paths) :=
  (∀ t, ∃ p, Fits (f t) p) ∧ ∀ t p q, Fits (f t) p → Fits (f lo) q →
    F t = f t p - f lo q

omit [IsProbabilityMeasure P] in
theorem exact_curve (hc : JointContinuous L) (h : Controlled s J Z L G) :
    ∀ᶠ i in highProbability P, Exact (L i.1 (fun k ↦ s.obs k i.2)) (curve s hc i.1 i.2) := by
  filter_upwards [h 1 one_pos] with i hi
  constructor
  · intro t
    obtain ⟨p,_,hp,_⟩ := (hi t).1.1
    exact ⟨p,hp⟩
  intro t p q hp hq
  exact congrArg₂ (· - ·) ((hi t).1.2 _ hp).2 ((hi lo).1.2 _ hq).2

def Law (s : IIDSample P ν) (T j : ℝ) (C : Window → Window → ℝ) (r : ℝ → ℝ)
    (J : Mat) (L : ℕ → Log) (N : Measure V) [IsProbabilityMeasure N] :=
  (∃ a, Choice s L a) ∧
  ∃ F : ℕ → Ω → Paths, (∀ n, AEMeasurable (F n) P) ∧
    (∀ᶠ i in highProbability P, Exact (L i.1 (fun k ↦ s.obs k i.2)) (F i.1 i.2)) ∧
    ∃ Q : ProbabilityMeasure Paths, Marginals C Q ∧
      TendstoInDistribution F atTop (fun z : Paths × V ↦ z.1 + penalty T j)
        (fun _ ↦ P) ((Q : Measure Paths).prod N) ∧
      (∀ᵐ f ∂(Q : Measure Paths), 0 < (solution T j f).1 ∧ 0 < (solution T j f).2) ∧
      ∀ a, Choice s L a →
        TendstoInDistribution
          (fun n ω ↦ ((r (width T (a n ω).1), F n ω (a n ω).1), estimate a n ω)) atTop
          (fun z : Paths × V ↦ (Prod.map r id (solution T j z.1),step J z.2))
          (fun _ ↦ P) ((Q : Measure Paths).prod N)

theorem law_of_report (hc : JointContinuous L) (h : Controlled s J Z L G)
    (hr : Report P T j C r (curve s hc) Z N) : Law s T j C r J L N := by
  obtain ⟨Q,hm,hp,hpath,_,_,hw⟩ := hr
  refine ⟨exists_choice hc h,curve s hc,curve_meas s hc,exact_curve hc h,Q,hm,
    hpath.continuous_comp continuous_fst,hp,?_⟩
  intro a ha
  have ht := hw (fun n ω ↦ (a n ω).1)
    (fun n ↦ measurable_fst.comp_aemeasurable (ha.1 n)) (choice_max hc h ha)
  have hs := ht.continuous_comp (g := Prod.map (id : ℝ × ℝ → ℝ × ℝ) (step J))
    (continuous_id.prodMap (step_cont J))
  refine limit_of_sub_tendstoInMeasure hs (fun n ↦
    (measurable_fst.comp_aemeasurable (ht.forall_aemeasurable n)).prodMk
      (estimate_meas ha n)) ?_
  apply tendstoInMeasure_iff_dist.mpr
  intro ε he
  simpa only [Function.comp_apply,Prod.map_apply,id_eq,dist_zero_right,Prod.norm_def,
    Prod.fst_sub,Prod.snd_sub,sub_self,norm_zero,max_eq_right (norm_nonneg _)] using
    tendstoInMeasure_iff_dist.mp (estimate_close h ha) ε he

theorem window_law (hc : JointContinuous L) (h : Controlled s J Z L G)
    (hg : ∀ n ω, G n ω lo = 0)
    (H : Conditions T j C) (hT : 0 < T) (hj : 0 < j)
    (hr : Measurable r) (hrc : ∀ x, 0 < x → ContinuousAt r x)
    {Q : ProbabilityMeasure Paths} (hm : Marginals C Q)
    (hjnt : TendstoInDistribution (fun n ω ↦ (G n ω, Z n ω)) atTop
      (Prod.map (fun f : Paths ↦ f + penalty T j) id)
      (fun _ ↦ P) ((Q : Measure Paths).prod N)) :
    Law s T j C r J L N :=
  law_of_report hc h (report_transfer H hm hT hj hr hrc hjnt
    (curve_meas s hc) (curve_error hc h hg))

end
end Asymptotics.HuberWindow
end
