module

public import Asymptotics.Families.GB2EdgeSelector
public import Asymptotics.Basic.Empirical
import all Asymptotics.Families.GB2EdgeGlobal

set_option linter.style.header false

/-! # High probability of global attainment at a GB2 exponential edge

On each arrival path the positive chart and the profiled lower
exponential eventually attain their joint maximum. The remaining
orientations then lose strictly to a fixed comparison. Transfer the
measurable event and the selected report to sorted iid samples.

## Deviations

This is asymptotic attainment over the stated standardized competitors.
It allows failures at finite sizes. The choice may be arbitrary on
failure and need not be unique on success.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

/-- The chart contains a global maximizer of the listed closure. -/
def attainable (n : ℕ) : Set (Fin n → ℝ) :=
  if hn : 0 < n then centered hn ⁻¹' success hn else ∅

theorem attainable_measurable (n : ℕ) : MeasurableSet (attainable n) := by
  unfold attainable
  split_ifs with hn
  · exact (centered_continuous hn).measurable (success_measurable hn)
  · exact MeasurableSet.empty

theorem attainable_eventually {x : Path} (h : Arrival (marks x)) :
    ∀ᶠ n in atTop, row n x ∈ attainable n := by
  filter_upwards [chart_attained h,exclude_reverse h,exclude_upper h,eventually_gt_atTop 0]
    with n hw hg hu hn
  let z := fun i : Fin n ↦ excess (marks x) n i
  have hz : centered hn (row n x) = z := by
    funext i
    unfold z centered excess
    rw [eq_div_iff (by positivity),mul_comm]
    exact congrFun (congrArg Prod.snd (ranks_eq x hn)) i
  rw [attainable,dite_eq_left hn,mem_preimage,hz]
  obtain ⟨r,hr,q,hq⟩ := hw
  obtain ⟨a,ha,hp⟩ := code_surjective hr q
  have he : codedScore z a = logLik (marks x) n r q := by
    rw [codedScore,ha,hp]; exact score_eq _ _ _ _
  have hs (i : Fin n) : 0 ≤ z i ∧ z i ≤ z (lastIndex hn) := by
    have hm : Monotone z := fun i j hij ↦ div_le_div_of_nonneg_right
      (depth_mono h.strict h.start n i.isLt j.isLt hij) (Nat.cast_nonneg n)
    have h0 : z ⟨0,hn⟩ = 0 := by simp [z,excess,depth_zero]
    exact ⟨h0.symm.trans_le (hm (Nat.zero_le i)), hm (show i.val ≤ n-1 by omega)⟩
  refine ⟨a,by simp [z,excess,depth_zero],hs,?_,?_,?_⟩
  · intro b
    rw [he,codedScore]
    exact (score_eq _ _ _ _).trans_le (hq b.rate (exp_pos _) b.trial)
  · intro g hrev
    rw [he]
    exact (hg g hrev).le.trans (hq _ one_pos none)
  · intro t ht
    rw [he]
    exact (hu t (z (lastIndex hn)) ht (fun i ↦ (hs i).2)).le.trans (hq _ one_pos none)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The probability of failure of global chart attainment tends to zero. -/
theorem attainment_probability (s : IIDSample P (expMeasure 1)) :
    Tendsto (fun n ↦ P {ω | OrderedArrivals.ordered s n ω ∉ attainable n})
      atTop (𝓝 0) := by
  have ht := tendsto_measure_compl_of_ae_eventually (P := stdExpSpace)
    (G := fun n ↦ row n ⁻¹' attainable n)
    (fun n ↦ row_measurable n (attainable_measurable n))
    (arrival_ae.mono fun _ h ↦ attainable_eventually h)
  exact ht.congr fun n ↦ ((ordered_law s n).measure_mem_eq (attainable_measurable n).compl).symm

abbrev Reports := ∀ n : ℕ, (Fin n → ℝ) → Statistic

/-- On every attainable sorted sample, report any globally winning chart member. -/
def Selected (f : Reports) : Prop :=
  ∀ n (hn : 0 < n) (y : Fin n → ℝ), y ∈ attainable n →
    ∃ a, Best hn (centered hn y) a ∧ f n y = record hn y a

theorem exists_selected : ∃ f : Reports, (∀ n, Measurable (f n)) ∧ Selected f := by
  have hex (n : ℕ) : ∃ f : (Fin n → ℝ) → Statistic, Measurable f ∧
      ∀ (hn : 0 < n) y, y ∈ attainable n →
        ∃ a, Best hn (centered hn y) a ∧ f y = record hn y a := by
    by_cases hn : 0 < n
    · obtain ⟨g,hg,hg'⟩ := select_best hn
      exact ⟨fun y ↦ record hn y (g (centered hn y)),
        (record_measurable hn).comp (measurable_id.prodMk
          (hg.comp (centered_continuous hn).measurable)), fun _ y hy ↦
          ⟨_, hg' _ (by rw [attainable,dite_eq_left hn] at hy; exact hy),rfl⟩⟩
    · exact ⟨fun _ ↦ 0,measurable_const,fun h ↦ False.elim (hn h)⟩
  choose f hm hf using hex
  exact ⟨f,hm,hf⟩

theorem Selected.exact {f : Reports} (hf : Selected f) {x : Path} (h : Arrival (marks x)) :
    ExactFit (fun n ↦ f n ∘ row n) x := by
  apply global_exact h
  filter_upwards [attainable_eventually h] with n hn hn'
  obtain ⟨a,ha,he⟩ := hf n hn' _ hn
  exact Or.inl ⟨a.rate,exp_pos _,a.trial,ha.chart,he⟩

theorem Selected.exact_ae {f : Reports} (hf : Selected f) :
    ∀ᵐ x ∂stdExpSpace, ExactFit (fun n ↦ f n ∘ row n) x :=
  arrival_ae.mono fun _ h ↦ hf.exact h

end
end Asymptotics.GB2Edge
end
