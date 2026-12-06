module

public import Asymptotics.Lattice.TwoPoint
public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Cells
import all Asymptotics.Lattice.Leakage

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval NNReal

namespace Asymptotics.Lattice

variable {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A] [Countable A]
  [MetricSpace A] [BorelSpace A] [DiscreteTopology A]

/-- A genuine two-cell leakage chart implies weak closure membership
of the normalized pair, without needing a separate parameter ray. -/
theorem fixed_pair_mem_closure_of_chart (C : Set (ProbabilityMeasure A))
    (a b : A) (hab : a≠b) (p : I)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q : Measure A).real {a}=(1-l)*(1-(p:ℝ)) ∧
      (q : Measure A).real {b}=(1-l)*(p:ℝ)) :
    pairLaw a b p∈closure C := by
  classical
  obtain ⟨ε,hε,hchart⟩ := hchart
  let l (n : ℕ) := ε/((n:ℝ)+2)
  have hl (n : ℕ) : l n∈Ioo 0 ε := by
    refine ⟨by dsimp [l]; positivity,?_⟩
    dsimp [l]
    apply (div_lt_iff₀ (show 0<(n:ℝ)+2 by positivity)).2
    nlinarith [mul_nonneg hε.le (Nat.cast_nonneg n)]
  choose q hq ha hb using fun n ↦ hchart (l n) (hl n)
  have ht : Tendsto l atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_atTop_add_const_right atTop 2 (tendsto_natCast_atTop_atTop (R := ℝ)))
  apply pair_mem_closure_of_mass_limits (l := atTop) C a b hab p q
  · exact Eventually.of_forall hq
  · simpa only [ha,sub_zero,one_mul] using
      (tendsto_const_nhds (x := (1:ℝ))).sub ht |>.mul_const (1-(p:ℝ))
  · simpa only [hb,sub_zero,one_mul] using
      (tendsto_const_nhds (x := (1:ℝ))).sub ht |>.mul_const (p:ℝ)

/-- A fixed conditional pair ratio persists on weak closure. Unlike
free pair saturation, it requires the supplied mixture weight. -/
theorem fixed_pair_closure_argmax (C : Set (ProbabilityMeasure A))
    (a b : A) (hab : a≠b) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (hpair : pairLaw a b p∈closure C)
    (hratio : ∀ q∈C, (q : Measure A).real {a}*(p:ℝ) =
      (q : Measure A).real {b}*(1-(p:ℝ)))
    {n : ℕ} (hn : 0<n) (x : Fin n→A) (hx : ∀ i, x i=a ∨ x i=b) :
    ∀ q∈closure C, IsMaxOn (massLikelihood x) (closure C) q ↔ q=pairLaw a b p := by
  classical
  let μ := pairLaw a b p
  have hcont (a : A) : Continuous (fun q : ProbabilityMeasure A ↦ (q : Measure A).real {a}) := by
    apply continuous_iff_continuousAt.mpr
    intro q
    exact NNReal.continuous_coe.continuousAt.tendsto.comp
      (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ := q) tendsto_id
        (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({a}:Set A)))
  have heq (q : ProbabilityMeasure A) (hq : q∈closure C) :
      (q : Measure A).real {a}*(p:ℝ)=(q : Measure A).real {b}*(1-(p:ℝ)) :=
    closure_minimal (fun q hq ↦ hratio q hq)
      (isClosed_eq ((hcont a).mul continuous_const) ((hcont b).mul continuous_const)) hq
  have hstrict (q : ProbabilityMeasure A) (hq : q∈closure C) (hne : q≠μ) :
      massLikelihood x q<massLikelihood x μ := by
    let F : Finset A := {a,b}
    have hF : (μ : Measure A).real F=1 := by
      rw [← sum_measureReal_singleton]
      change ∑ k∈F, (pairLaw a b p : Measure A).real {k}=1
      rw [show F={a,b} from rfl,Finset.sum_insert (by simp [hab]),Finset.sum_singleton,
        pairLaw_mass_a a b hab,pairLaw_mass_b a b hab]
      ring
    have hsum : (q : Measure A).real {a}+(q : Measure A).real {b}≤1 := by
      rw [← measureReal_union (by simpa using hab : Disjoint ({a}:Set A) {b}) (measurableSet_singleton _)]
      exact measureReal_le_one
    have hsum' : (q : Measure A).real {a}+(q : Measure A).real {b}<1 := by
      refine lt_of_le_of_ne hsum ?_
      intro he
      apply hne
      have ha : (q : Measure A).real {a}=1-(p:ℝ) := by
        nlinarith [heq q hq,congrArg (fun u : ℝ ↦ u*(1-(p:ℝ))) he]
      have hb : (q : Measure A).real {b}=(p:ℝ) := by linarith
      apply (finite_support_identifies_law μ q F hF ?_).symm
      intro k hk
      have hk' : k=a ∨ k=b := by simpa [F] using hk
      rcases hk' with hk'|hk'
      · rw [hk',pairLaw_mass_a a b hab,ha]
      · rw [hk',pairLaw_mass_b a b hab,hb]
    have ha : (q : Measure A).real {a}<1-(p:ℝ) := by
      have h := mul_lt_mul_of_pos_right hsum' (sub_pos.mpr hp.2)
      nlinarith [heq q hq]
    have hb : (q : Measure A).real {b}<(p:ℝ) := by
      have h := mul_lt_mul_of_pos_right hsum' hp.1
      nlinarith [heq q hq]
    unfold massLikelihood
    have hμpos (i : Fin n) : 0 < (μ : Measure A).real {x i} := by
      rcases hx i with hi|hi
      · rw [hi,pairLaw_mass_a a b hab]; exact sub_pos.mpr hp.2
      · rw [hi,pairLaw_mass_b a b hab]; exact hp.1
    by_cases hqpos : ∀ i : Fin n, 0<(q:Measure A).real {x i}
    · apply Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ hqpos i)
      · intro i _
        rcases hx i with he|he
        · rw [he,pairLaw_mass_a a b hab]; exact ha
        · rw [he,pairLaw_mass_b a b hab]; exact hb
      · exact ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    · push Not at hqpos
      obtain ⟨i,hi⟩ := hqpos
      rw [Finset.prod_eq_zero (Finset.mem_univ i) (le_antisymm hi measureReal_nonneg)]
      exact Finset.prod_pos fun i _ ↦ hμpos i
  intro q hq
  constructor
  · intro h
    by_contra hne
    exact (hstrict q hq hne).not_ge (h hpair)
  · rintro rfl q hq
    by_cases he : q=μ
    · change massLikelihood x q≤massLikelihood x μ
      rw [he]
    · exact (hstrict q hq he).le

/-- Every positive intensity has actual nearby distributions in the
model with the stated fixed conditional mixture, and the leakage count
converges to Poisson(h). This is a marginal marked-count result, not
a claim of joint Gaussian/Poisson independence. -/
theorem fixed_pair_chart_experiment (C : Set (ProbabilityMeasure A))
    (a b : A) (hab : a≠b) (p : I) (h : ℝ≥0) (hh : 0<h)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q : Measure A).real {a}=(1-l)*(1-(p:ℝ)) ∧
      (q : Measure A).real {b}=(1-l)*(p:ℝ)) :
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          escapeMark ({a,b}:Set A) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) := by
  classical
  obtain ⟨ε,hε,hchart⟩ := hchart
  let l (n : ℕ) := min (ε/2) ((h:ℝ)/((n:ℝ)+1))
  have hl (n : ℕ) : l n∈Ioo 0 ε := by
    refine ⟨lt_min (by positivity) (div_pos (by exact_mod_cast hh) (by positivity)),?_⟩
    exact (min_le_left _ _).trans_lt (by linarith)
  choose q hq ha hb using fun n ↦ hchart (l n) (hl n)
  have ht : Tendsto (fun n : ℕ ↦ (h:ℝ)/((n:ℝ)+1)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_atTop_add_const_right atTop 1 (tendsto_natCast_atTop_atTop (R := ℝ)))
  have ht' : Tendsto (fun n : ℕ ↦ (n:ℝ)*l n) atTop (𝓝 (h:ℝ)) := by
    have hr : Tendsto (fun n : ℕ ↦ (n:ℝ)/(1+(n:ℝ))) atTop (𝓝 1) := by
      simpa using tendsto_add_mul_div_add_mul_atTop_nhds (0:ℝ) 1 1 one_ne_zero
    have h' := hr.const_mul (h:ℝ)
    simp only [mul_one] at h'
    apply h'.congr'
    filter_upwards [ht.eventually (Iio_mem_nhds (show 0<ε/2 by positivity))] with n hn
    dsimp [l]
    rw [min_eq_right hn.le]
    ring
  refine ⟨q,hq,?_⟩
  intro Ω _ P _ s
  apply escapeCount_limit s (by simp : MeasurableSet ({a,b}:Set A)) h
  convert ht' using 1
  funext n
  change (n:ℝ)*(q n:Measure A).real (({a,b}:Set A)ᶜ) = _
  rw [probReal_compl_eq_one_sub (by simp),show ({a,b}:Set A)={a}∪{b} by ext x; simp [or_comm],
    measureReal_union (by simpa using hab) (measurableSet_singleton _),ha,hb]
  ring

end Asymptotics.Lattice
end
