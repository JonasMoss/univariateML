module

public import Asymptotics.Families.GB2EdgeOriginal

set_option linter.style.header false

/-! # Finite GB2 likelihood comparison in original units

Every positive physical quadruple is represented by a finite trial,
for any reference endpoint, positive reference rate and data minimum.
On the finite branch a selected chart maximizer therefore maximizes
the original GB2 likelihood over the entire positive parameter space.

## Deviations

The data are indexed in order of standardized log distance, decreasing
in the original observation at a power truth. The minimum parameter
is fixed throughout. No uniqueness of the selected tuple is asserted.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

def positivePhysical (v : Physical) : Prop :=
  0 < v.1 ∧ 0 < v.2.1 ∧ 0 < v.2.2.1 ∧ 0 < v.2.2.2

variable {rev : Bool} {e R μ : ℝ} {n : ℕ}

private theorem trial_of_widths (m D : ℝ) {U K r : ℝ}
    (hu : 0 < U) (hk : 0 < K) (hr : 0 < r) :
    ∃ t : Trial, 0 < t.u ∧ 0 < t.k ∧
      report r (fun _ ↦ 0) (some t) = (D-m,U,K,0,0) := by
  have h := add_pos hu hk
  refine ⟨⟨(U+K)*r,U/(U+K),K/(U+K),(D-m)/(U+K),by positivity,by positivity,
    by positivity,by rw [← add_div,div_self h.ne']⟩,div_pos hu h,div_pos hk h,?_⟩
  simp only [report,Prod.mk.injEq]
  field_simp
  simp

theorem physical_surjective (rev : Bool) (e m : ℝ) (hR : 0 < R) (hn : 0 < n)
    {v : Physical} (hv : positivePhysical v) :
    ∃ r > (0 : ℝ), ∃ t : Trial, 0 < t.u ∧ 0 < t.k ∧
      physicalFit rev e R n (m,report r (fun _ ↦ 0) (some t),r) = v := by
  obtain ⟨a,p,q,b⟩ := v
  obtain ⟨ha,hp,hq,hb⟩ := hv
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  let U := n*R/a
  let P := if rev then q else p
  let Q := if rev then p else q
  have hu : 0 < U := by unfold U; positivity
  have hP : 0 < P := by unfold P; split <;> assumption
  have hQ : 0 < Q := by unfold Q; split <;> assumption
  let r := n*Q/U
  have hr : 0 < r := by unfold r; positivity
  let L := (log b - e) * (n*R)
  obtain ⟨t,ht,ht',he⟩ := trial_of_widths m (signed rev L + U*log (1+P))
    hu (div_pos hu hP) hr
  refine ⟨r,hr,t,ht,ht',?_⟩
  rw [he]
  have h₁ : (n:ℝ)*R/U = a := by unfold U; field_simp
  have h₂ : U/(U/P) = P := by field_simp
  have h₃ : r*U/n = Q := by unfold r; field_simp
  have h₄ : signed rev (signed rev L) = L := by cases rev <;> simp [signed]
  have h₅ : e + L/(n*R) = log b := by unfold L; rw [mul_div_cancel_right₀ _ (by positivity)]; ring
  have hs : shiftLog m (signed rev L + U*log (1+P) - m,U,U/P,0,0) = signed rev L := by
    simp only [shiftLog,h₂]
    ring
  simp only [physicalFit,h₁,h₂,h₃,hs,h₄,h₅,exp_log (show 0 < b from hb)]
  cases rev <;> simp [P,Q]

theorem Best.physical {hn : 0 < n} {y : Fin n → ℝ} {a : Code}
    (ha : Best hn (centered hn y) a) (hR : 0 < R)
    (x : Fin n → ℝ) (hy : ∀ i, y i = distance rev e R μ (x i))
    (hf : finiteBranch (record hn y a).2.1) :
    let v := physicalFit rev e R n (record hn y a)
    positivePhysical v ∧ ∀ p : Physical, positivePhysical p →
      ∑ i, logExcessDensity p μ (x i) ≤ ∑ i, logExcessDensity v μ (x i) := by
  have hr : 0 < a.rate := exp_pos _
  let F := fun t ↦ chartScore (centered hn y) a.rate t -
    chartScore (centered hn y) (n / ∑ i, centered hn y i) none
  unfold record at hf ⊢
  dsimp only at hf ⊢
  cases ht : a.trial with
  | none => simp [finiteBranch,ht,axisFlags,report] at hf
  | some t =>
    have hw := t.pos
    have hu : 0 < t.u := lt_of_le_of_ne t.left (by
      intro hz; simp [finiteBranch,ht,axisFlags,report,← hz] at hf)
    have hk : 0 < t.k := lt_of_le_of_ne t.right (by
      intro hz; simp [finiteBranch,ht,axisFlags,report,← hz] at hf)
    constructor
    · cases rev <;> simp only [positivePhysical,physicalFit,report,Bool.false_eq_true,
        ite_false,ite_true] <;> exact ⟨by positivity,by positivity,by positivity,exp_pos _⟩
    intro p hp
    obtain ⟨r,hr',u,hu',hk',he⟩ := physical_surjective rev e (n*y ⟨0,hn⟩) hR hn hp
    rw [← he]
    have hc := ha.chart r hr' (some u)
    rw [codedScore,ht] at hc
    exact (physical_score hR hn x y hy hr' (fun _ ↦ 0) u hu' hk').trans_le
      ((add_le_add_right hc _).trans_eq (physical_score hR hn x y hy hr F t hu hk).symm)

/-- The finite fit from the selector in `original_global` dominates all
positive tuples on the observations in their original order. -/
theorem Selected.physical {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (hR : 0 < R) (s : IIDSample P (originalLaw rev e R μ))
    {f : Reports} (hs : Selected f) (ha : FiniteOnSuccess f)
    {ω : Ω} (hw : ω ∈ selectedFinite (distances hR s) f n) :
    let v := physicalFit rev e R n (estimate (distances hR s) f n ω)
    positivePhysical v ∧ ∀ p : Physical, positivePhysical p →
      ∑ i : Fin n, logExcessDensity p μ (s.obs i ω) ≤
        ∑ i : Fin n, logExcessDensity v μ (s.obs i ω) := by
  let d := distances hR s
  let y := OrderedArrivals.ordered d n ω
  let σ := Tuple.sort (fun i : Fin n ↦ d.obs i ω)
  have hy : y ∈ attainable n := ha n y hw
  have hn : 0 < n := by
    by_contra h
    simp [attainable,h] at hy
  obtain ⟨a,hb,he⟩ := hs n hn y hy
  change finiteBranch (f n y).2.1 at hw
  rw [he] at hw
  have ht := hb.physical hR (μ := μ) (rev := rev) (e := e)
    (fun i ↦ s.obs (σ i) ω) (fun i ↦ TauCeti.orderStatistic_def i (fun j : Fin n ↦ d.obs j ω)) hw
  have eq (p : Physical) : ∑ i : Fin n, logExcessDensity p μ (s.obs (σ i) ω) =
      ∑ i : Fin n, logExcessDensity p μ (s.obs i ω) :=
    Equiv.sum_comp σ (fun i ↦ logExcessDensity p μ (s.obs i ω))
  simp_rw [eq,← he] at ht
  exact ht

end
end Asymptotics.GB2Edge
end
