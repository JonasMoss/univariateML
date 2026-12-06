module

public import Asymptotics.Families.CMBFreeCells2
import all Asymptotics.Families.CMBAtoms

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open UnivariateML.Discrete3CMB

namespace Asymptotics.CMBAtoms

/-- The three first log masses recover the two natural coordinates
at any size at least two. This controls every fixed-size shape escape. -/
noncomputable def recoverNatural (m : ℕ) (z : ℝ × ℝ × ℝ) : ℝ × ℝ :=
  let ν := (2*log z.2.1-log z.1-log z.2.2) /
    (2*log (m:ℝ)-log (m.choose 2:ℝ))
  (log z.2.1-log z.1-ν*log (m:ℝ),ν)

noncomputable def firstMasses (m : ℕ) (η ν : ℝ) : ℝ × ℝ × ℝ :=
  ((lawNat m η ν).real {0},(lawNat m η ν).real {1},(lawNat m η ν).real {2})

theorem recoverNatural_identity {m : ℕ} (hm : 2≤m) (η ν : ℝ) :
    recoverNatural m (firstMasses m η ν)=(η,ν) := by
  let a : Fin (m+1) := ⟨0,by omega⟩
  let b : Fin (m+1) := ⟨1,by omega⟩
  let c : Fin (m+1) := ⟨2,by omega⟩
  let Z := ∑ j : Fin (m+1), weight m η ν j
  have hZ : 0<Z := Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨0,Finset.mem_univ _⟩
  have hmR : 0<(m:ℝ) := by exact_mod_cast (show 0<m by omega)
  have hc : 0<(m.choose 2:ℝ) := by exact_mod_cast Nat.choose_pos hm
  have hch : 2*(m.choose 2:ℝ)=(m:ℝ)*((m:ℝ)-1) := by
    have he := congrArg (fun k : ℕ ↦ (k:ℝ)) (Nat.choose_succ_right_eq m 1)
    simp only [Nat.cast_mul,Nat.cast_add,Nat.cast_one,Nat.choose_one_right,
      Nat.cast_sub (show 1≤m by omega)] at he
    linarith
  have hden : 0<2*log (m:ℝ)-log (m.choose 2:ℝ) := by
    have hl : log ((m:ℝ)^2) = 2*log (m:ℝ) := by norm_num [log_pow]
    rw [← hl]
    exact sub_pos.mpr (log_lt_log hc (by nlinarith))
  have he (k : Fin (m+1)) : log ((lawNat m η ν).real {k.val}) =
      η*k.val+ν*height m k-log Z := by
    rw [lawNat_mass]
    unfold cellMass
    change log (weight m η ν k / Z) = _
    rw [weight,log_div (exp_pos _).ne' hZ.ne',log_exp]
  unfold recoverNatural firstMasses
  change (log ((lawNat m η ν).real {b.val})-log ((lawNat m η ν).real {a.val})-
      ((2*log ((lawNat m η ν).real {b.val})-log ((lawNat m η ν).real {a.val})-
        log ((lawNat m η ν).real {c.val}))/(2*log (m:ℝ)-log (m.choose 2:ℝ)))*log (m:ℝ),
      (2*log ((lawNat m η ν).real {b.val})-log ((lawNat m η ν).real {a.val})-
        log ((lawNat m η ν).real {c.val}))/(2*log (m:ℝ)-log (m.choose 2:ℝ))) = _
  rw [he a,he b,he c]
  simp only [a,b,c,height,Nat.choose_zero_right,Nat.choose_one_right,Nat.cast_one,Nat.cast_zero,
    Nat.cast_ofNat,log_one,mul_zero,mul_one,add_zero,zero_add]
  apply Prod.ext <;> dsimp <;> field_simp [hden.ne',show log (m:ℝ)*2-log (m.choose 2:ℝ) ≠ 0 by linarith] <;> ring

theorem recoverNatural_continuousAt {m : ℕ} (hm : 2≤m) (η ν : ℝ) :
    ContinuousAt (recoverNatural m) (firstMasses m η ν) := by
  let a : Fin (m+1) := ⟨0,by omega⟩
  let b : Fin (m+1) := ⟨1,by omega⟩
  let c : Fin (m+1) := ⟨2,by omega⟩
  have hpos (k : Fin (m+1)) : 0<(lawNat m η ν).real {k.val} := by
    rw [lawNat_mass]; exact cellMass_pos _ _ _ _
  have h0 : (firstMasses m η ν).1≠0 := (hpos a).ne'
  have h1 : (firstMasses m η ν).2.1≠0 := (hpos b).ne'
  have h2 : (firstMasses m η ν).2.2≠0 := (hpos c).ne'
  unfold recoverNatural
  fun_prop (disch := assumption)

/-- The natural-coordinate escapes at fixed size have a uniform gap
from the positive truth. -/
theorem fixed_size_natural_separation {m : ℕ} (hm : 2≤m) (η ν : ℝ)
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ t v : ℝ, ε≤dist (t,v) (η,ν) →
      ∃ k∈Finset.range (m+1), δ≤|(lawNat m t v).real {k}-(lawNat m η ν).real {k}| := by
  obtain ⟨δ,hδ,h⟩ := Metric.continuousAt_iff.mp (recoverNatural_continuousAt hm η ν) ε hε
  refine ⟨δ,hδ,?_⟩
  intro t v hdist
  by_contra! hn
  have he : dist (firstMasses m t v) (firstMasses m η ν)<δ := by
    simp only [firstMasses,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨hn 0 (Finset.mem_range.mpr (by omega)),hn 1 (Finset.mem_range.mpr (by omega)),
      hn 2 (Finset.mem_range.mpr (by omega))⟩
  have hh := h he
  rw [recoverNatural_identity hm t v,recoverNatural_identity hm η ν] at hh
  exact hdist.not_gt hh

theorem fixed_size_escape_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 2≤m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν))
    {ε : ℝ} (hε : 0<ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure {q : ProbabilityMeasure ℕ |
      ∃ t v : ℝ, ε≤dist (t,v) (η,ν) ∧ q=⟨lawNat m t v,inferInstance⟩},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat m η ν,inferInstance⟩ := by
  let μ : ProbabilityMeasure ℕ := ⟨lawNat m η ν,inferInstance⟩
  let F := Finset.range (m+1)
  have hp : ∀ k∈F, 0<(μ:Measure ℕ).real {k} := by
    intro k hk
    let z : Fin (m+1) := ⟨k,Finset.mem_range.mp hk⟩
    change 0<(lawNat m η ν).real {z.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hF : (μ:Measure ℕ).real F=1 := support_sum m η ν
  obtain ⟨δ,hδ,hsep⟩ := fixed_size_natural_separation hm η ν hε
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ t v : ℝ, ε≤dist (t,v) (η,ν) ∧ q=⟨lawNat m t v,inferInstance⟩}
  let D : Set (ProbabilityMeasure ℕ) := {q | ∃ k∈F, δ≤|(q:Measure ℕ).real {k}-(μ:Measure ℕ).real {k}|}
  have hcont (k : ℕ) : Continuous (fun q : ProbabilityMeasure ℕ ↦ (q:Measure ℕ).real {k}) := by
    apply continuous_iff_continuousAt.mpr
    intro q
    exact NNReal.continuous_coe.continuousAt.tendsto.comp
      (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ := q) tendsto_id
        (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({k}:Set ℕ)))
  have hD : IsClosed D := by
    have hEq : D=⋃ k∈F, {q : ProbabilityMeasure ℕ | δ≤|(q:Measure ℕ).real {k}-(μ:Measure ℕ).real {k}|} := by
      ext q; simp [D]
    rw [hEq]
    exact F.finite_toSet.isClosed_biUnion fun k _ ↦ isClosed_le continuous_const ((hcont k).sub continuous_const).abs
  have hsub : C⊆D := by
    rintro q ⟨t,v,he,rfl⟩
    exact hsep t v he
  exact Lattice.uniform_finite_support_recovery μ s F hp hF (closure C) δ hδ (closure_minimal hsub hD)

end Asymptotics.CMBAtoms
end
