module

public import Asymptotics.Families.CMBAtoms
public import Asymptotics.Lattice.UniformCells
import all Asymptotics.Lattice.Cells
import all Asymptotics.Families.CMBAtoms
import all UnivariateML.Family.Discrete3CMB

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
open UnivariateML.Discrete3CMB

namespace Asymptotics.CMBAtoms

/-- A held dispersion gives a strictly positive uniform lower bound on
the second ratio at each candidate top cell. The bound does not depend
on the candidate size or probability. -/
theorem heldNu_tail_bound {N m : ℕ} (hm : 0 < m) (hN : m < N) (η ν : ℝ) :
    min 1 ((1/4 : ℝ)^ν) * (lawNat N η ν).real {m}^2 ≤
      (lawNat N η ν).real {m-1} * (lawNat N η ν).real {m+1} := by
  let a : Fin (N+1) := ⟨m-1,by omega⟩
  let b : Fin (N+1) := ⟨m,by omega⟩
  let c : Fin (N+1) := ⟨m+1,by omega⟩
  change min 1 ((1/4 : ℝ)^ν) * (lawNat N η ν).real {b.val}^2 ≤
    (lawNat N η ν).real {a.val} * (lawNat N η ν).real {c.val}
  rw [lawNat_mass,lawNat_mass,lawNat_mass]
  let A := (N.choose (m-1):ℝ)
  let B := (N.choose m:ℝ)
  let C := (N.choose (m+1):ℝ)
  have hA : 0 < A := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have hB : 0 < B := Nat.cast_pos.mpr (Nat.choose_pos hN.le)
  have hC : 0 < C := Nat.cast_pos.mpr (Nat.choose_pos hN)
  have h1 : ((m:ℝ)+1)*C = B*((N:ℝ)-m) := by
    have hh := congrArg (fun x : ℕ ↦ (x:ℝ)) (Nat.choose_succ_right_eq N m)
    push_cast [Nat.cast_sub hN.le] at hh
    dsimp [B,C]
    linarith
  have h2 : (m:ℝ)*B = A*((N:ℝ)-m+1) := by
    have hh := congrArg (fun x : ℕ ↦ (x:ℝ)) (Nat.choose_succ_right_eq N (m-1))
    rw [show m-1+1=m by omega] at hh
    push_cast [Nat.cast_sub (by omega : 1≤m),Nat.cast_sub (by omega : m-1≤N)] at hh
    dsimp [A,B]
    linarith
  have hmR : (1:ℝ) ≤ m := by exact_mod_cast hm
  have hNR : (m:ℝ)+1 ≤ N := by exact_mod_cast hN
  let r := A*C/B^2
  have hr : 0 < r := by positivity
  have he : r = ((N:ℝ)-m)/(N-m+1)*((m:ℝ)/(m+1)) := by
    dsimp [r]
    field_simp (discharger := linarith)
    linear_combination A*((N:ℝ)-m+1)*h1 - B*((N:ℝ)-m)*h2
  have hlo : (1/4:ℝ) ≤ r := by
    rw [he]
    have h₁ : (1/2:ℝ) ≤ ((N:ℝ)-m)/(N-m+1) := by
      apply (le_div_iff₀ (by linarith)).2
      linarith
    have h₂ : (1/2:ℝ) ≤ (m:ℝ)/(m+1) := by
      apply (le_div_iff₀ (by positivity)).2
      linarith
    nlinarith [mul_le_mul h₁ h₂ (by norm_num : (0:ℝ) ≤ 1/2) (by positivity : 0 ≤ ((N:ℝ)-m)/(N-m+1))]
  have hhi : r ≤ 1 := by
    rw [he]
    exact mul_le_one₀ (div_le_one (by linarith) |>.2 (by linarith)) (by positivity)
      (div_le_one (by positivity) |>.2 (by linarith))
  have hb : min 1 ((1/4 : ℝ)^ν) ≤ r^ν := by
    by_cases hv : 0 ≤ ν
    · exact (min_le_right _ _).trans (rpow_le_rpow (by norm_num) hlo hv)
    · apply (min_le_left _ _).trans
      simpa using rpow_le_rpow_of_nonpos hr hhi (le_of_not_ge hv)
  have hrel : cellMass N η ν a * cellMass N η ν c =
      r^ν * cellMass N η ν b^2 := by
    unfold cellMass
    have hz : (∑ j : Fin (N+1), weight N η ν j) ≠ 0 :=
      (Finset.sum_pos (fun j _ ↦ by unfold weight; positivity) ⟨0, Finset.mem_univ _⟩).ne'
    field_simp [hz]
    simp only [weight,height,a,b,c]
    rw [← exp_add,← exp_nat_mul,show r^ν = exp (ν*log r) by rw [rpow_def_of_pos hr]; ring,← exp_add]
    congr 1
    change η*((m-1:ℕ):ℝ)+ν*log A+ (η*((m+1:ℕ):ℝ)+ν*log C) = _
    dsimp [r]
    rw [log_div (mul_ne_zero hA.ne' hC.ne') (pow_ne_zero _ hB.ne'),log_mul hA.ne' hC.ne',log_pow]
    push_cast [Nat.cast_sub (by omega : 1≤m)]
    ring
  rw [hrel]
  exact mul_le_mul_of_nonneg_right hb (sq_nonneg _)

theorem lawNat_mass_zero {N k : ℕ} (hk : N < k) (η ν : ℝ) :
    (lawNat N η ν).real {k} = 0 := by
  unfold lawNat
  rw [map_measureReal_apply (by fun_prop : Measurable (Fin.val : Fin (N+1) → ℕ)) (measurableSet_singleton _)]
  rw [show (Fin.val : Fin (N+1) → ℕ) ⁻¹' {k} = ∅ by
    ext j
    simp only [mem_preimage,mem_singleton_iff,mem_empty_iff_false,iff_false]
    have := j.isLt
    omega,measureReal_empty]

theorem support_sum (N : ℕ) (η ν : ℝ) :
    (lawNat N η ν).real (Finset.range (N+1)) = 1 := by
  unfold lawNat
  rw [map_measureReal_apply (by fun_prop : Measurable (Fin.val : Fin (N+1) → ℕ)) (Finset.range _).measurableSet]
  rw [show (Fin.val : Fin (N+1) → ℕ) ⁻¹' (↑(Finset.range (N+1)) : Set ℕ) = univ by
    ext j
    simp [j.isLt]]
  exact probReal_univ

/-- Uniform mass-vector separation of all larger cells when dispersion is
held; size and log odds may otherwise vary without bound. -/
theorem heldNu_larger_size_separation {m : ℕ} (hm : 0 < m) (η ν : ℝ) :
    ∃ δ > 0, ∀ N > m, ∀ t : ℝ, ∃ k ∈ Finset.range (m+1),
      δ ≤ |(lawNat N t ν).real {k}-(lawNat m η ν).real {k}| := by
  let P := lawNat m η ν
  let p := P.real {m}
  let c := min 1 ((1/4:ℝ)^ν)
  have hp : 0 < p := by
    change 0 < (lawNat m η ν).real {(Fin.last m).val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hc : 0 < c := lt_min zero_lt_one (rpow_pos_of_pos (by norm_num) _)
  let δ := min (p/2) (c*p^2/(8*((m:ℝ)+1)))
  have hδ : 0 < δ := lt_min (by positivity) (by positivity)
  refine ⟨δ,hδ,?_⟩
  intro N hN t
  let Q := lawNat N t ν
  by_contra! hn
  have hqm : p/2 < Q.real {m} := by
    have h := (abs_lt.mp (hn m (Finset.mem_range.mpr (by omega)))).1
    have hd := min_le_left (p/2) (c*p^2/(8*((m:ℝ)+1)))
    change -δ < Q.real {m}-p at h
    dsimp [δ] at h
    linarith
  have hrel := heldNu_tail_bound hm hN t ν
  change c*(Q.real {m})^2 ≤ Q.real {m-1} * Q.real {m+1} at hrel
  have hprev : Q.real {m-1} ≤ 1 := measureReal_le_one
  have hq : 0 ≤ Q.real {m+1} := measureReal_nonneg
  have hle := mul_le_mul_of_nonneg_right hprev hq
  have hs : p^2/4 ≤ (Q.real {m})^2 := by
    nlinarith [mul_nonneg (sub_nonneg.mpr hqm.le) (show 0 ≤ Q.real {m}+p/2 by positivity)]
  have hh := mul_le_mul_of_nonneg_left hs hc.le
  have htail : c*p^2/4 ≤ Q.real {m+1} := by linarith
  have hsum : (∑ k ∈ Finset.range (m+1), Q.real {k}) + Q.real {m+1} ≤ 1 := by
    rw [← Finset.sum_range_succ,sum_measureReal_singleton]
    exact measureReal_le_one
  have hdiff : ∑ k ∈ Finset.range (m+1), (P.real {k}-Q.real {k}) ≤ ((m:ℝ)+1)*δ := by
    calc
      _ ≤ ∑ k ∈ Finset.range (m+1), δ := Finset.sum_le_sum fun k hk ↦ by
        have h := (abs_lt.mp (hn k hk)).1
        change -δ < Q.real {k}-P.real {k} at h
        linarith
      _ = _ := by simp
  rw [Finset.sum_sub_distrib,sum_measureReal_singleton,support_sum] at hdiff
  have hδ' : δ ≤ c*p^2/(8*((m:ℝ)+1)) := min_le_right _ _
  have he := (le_div_iff₀ (show 0 < 8*((m:ℝ)+1) by positivity)).mp hδ'
  nlinarith [mul_pos hc (sq_pos_of_pos hp)]

/-- Exact integer size recovery for every positive size at held
dispersion, whether probability is also held or free. -/
theorem heldNu_size_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ j : ℕ, j ≠ m → ∀ t : ℝ,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat j t ν,inferInstance⟩ <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat m η ν,inferInstance⟩ := by
  let μ : ProbabilityMeasure ℕ := ⟨lawNat m η ν,inferInstance⟩
  let F := Finset.range (m+1)
  have hp : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    let z : Fin (m+1) := ⟨k,Finset.mem_range.mp hk⟩
    change 0 < (lawNat m η ν).real {z.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hF : (μ : Measure ℕ).real F = 1 := support_sum m η ν
  obtain ⟨δ,hδ,hsep⟩ := heldNu_larger_size_separation hm η ν
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ j > m, ∃ t : ℝ, q = ⟨lawNat j t ν,inferInstance⟩}
  have hg : ∀ q ∈ C, ∃ k ∈ F, δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}| := by
    rintro q ⟨j,hj,t,rfl⟩
    exact hsep j hj t
  have htail := Lattice.uniform_finite_support_recovery μ s F hp hF C δ hδ hg
  have hocc := Lattice.eventually_full_occupancy s F hp
  have hstay : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ F := by
    rw [ae_all_iff]
    intro i
    rw [(s.law i).ae_iff (p := fun k ↦ k ∈ F) (by fun_prop),ae_iff]
    change (μ : Measure ℕ) (↑F : Set ℕ)ᶜ = 0
    have hz := probReal_compl_eq_one_sub (μ := (μ : Measure ℕ)) F.measurableSet
    rw [hF,sub_self] at hz
    rw [← ENNReal.ofReal_toReal (measure_ne_top _ _),← measureReal_def,hz,ENNReal.ofReal_zero]
  filter_upwards [htail,hocc,hstay] with ω ht ho hs
  filter_upwards [ht,ho] with n ht ho
  intro j hj t
  rcases lt_or_gt_of_ne hj with hj | hj
  · have hpos : 0 < Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) μ :=
      Finset.prod_pos fun i _ ↦ hp _ (hs i)
    obtain ⟨i,hi,he⟩ := ho m (Finset.mem_range.mpr (by omega))
    exact Lattice.missing_atom_excluded _ _ _ hpos m ⟨⟨i,Finset.mem_range.mp hi⟩,he⟩
      (lawNat_mass_zero hj t ν)
  · exact ht _ ⟨j,hj,t,rfl⟩

/-- The held-dispersion size-tail gap is preserved under weak closure,
so it also excludes the growing-size limit laws. -/
theorem heldNu_larger_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ j > m, ∃ t : ℝ, q = ⟨lawNat j t ν,inferInstance⟩},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat m η ν,inferInstance⟩ := by
  let μ : ProbabilityMeasure ℕ := ⟨lawNat m η ν,inferInstance⟩
  let F := Finset.range (m+1)
  have hp : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    let z : Fin (m+1) := ⟨k,Finset.mem_range.mp hk⟩
    change 0 < (lawNat m η ν).real {z.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hF : (μ : Measure ℕ).real F = 1 := support_sum m η ν
  obtain ⟨δ,hδ,hsep⟩ := heldNu_larger_size_separation hm η ν
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ j > m, ∃ t : ℝ, q = ⟨lawNat j t ν,inferInstance⟩}
  let D : Set (ProbabilityMeasure ℕ) := {q | ∃ k ∈ F, δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}|}
  have hcont (k : ℕ) : Continuous (fun q : ProbabilityMeasure ℕ ↦ (q : Measure ℕ).real {k}) := by
    apply continuous_iff_continuousAt.mpr
    intro q
    exact NNReal.continuous_coe.continuousAt.tendsto.comp
      (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ := q) tendsto_id
        (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({k}:Set ℕ)))
  have hD : IsClosed D := by
    have hEq : D = ⋃ k ∈ F, {q : ProbabilityMeasure ℕ | δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}|} := by
      ext q
      simp [D]
    rw [hEq]
    exact F.finite_toSet.isClosed_biUnion fun k _ ↦ isClosed_le continuous_const ((hcont k).sub continuous_const).abs
  have hsub : C ⊆ D := by
    rintro q ⟨j,hj,t,rfl⟩
    exact hsep j hj t
  exact Lattice.uniform_finite_support_recovery μ s F hp hF (closure C) δ hδ (closure_minimal hsub hD)

/-- A held-probability exposed equal-height pair has a genuine
one-dimensional leakage chart, with its conditional mixture ratio
unchanged for every finite dispersion. -/
theorem heldPair_chart {N : ℕ} (hN : 2≤N) (η : ℝ)
    (a b : Fin (N+1)) (hab : a≠b) (hh : height N a = height N b)
    (sign : ℝ) (hneg : ∀ j, j≠a → j≠b → sign*(height N j-height N a)<0) :
    let p := Real.exp (η*b.val)/(Real.exp (η*a.val)+Real.exp (η*b.val))
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ ν,
      (lawNat N η ν).real {a.val} = (1-l)*(1-p) ∧
      (lawNat N η ν).real {b.val} = (1-l)*p := by
  classical
  intro p
  let F : Finset (Fin (N+1)) := {a,b}
  let base := fun j : Fin (N+1) ↦ η*j.val
  let slope := fun j : Fin (N+1) ↦ sign*(height N j-height N a)
  have hzero : ∀ j ∈ F, slope j=0 := by
    intro j hj
    simp only [F,Finset.mem_insert,Finset.mem_singleton] at hj
    rcases hj with rfl | rfl <;> simp [slope,hh]
  have hneg' : ∀ j ∉ F, slope j<0 := by
    intro j hj
    simp only [F,Finset.mem_insert,Finset.mem_singleton,not_or] at hj
    exact hneg j hj.1 hj.2
  have hrel (t : ℝ) (j : Fin (N+1)) :
      rayMass base slope t j = cellMass N η (t*sign) j := by
    have hw (k : Fin (N+1)) :
      Real.exp (base k+t*slope k) = Real.exp (-t*sign*height N a)*weight N η (t*sign) k := by
      rw [weight,← Real.exp_add]
      congr 1
      dsimp [base,slope]
      ring
    unfold rayMass cellMass
    simp_rw [hw,← Finset.mul_sum]
    exact mul_div_mul_left _ _ (Real.exp_pos _).ne'
  have hd : (∑ j ∈ F, Real.exp (base j)) = Real.exp (η*a.val)+Real.exp (η*b.val) := by
    simp [F,Finset.sum_insert,hab,base]
  have ha := exposed_mass base slope F a (by simp [F]) hzero hneg'
  have hb := exposed_mass base slope F b (by simp [F]) hzero hneg'
  rw [hd] at ha hb
  simp_rw [hrel] at ha hb
  let f : ℝ → ℝ := fun ν ↦ cellMass N η ν a+cellMass N η ν b
  have ht : Tendsto (fun t : ℝ ↦ f (t*sign)) atTop (𝓝 1) := by
    have he : Real.exp (base a)/(Real.exp (η*a.val)+Real.exp (η*b.val))+
      Real.exp (base b)/(Real.exp (η*a.val)+Real.exp (η*b.val))=1 := by
      dsimp [base]
      rw [← add_div,div_self]
      positivity
    rw [← he]
    exact ha.add hb
  obtain ⟨j,hja,hjb⟩ := pair_proper hN a b
  have hf_lt (ν : ℝ) : f ν<1 := by
    have hsum : f ν+cellMass N η ν j ≤ 1 := by
      unfold f
      rw [← cellMass_sum N η ν,← Finset.sum_pair hab,add_comm,← Finset.sum_insert
        (show j∉F by simp [F,hja,hjb])]
      exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun k _ _ ↦ (cellMass_pos _ _ _ _).le)
    linarith [cellMass_pos N η ν j]
  have hf : Continuous f := by
    unfold f cellMass weight
    have hc (k : Fin (N+1)) : Continuous (fun ν : ℝ ↦ Real.exp (η*k.val+ν*height N k) /
        ∑ j : Fin (N+1), Real.exp (η*j.val+ν*height N j)) := by
      apply Continuous.div (by fun_prop) (by fun_prop)
      intro ν
      exact (Finset.sum_pos (fun j _ ↦ Real.exp_pos _) ⟨0,Finset.mem_univ _⟩).ne'
    exact (hc a).add (hc b)
  have hsup : IsLUB (range f) 1 := by
    refine ⟨?_,?_⟩
    · rintro _ ⟨ν,rfl⟩
      exact (hf_lt ν).le
    · intro M hM
      exact le_of_tendsto ht (Eventually.of_forall fun t ↦ hM ⟨t*sign,rfl⟩)
  refine ⟨1-f 0,sub_pos.mpr (hf_lt 0),?_⟩
  intro l hl
  obtain ⟨ν,hν⟩ := Lattice.leakage_chart_of_sup f hf hsup 0 (hf_lt 0) l hl
  have hratio : cellMass N η ν a*Real.exp (η*b.val) =
      cellMass N η ν b*Real.exp (η*a.val) := by
    unfold cellMass
    rw [div_mul_eq_mul_div,div_mul_eq_mul_div,weight,weight,hh,← Real.exp_add,← Real.exp_add]
    congr 2 <;> ring
  have hpden : 0 < Real.exp (η*a.val)+Real.exp (η*b.val) := by positivity
  have hsum : cellMass N η ν a+cellMass N η ν b=1-l := hν
  refine ⟨ν,?_ ,?_⟩
  · rw [lawNat_mass]
    dsimp [p]
    apply (mul_right_cancel₀ hpden.ne')
    field_simp
    nlinarith only [hratio,hsum,congrArg (fun q : ℝ ↦ q*Real.exp (η*a.val)) hsum]
  · rw [lawNat_mass]
    dsimp [p]
    apply (mul_right_cancel₀ hpden.ne')
    field_simp
    nlinarith only [hratio,hsum,congrArg (fun q : ℝ ↦ q*Real.exp (η*b.val)) hsum]

/-- Held probability, fixed size, endpoint mixture. -/
theorem heldEndpoint_chart {N : ℕ} (hN : 2≤N) (η : ℝ) :
    let p := Real.exp (η*N)/(1+Real.exp (η*N))
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ ν,
      (lawNat N η ν).real {0} = (1-l)*(1-p) ∧
      (lawNat N η ν).real {N} = (1-l)*p := by
  have hab : (0:Fin (N+1))≠Fin.last N := by
    intro h
    have he := congrArg Fin.val h
    simp at he
    omega
  have hh : height N 0 = height N (Fin.last N) := by simp [height]
  have hneg (j : Fin (N+1)) (hja : j≠0) (hjb : j≠Fin.last N) :
      (-1:ℝ)*(height N j-height N 0)<0 := by
    have hchoose : 1<N.choose j.val := by
      have hp := Nat.choose_pos (Nat.le_of_lt_succ j.isLt)
      by_contra! h
      rcases Nat.choose_eq_one_iff.mp (show N.choose j.val=1 by omega) with he|he
      · exact hja (Fin.ext he)
      · exact hjb (Fin.ext he.symm)
    have hlog := Real.log_pos (show 1<(N.choose j.val:ℝ) by exact_mod_cast hchoose)
    simp only [height,Fin.val_zero,Nat.choose_zero_right,Nat.cast_one,Real.log_one,sub_zero]
    linarith
  simpa using heldPair_chart hN η 0 (Fin.last N) hab hh (-1) hneg

/-- Held probability, odd fixed size, central adjacent mixture. -/
theorem heldCenter_chart {N c : ℕ} (hN : N=2*c+1) (hc : 0<c) (η : ℝ) :
    let p := Real.exp (η*(c+1:ℕ))/(Real.exp (η*c)+Real.exp (η*(c+1:ℕ)))
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ ν,
      (lawNat N η ν).real {c} = (1-l)*(1-p) ∧
      (lawNat N η ν).real {c+1} = (1-l)*p := by
  let a : Fin (N+1) := ⟨c,by omega⟩
  let b : Fin (N+1) := ⟨c+1,by omega⟩
  have hab : a≠b := by
    intro he
    have h := congrArg Fin.val he
    change c=c+1 at h
    omega
  have h₀ : edgeSlope N c = 0 := by
    have he : N-c=c+1 := by omega
    simp [edgeSlope,he,Nat.cast_add]
  have he (k : Fin (N+1)) : edgeExposure N c k=height N k-height N a := by
    simp [edgeExposure,h₀,a,height]
  have hh : height N a=height N b := by
    have h := (edgeExposure_sign (show c<N by omega) b).2.mpr (Or.inr rfl)
    rw [he,sub_eq_zero] at h
    exact h.symm
  have hneg (j : Fin (N+1)) (ha : j≠a) (hb : j≠b) :
      (1:ℝ)*(height N j-height N a)<0 := by
    have h := edgeExposure_neg (show c<N by omega) (k := j) (by
      rintro (h|h)
      · exact ha (Fin.ext h)
      · exact hb (Fin.ext h))
    rw [he] at h
    simpa using h
  exact heldPair_chart (by omega) η a b hab hh 1 hneg

end Asymptotics.CMBAtoms
end
