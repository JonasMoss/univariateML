module

public import Asymptotics.Families.CMBCells2
public import Asymptotics.Families.CMBBinary
public import Asymptotics.ExpFamily.Families.Cmb
public import Asymptotics.ExpFamily.DataTransform
import all Asymptotics.ExpFamily.Families.Cmb
import all Asymptotics.Families.CMBAtoms
import all Asymptotics.Lattice.Cells
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
open UnivariateML.Discrete3CMB

namespace Asymptotics.CMBAtoms

/-- The first second odds ratio is at most (1/2)^nu for nonnegative
dispersion. Three positive truth cells prevent dispersion escaping
to positive infinity in a competing larger size. -/
theorem first_ratio_upper {N : ℕ} (hN : 2≤N) (η ν : ℝ) (hν : 0≤ν) :
    (lawNat N η ν).real {0}*(lawNat N η ν).real {2} ≤
      (1/2:ℝ)^ν*((lawNat N η ν).real {1})^2 := by
  let a : Fin (N+1) := ⟨0,by omega⟩
  let b : Fin (N+1) := ⟨1,by omega⟩
  let c : Fin (N+1) := ⟨2,by omega⟩
  change (lawNat N η ν).real {a.val}*(lawNat N η ν).real {c.val} ≤
      (1/2:ℝ)^ν*((lawNat N η ν).real {b.val})^2
  rw [lawNat_mass,lawNat_mass,lawNat_mass]
  have hn : 0<(N:ℝ) := by exact_mod_cast (show 0<N by omega)
  have hc : 0<(N.choose 2:ℝ) := by exact_mod_cast Nat.choose_pos hN
  have hch : 2*(N.choose 2:ℝ) = (N:ℝ)*((N:ℝ)-1) := by
    have he := congrArg (fun j : ℕ ↦ (j:ℝ)) (Nat.choose_succ_right_eq N 1)
    simp only [Nat.cast_mul,Nat.cast_add,Nat.cast_one,Nat.choose_one_right,
      Nat.cast_sub (show 1≤N by omega)] at he
    linarith
  let r := (N.choose 2:ℝ)/(N:ℝ)^2
  have hr : 0<r := by positivity
  have hhi : r≤1/2 := by
    apply (div_le_iff₀ (sq_pos_of_pos hn)).2
    nlinarith
  have hrel : cellMass N η ν a*cellMass N η ν c =
      r^ν*cellMass N η ν b^2 := by
    unfold cellMass
    have hz : (∑ j : Fin (N+1), weight N η ν j) ≠ 0 :=
      (Finset.sum_pos (fun j _ ↦ by unfold weight; positivity) ⟨0,Finset.mem_univ _⟩).ne'
    field_simp [hz]
    simp only [a,b,c,weight,height,Nat.choose_zero_right,Nat.choose_one_right,
      Nat.cast_one,Nat.cast_zero,Nat.cast_ofNat,log_one,mul_zero,add_zero,zero_add,exp_zero,one_mul]
    rw [← exp_nat_mul,show r^ν=exp (ν*log r) by rw [rpow_def_of_pos hr]; ring,← exp_add]
    congr 1
    dsimp [r]
    rw [log_div hc.ne' (pow_ne_zero _ hn.ne'),log_pow]
    ring
  rw [hrel]
  exact mul_le_mul_of_nonneg_right (rpow_le_rpow hr.le hhi hν) (sq_nonneg _)

/-- For regular size >=2, free dispersion is controlled by the first
three masses and larger sizes have a uniform finite mass-vector gap. -/
theorem freeNu_larger_size_separation {m : ℕ} (hm : 2≤m) (η ν : ℝ) :
    ∃ δ>0, ∀ N>m, ∀ t v : ℝ, ∃ k∈Finset.range (m+1),
      δ≤|(lawNat N t v).real {k}-(lawNat m η ν).real {k}| := by
  let P := lawNat m η ν
  let p := P.real {m}
  let p₀ := P.real {0}
  let p₂ := P.real {2}
  have hp : 0<p := by
    change 0<(lawNat m η ν).real {(Fin.last m).val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hp₀ : 0<p₀ := by
    change 0<(lawNat m η ν).real {(0:Fin (m+1)).val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hp₂ : 0<p₂ := by
    let k : Fin (m+1) := ⟨2,by omega⟩
    change 0<(lawNat m η ν).real {k.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have ht := tendsto_rpow_atTop_of_base_lt_one (1/2:ℝ) (by norm_num) (by norm_num)
  obtain ⟨M,hM,hsmall⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (ht.eventually (Iio_mem_nhds (show 0<p₀*p₂/4 by positivity)))).exists
  let C := min 1 ((1/4:ℝ)^M)
  have hc : 0<C := lt_min zero_lt_one (rpow_pos_of_pos (by norm_num) _)
  let δ := min (p₀/2) (min (p₂/2) (min (p/2) (C*p^2/(8*((m:ℝ)+1)))))
  have hδ : 0<δ := lt_min (by positivity) (lt_min (by positivity) (lt_min (by positivity) (by positivity)))
  have hδ0 : δ≤p₀/2 := min_le_left _ _
  have hδ2 : δ≤p₂/2 := (min_le_right _ _).trans (min_le_left _ _)
  have hδm : δ≤p/2 := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hδc : δ≤C*p^2/(8*((m:ℝ)+1)) :=
    (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))
  refine ⟨δ,hδ,?_⟩
  intro N hN t v
  let Q := lawNat N t v
  by_contra! hn
  have hqm : p/2<Q.real {m} := by
    have h := (abs_lt.mp (hn m (Finset.mem_range.mpr (by omega)))).1
    change -δ<Q.real {m}-p at h
    linarith
  have hq0 : p₀/2<Q.real {0} := by
    have h := (abs_lt.mp (hn 0 (Finset.mem_range.mpr (by omega)))).1
    change -δ<Q.real {0}-p₀ at h
    linarith
  have hq2 : p₂/2<Q.real {2} := by
    have h := (abs_lt.mp (hn 2 (Finset.mem_range.mpr (by omega)))).1
    change -δ<Q.real {2}-p₂ at h
    linarith
  have hv : v≤M := by
    by_contra! h
    have hν : 0≤v := hM.le.trans h.le
    have hrel := first_ratio_upper (show 2≤N by omega) t v hν
    change Q.real {0}*Q.real {2} ≤ (1/2:ℝ)^v*(Q.real {1})^2 at hrel
    have hq1 : Q.real {1}≤1 := measureReal_le_one
    have hsq : (Q.real {1})^2≤1 := by nlinarith [measureReal_nonneg (μ := Q) (s := ({1}:Set ℕ))]
    have hbound : (1/2:ℝ)^v≤(1/2:ℝ)^M :=
      rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num) h.le
    have hprod := mul_le_mul hbound hsq (sq_nonneg _) (rpow_nonneg (by norm_num) _)
    have hlower := mul_le_mul hq0.le hq2.le (by positivity : 0≤p₂/2) (by linarith : 0≤Q.real {0})
    nlinarith
  have hC : C≤min 1 ((1/4:ℝ)^v) := by
    apply le_min
    · exact min_le_left _ _
    · exact (min_le_right _ _).trans
        (rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num) hv)
  have hrel := heldNu_tail_bound (show 0<m by omega) hN t v
  change min 1 ((1/4:ℝ)^v)*(Q.real {m})^2≤Q.real {m-1}*Q.real {m+1} at hrel
  have hc_rel := (mul_le_mul_of_nonneg_right hC (sq_nonneg (Q.real {m}))).trans hrel
  have hprev : Q.real {m-1}≤1 := measureReal_le_one
  have hq : 0≤Q.real {m+1} := measureReal_nonneg
  have hle := mul_le_mul_of_nonneg_right hprev hq
  have hs : p^2/4≤(Q.real {m})^2 := by
    nlinarith [mul_nonneg (sub_nonneg.mpr hqm.le) (show 0≤Q.real {m}+p/2 by positivity)]
  have hh := mul_le_mul_of_nonneg_left hs hc.le
  have htail : C*p^2/4≤Q.real {m+1} := by linarith
  have hsum : (∑ k∈Finset.range (m+1), Q.real {k})+Q.real {m+1}≤1 := by
    rw [← Finset.sum_range_succ,sum_measureReal_singleton]
    exact measureReal_le_one
  have hdiff : ∑ k∈Finset.range (m+1), (P.real {k}-Q.real {k})≤((m:ℝ)+1)*δ := by
    calc
      _ ≤ ∑ k∈Finset.range (m+1), δ := Finset.sum_le_sum fun k hk ↦ by
        have h := (abs_lt.mp (hn k hk)).1
        change -δ<Q.real {k}-P.real {k} at h
        linarith
      _ = _ := by simp
  rw [Finset.sum_sub_distrib,sum_measureReal_singleton,support_sum] at hdiff
  have he := (le_div_iff₀ (show 0<8*((m:ℝ)+1) by positivity)).mp hδc
  nlinarith [mul_pos hc (sq_pos_of_pos hp)]

/-- Exact integer-size recovery at nonbinary regular truths with both
continuous coordinates free. Held-parameter submodels inherit the gap. -/
theorem freeNu_size_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 2 ≤ m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ j : ℕ, j ≠ m → ∀ t v : ℝ,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨lawNat j t v,inferInstance⟩ <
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
  obtain ⟨δ,hδ,hsep⟩ := freeNu_larger_size_separation hm η ν
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ j > m, ∃ t v : ℝ, q = ⟨lawNat j t v,inferInstance⟩}
  have hg : ∀ q ∈ C, ∃ k ∈ F, δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}| := by
    rintro q ⟨j,hj,t,v,rfl⟩
    exact hsep j hj t v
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
  intro j hj t v
  rcases lt_or_gt_of_ne hj with hj | hj
  · have hpos : 0 < Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) μ :=
      Finset.prod_pos fun i _ ↦ hp _ (hs i)
    obtain ⟨i,hi,he⟩ := ho m (Finset.mem_range.mpr (by omega))
    exact Lattice.missing_atom_excluded _ _ _ hpos m ⟨⟨i,Finset.mem_range.mp hi⟩,he⟩
      (lawNat_mass_zero hj t v)
  · exact ht _ ⟨j,hj,t,v,rfl⟩

/-- Free-dispersion separation survives taking the weak closure of the
entire larger-size family. -/
theorem freeNu_larger_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 2 ≤ m) (η ν : ℝ) (s : IIDSample P (lawNat m η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ j > m, ∃ t v : ℝ, q = ⟨lawNat j t v,inferInstance⟩},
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
  obtain ⟨δ,hδ,hsep⟩ := freeNu_larger_size_separation hm η ν
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ j > m, ∃ t v : ℝ, q = ⟨lawNat j t v,inferInstance⟩}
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
    rintro q ⟨j,hj,t,v,rfl⟩
    exact hsep j hj t v
  exact Lattice.uniform_finite_support_recovery μ s F hp hF (closure C) δ hδ (closure_minimal hsub hD)

abbrev Reported := EuclideanSpace ℝ (Fin 2)

noncomputable def logOdds (p : Reported) : ℝ := Real.log (p 0/(1-p 0))

/-- The fixed-size exponential-family route works with the exact
same normalized mass as the integer-cell likelihood. -/
theorem held_law_eq (m : ℕ) (p : Reported) :
    ExpFamily.Cmb.law m p = law m (logOdds p) (p 1) := by
  apply Measure.ext_of_singleton
  intro k
  unfold ExpFamily.Cmb.law
  rw [ExpFamily.Cmb.singleton_mass]
  unfold law
  rw [PMF.toMeasure_apply_singleton _ _ (measurableSet_singleton _),PMF.ofFintype_apply]
  rfl

noncomputable def jointLikelihood {n : ℕ} (x : Fin n → ℕ) (z : ℕ × Reported) : ℝ :=
  Lattice.massLikelihood x ⟨lawNat z.1 (logOdds z.2) (z.2 1),inferInstance⟩

theorem held_logLikelihood {n m : ℕ} (x : Fin n → Fin (m+1)) (p : Reported) :
    Real.log (jointLikelihood (fun i ↦ (x i).val) (m,p)) =
      finLogLikelihood ExpFamily.Cmb.logDensity x p := by
  unfold jointLikelihood Lattice.massLikelihood
  change Real.log (∏ i : Fin n, (lawNat m (logOdds p) (p 1)).real {(x i).val}) = _
  simp_rw [lawNat_mass]
  rw [Real.log_prod (fun i _ ↦ (cellMass_pos m (logOdds p) (p 1) (x i)).ne')]
  unfold finLogLikelihood
  apply Finset.sum_congr rfl
  intro i _
  unfold cellMass ExpFamily.Cmb.logDensity
  change Real.log (weight m (logOdds p) (p 1) (x i) / ExpFamily.Cmb.normalizer m (logOdds p) (p 1)) = _
  rw [weight,Real.log_div (Real.exp_pos _).ne' (ExpFamily.Cmb.normalizer_pos m _ _).ne',Real.log_exp]
  rfl

/-- The probability-level fixed-cell reduction works for every shape
slice containing the truth: all free, probability held, or dispersion held. -/
theorem joint_to_fixed {Ω E : Type*} [MeasurableSpace Ω] [MeasurableSpace E]
    {P : Measure Ω} [IsProbabilityMeasure P] {m : ℕ} (hm : 2≤m)
    (p : Reported) (hp : p∈ExpFamily.Cmb.domain)
    (s : IIDSample P (ExpFamily.Cmb.law m p))
    (g : E→Reported) (e0 : E) (he0 : g e0=p)
    (est : EstimatorSequence Ω E) (size : ℕ→Ω→ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (g (est.estimate n ω) ∈ ExpFamily.Cmb.domain ∧
        IsMaxOn (fun z : ℕ × E ↦ jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (z.1,g z.2))
          {z | g z.2 ∈ ExpFamily.Cmb.domain} (size n ω,est.estimate n ω))}) atTop (𝓝 0)) :
    MaximizesInProbability s (fun x e ↦ ExpFamily.Cmb.logDensity x (g e))
      (g ⁻¹' ExpFamily.Cmb.domain) est := by
  let t : IIDSample P (lawNat m (logOdds p) (p 1)) :=
    ⟨fun i ω ↦ (s.obs i ω).val,
      s.independent.comp (fun _ (k : Fin (m+1)) ↦ k.val) (fun _ ↦ by fun_prop),
      fun i ↦ by
        rw [lawNat,← held_law_eq m p]
        exact (s.mapObservations (e := fun k : Fin (m+1) ↦ k.val) (by fun_prop)).law i⟩
  have ht : ∀ i ω, t.obs i ω = (s.obs i ω).val := fun _ _ ↦ rfl
  let G (n : ℕ) : Set Ω := {ω | ∀ j : ℕ, j≠m → ∀ η ν : ℝ,
    Lattice.massLikelihood (fun i : Fin n ↦ (s.obs i ω).val) ⟨lawNat j η ν,inferInstance⟩ <
      jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (m,p)}
  have hGe : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω∈G n := by
    have h := freeNu_size_recovery hm (logOdds p) (p 1) t
    simpa only [ht,G,mem_setOf_eq,jointLikelihood] using h
  have hG : ∀ n, NullMeasurableSet (G n) P := by
    intro n
    let H : Set (Fin n→Fin (m+1)) := {x | ∀ j : ℕ, j≠m → ∀ η ν : ℝ,
      Lattice.massLikelihood (fun i ↦ (x i).val) ⟨lawNat j η ν,inferInstance⟩ <
        jointLikelihood (fun i ↦ (x i).val) (m,p)}
    change NullMeasurableSet ((fun ω (i : Fin n) ↦ s.obs i ω) ⁻¹' H) P
    exact (AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).nullMeasurableSet_preimage MeasurableSet.of_discrete
  have hsame : ∀ᵐ ω ∂P, ∀ n, ω∈toMeasurable P (G n) ↔ ω∈G n :=
    ae_all_iff.mpr fun n ↦ (hG n).toMeasurable_ae_eq
  have hGe' : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω∈toMeasurable P (G n) := by
    filter_upwards [hsame,hGe] with ω hh hg
    filter_upwards [hg] with n hn
    exact (hh n).mpr hn
  have hg' := tendsto_measure_compl_of_ae_eventually (fun n ↦ measurableSet_toMeasurable P (G n)) hGe'
  have hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply hg'.congr
    intro n
    exact measure_congr (hG n).toMeasurable_ae_eq.compl
  unfold MaximizesInProbability
  have hsum := hg.add hfit
  rw [zero_add] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply (measure_mono (t := (G n)ᶜ ∪ {ω | ¬ (g (est.estimate n ω)∈ExpFamily.Cmb.domain ∧
      IsMaxOn (fun z : ℕ × E ↦ jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (z.1,g z.2))
        {z | g z.2∈ExpFamily.Cmb.domain} (size n ω,est.estimate n ω))}) ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hgood : ω∈G n
  · apply Or.inr
    rintro ⟨hdom,hmax⟩
    have hp0 : g e0∈ExpFamily.Cmb.domain := he0.symm ▸ hp
    have hsize : size n ω=m := by
      by_contra hne
      have hh := hmax (show (m,e0)∈{z : ℕ × E | g z.2∈ExpFamily.Cmb.domain} from hp0)
      change jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (m,g e0) ≤
        jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (size n ω,g (est.estimate n ω)) at hh
      rw [he0] at hh
      exact (hgood _ hne _ _).not_ge hh
    apply hw
    refine ⟨hdom,?_⟩
    intro e he
    have hle := hmax (show (m,e)∈{z : ℕ × E | g z.2∈ExpFamily.Cmb.domain} from he)
    change jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (m,g e) ≤
      jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (size n ω,g (est.estimate n ω)) at hle
    rw [hsize] at hle
    have hpos : 0<jointLikelihood (fun i : Fin n ↦ (s.obs i ω).val) (m,g e) := by
      unfold jointLikelihood Lattice.massLikelihood
      change 0<∏ i : Fin n, (lawNat m (logOdds (g e)) (g e 1)).real {(s.obs i ω).val}
      exact Finset.prod_pos fun i _ ↦ by rw [lawNat_mass]; exact cellMass_pos _ _ _ _
    have hlog := Real.log_le_log hpos hle
    rw [held_logLikelihood,held_logLikelihood] at hlog
    change sampleLogLikelihood s (fun x e ↦ ExpFamily.Cmb.logDensity x (g e)) n ω e ≤
      sampleLogLikelihood s (fun x e ↦ ExpFamily.Cmb.logDensity x (g e)) n ω (est.estimate n ω)
    rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin]
    exact hlog
  · exact Or.inl hgood

end Asymptotics.CMBAtoms
end
