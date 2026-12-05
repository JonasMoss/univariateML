module

public import Asymptotics.Families.PairClosureInstances
public import Asymptotics.Families.CMBCells2
public import Asymptotics.Lattice.FixedPair2
import all Asymptotics.Families.CMBCells2
import all UnivariateML.Family.Discrete3CMB

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval NNReal

namespace Asymptotics.CMBAtoms
open UnivariateML.Discrete3CMB

/-- An exposed pair with both continuous coordinates free has an exact
conditional-mixture-preserving leakage chart. -/
theorem exposed_pair_leakage {N : ℕ} (hN : 2≤N)
    (l u : Fin (N+1)) (hlu : l.val<u.val) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (a b c : ℝ)
    (hzero : ∀ k ∈ ({l,u}:Finset (Fin (N+1))), a*k.val+b*height N k+c=0)
    (hneg : ∀ k ∉ ({l,u}:Finset (Fin (N+1))), a*k.val+b*height N k+c<0) :
    ∃ ε>0, ∀ q∈Ioo 0 ε, ∃ η ν,
      (lawNat N η ν).real {l.val}=(1-q)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {u.val}=(1-q)*(p:ℝ) := by
  classical
  let δ : ℝ := (u.val:ℝ)-l.val
  have hδ : 0<δ := sub_pos.mpr (by exact_mod_cast hlu)
  let η := Real.log ((p:ℝ)/(1-p))/δ
  let F : Finset (Fin (N+1)) := {l,u}
  have hne : l≠u := fun h ↦ hlu.ne (congrArg Fin.val h)
  have hW (k : Fin (N+1)) : weight N η 0 k=Real.exp (η*k.val) := by simp [weight]
  have hE : Real.exp (η*u.val)=Real.exp (η*l.val)*((p:ℝ)/(1-p)) := by
    have h : η*u.val=η*l.val+Real.log ((p:ℝ)/(1-p)) := by
      dsimp [η,δ]
      field_simp [show (u.val:ℝ)-l.val≠0 from hδ.ne']
      ring
    rw [h,Real.exp_add,Real.exp_log (div_pos hp.1 (sub_pos.mpr hp.2))]
  have hden : (∑ k∈F,weight N η 0 k)=Real.exp (η*l.val)+Real.exp (η*u.val) := by
    simp [F,Finset.sum_pair hne,hW]
  have hL : weight N η 0 l/(∑ k∈F,weight N η 0 k)=1-(p:ℝ) := by
    rw [hW,hden,hE]
    field_simp [sub_ne_zero.mpr hp.2.ne',(Real.exp_pos _).ne']
    ring
  have hU : weight N η 0 u/(∑ k∈F,weight N η 0 k)=(p:ℝ) := by
    rw [hW,hden,hE]
    field_simp [sub_ne_zero.mpr hp.2.ne',(Real.exp_pos _).ne']
    ring
  have hlimL : Tendsto (fun t : ℝ ↦ cellMass N (η+t*a) (t*b) l) atTop (𝓝 (1-(p:ℝ))) := by
    have h := face_limit (fun _ : Fin 1 ↦ l) η 0 a b c F
      (fun _ ↦ Finset.mem_insert_self _ _) hzero hneg
    simpa [likelihood,cellMass,hL] using h
  have hlimU : Tendsto (fun t : ℝ ↦ cellMass N (η+t*a) (t*b) u) atTop (𝓝 (p:ℝ)) := by
    have h := face_limit (fun _ : Fin 1 ↦ u) η 0 a b c F
      (fun _ ↦ Finset.mem_insert_of_mem (Finset.mem_singleton_self _)) hzero hneg
    simpa [likelihood,cellMass,hU] using h
  let f (t : ℝ) := cellMass N (η+t*a) (t*b) l+cellMass N (η+t*a) (t*b) u
  have hf : Continuous f := by
    unfold f cellMass weight
    have hg (k : Fin (N+1)) : Continuous (fun t : ℝ ↦ Real.exp ((η+t*a)*k.val+(t*b)*height N k) /
        ∑ j : Fin (N+1), Real.exp ((η+t*a)*j.val+(t*b)*height N j)) := by
      apply Continuous.div (by fun_prop) (by fun_prop)
      intro t
      exact (Finset.sum_pos (fun j _ ↦ Real.exp_pos _) ⟨0,Finset.mem_univ _⟩).ne'
    exact (hg l).add (hg u)
  have ht : Tendsto f atTop (𝓝 1) := by simpa [f] using hlimL.add hlimU
  obtain ⟨j,hjl,hju⟩ := pair_proper hN l u
  have hlt (t : ℝ) : f t<1 := by
    have hs : f t+cellMass N (η+t*a) (t*b) j≤1 := by
      unfold f
      rw [← cellMass_sum N (η+t*a) (t*b),← Finset.sum_pair hne,add_comm,
        ← Finset.sum_insert (show j∉F by simp [F,hjl,hju])]
      exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _)
        (fun k _ _ ↦ (cellMass_pos _ _ _ _).le)
    linarith [cellMass_pos N (η+t*a) (t*b) j]
  have hsup : IsLUB (range f) 1 := by
    refine ⟨?_,?_⟩
    · rintro _ ⟨t,rfl⟩
      exact (hlt t).le
    · intro M hM
      exact le_of_tendsto ht (Eventually.of_forall fun t ↦ hM ⟨t,rfl⟩)
  refine ⟨1-f 0,sub_pos.mpr (hlt 0),?_⟩
  intro q hq
  obtain ⟨t,ht⟩ := Lattice.leakage_chart_of_sup f hf hsup 0 (hlt 0) q hq
  have hray (k : Fin (N+1)) (hk : k∈F) :
      weight N (η+t*a) (t*b) k=Real.exp (-t*c)*Real.exp (η*k.val) := by
    rw [weight,← Real.exp_add]
    congr 1
    have hz := hzero k hk
    nlinarith only [congrArg (fun x : ℝ ↦ t*x) hz]
  have hratio : cellMass N (η+t*a) (t*b) u =
      ((p:ℝ)/(1-p))*cellMass N (η+t*a) (t*b) l := by
    unfold cellMass
    rw [hray l (by simp [F]),hray u (by simp [F]),hE]
    ring
  have hr := (eq_div_iff (sub_pos.mpr hp.2).ne').mp (by
    rw [hratio,mul_div_assoc]; ring :
      cellMass N (η+t*a) (t*b) u=
        ((p:ℝ)*cellMass N (η+t*a) (t*b) l)/(1-(p:ℝ)))
  change cellMass N (η+t*a) (t*b) l+cellMass N (η+t*a) (t*b) u=1-q at ht
  refine ⟨η+t*a,t*b,?_ ,?_⟩
  · rw [lawNat_mass]
    nlinarith only [hr,ht,congrArg (fun x : ℝ ↦ x*(1-(p:ℝ))) ht]
  · rw [lawNat_mass]
    nlinarith only [hr,ht,congrArg (fun x : ℝ ↦ x*(p:ℝ)) ht]

theorem adjacent_pair_leakage {N : ℕ} (hN : 2≤N)
    (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ q∈Ioo 0 ε, ∃ η ν,
      (lawNat N η ν).real {l.val}=(1-q)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {u.val}=(1-q)*(p:ℝ) := by
  have hl : l.val<N := by have := u.isLt; omega
  apply exposed_pair_leakage hN l u (by omega) p hp
    (-edgeSlope N l.val) 1 (edgeSlope N l.val*l.val-Real.log (N.choose l.val:ℝ))
  · intro k hk
    rw [← edgeExposure_affine]
    apply (edgeExposure_sign hl k).2.mpr
    rcases (show k=l ∨ k=u from by simpa using hk) with rfl|rfl
    · exact Or.inl rfl
    · exact Or.inr hlu
  · intro k hk
    rw [← edgeExposure_affine]
    apply edgeExposure_neg hl
    intro h
    apply hk
    rcases h with h|h
    · have h' : k=l := Fin.ext h
      simp [h']
    · have h' : k=u := Fin.ext (h.trans hlu.symm)
      simp [h']

theorem endpoint_pair_leakage {N : ℕ} (hN : 2≤N) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ q∈Ioo 0 ε, ∃ η ν,
      (lawNat N η ν).real {0}=(1-q)*(1-(p:ℝ)) ∧
      (lawNat N η ν).real {N}=(1-q)*(p:ℝ) := by
  have h := exposed_pair_leakage hN (0:Fin (N+1)) (Fin.last N)
    (by change 0<N; omega) p hp 0 (-1) 0
  apply h
  · intro k hk
    rcases (show k=0 ∨ k=Fin.last N from by simpa using hk) with rfl|rfl
    · simp [height_endpoint]
    · simp [height_endpoint]
  · intro k hk
    have hk0 : k≠0 := by intro h; exact hk (by simp [h])
    have hkN : k≠Fin.last N := by intro h; exact hk (by simp [h])
    simp only [zero_mul,neg_one_mul,zero_add,add_zero,neg_lt_zero]
    exact height_pos_of_nonendpoint hk0 hkN

noncomputable def fixedSizeLaws (N : ℕ) : Set (ProbabilityMeasure ℕ) :=
  {q | ∃ η ν, q=⟨lawNat N η ν,inferInstance⟩}

/-- Actual triangular array of CMB laws at any positive leakage intensity,
with the conditional mixture probability held fixed along the ray. -/
theorem adjacent_pair_poisson {N : ℕ} (hN : 2≤N)
    (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈fixedSizeLaws N) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({l.val,u.val}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) := by
  apply Lattice.fixed_pair_chart_experiment _ _ _ (by omega) p h hh
  obtain ⟨ε,hε,hex⟩ := adjacent_pair_leakage hN l u hlu p hp
  refine ⟨ε,hε,?_⟩
  intro q hq
  obtain ⟨η,ν,ha,hb⟩ := hex q hq
  exact ⟨⟨lawNat N η ν,inferInstance⟩,⟨η,ν,rfl⟩,ha,hb⟩

theorem endpoint_pair_poisson {N : ℕ} (hN : 2≤N)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈fixedSizeLaws N) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({0,N}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) := by
  apply Lattice.fixed_pair_chart_experiment _ _ _ (by omega) p h hh
  obtain ⟨ε,hε,hex⟩ := endpoint_pair_leakage hN p hp
  refine ⟨ε,hε,?_⟩
  intro q hq
  obtain ⟨η,ν,ha,hb⟩ := hex q hq
  exact ⟨⟨lawNat N η ν,inferInstance⟩,⟨η,ν,rfl⟩,ha,hb⟩

end Asymptotics.CMBAtoms
end
