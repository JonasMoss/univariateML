module

public import Asymptotics.Families.SkellamLeakage
import all Asymptotics.Families.SkellamLeakage
public import Asymptotics.Lattice.JointPair3
public import Asymptotics.Face.NBinomUnconditional
import all Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.RareCount
import Mathlib.Probability.CentralLimitTheorem
import Mathlib.Probability.Independence.InfinitePi
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
import Mathlib.MeasureTheory.Integral.Prod
import Asymptotics.Wald.Blocks

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped NNReal unitInterval

namespace Asymptotics.SkellamLeakage

/-- The free positive rate on a selected Poisson axis has information
1/r and its sample mean is asymptotically N(0,r) in root-n coordinates. -/
theorem poisson_mean_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (r : ℝ≥0) (s : IIDSample P (poissonMeasure r)) :
    TendstoInDistribution (fun n : ℕ => fun ω ↦ (sqrt (n:ℝ))⁻¹*
      ((∑ i∈Finset.range n, (s.obs i ω:ℝ))-(n:ℝ)*(r:ℝ))) atTop id (fun _ ↦ P)
      (gaussianReal 0 r) := by
  let X (i : ℕ) (ω : Ω) := (s.obs i ω:ℝ)
  have hL : MemLp (fun k : ℕ ↦ (k:ℝ)) 2 (poissonMeasure r) :=
    (memLp_two_iff_integrable_sq (by fun_prop)).2 (Face.NBinom.integrable_power r 2)
  have hx : MemLp (X 0) 2 P := (s.law 0).memLp_comp hL
  have hm : (∫ ω, X 0 ω ∂P)=(r:ℝ) :=
    ((s.law 0).integral_comp Measurable.of_discrete.aestronglyMeasurable).trans
      (Face.NBinom.poisson_raw_moments r).1
  have hv : Var[X 0;P]=(r:ℝ) := by
    rw [variance_eq_sub hx,hm]
    change (∫ ω, ((fun k : ℕ ↦ (k:ℝ)^2) ∘ s.obs 0) ω ∂P)-(r:ℝ)^2=_
    rw [(s.law 0).integral_comp Measurable.of_discrete.aestronglyMeasurable,
      (Face.NBinom.poisson_raw_moments r).2.1]
    ring
  have hy : HasLaw id (gaussianReal 0 Var[X 0;P].toNNReal) (gaussianReal 0 r) := by
    rw [hv]
    have he : (r:ℝ).toNNReal=r := by apply Subtype.ext; exact Real.coe_toNNReal _ r.coe_nonneg
    rw [he]
    exact ⟨aemeasurable_id,Measure.map_id⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub (X:=X) hy hx
    (s.independent.comp (fun _ k ↦ (k:ℝ)) (fun _ ↦ Measurable.of_discrete))
    (fun i ↦ (s.identDistrib i 0).comp (show Measurable (fun k : ℕ ↦ (k:ℝ)) from Measurable.of_discrete))
  rw [hm] at hc
  exact hc

private abbrev Triple := (ℕ×ℕ)×ℕ
private noncomputable def tripleLaw (r t : ℝ≥0) : Measure Triple :=
  ((poissonMeasure r).prod (poissonMeasure t)).prod (poissonMeasure r)

private instance tripleLaw_prob (r t : ℝ≥0) : IsProbabilityMeasure (tripleLaw r t) := by
  unfold tripleLaw
  infer_instance

private def diffObs (z : Triple) : ℤ := (z.1.1:ℤ)-(z.1.2:ℤ)
private def refObs (z : Triple) : ℕ := if z.1.2=0 then z.1.1 else z.2
private def negMark (z : Triple) : ℕ := if z.1.1<z.1.2 then 1 else 0

private theorem diffObs_law (r t : ℝ≥0) :
    (tripleLaw r t).map diffObs=law r t := by
  unfold tripleLaw diffObs law
  change Measure.map ((fun z : ℕ×ℕ ↦ (z.1:ℤ)-(z.2:ℤ)) ∘ Prod.fst) _ = _
  rw [← Measure.map_map (by fun_prop : Measurable (fun z : ℕ×ℕ ↦ (z.1:ℤ)-(z.2:ℤ))) measurable_fst,
    Measure.map_fst_prod]
  simp

private theorem negMark_eq (z : Triple) : negMark z = Lattice.escapeMark (Ici (0:ℤ)) (diffObs z) := by
  unfold negMark Lattice.escapeMark diffObs
  by_cases h : z.1.1<z.1.2
  · have hh : ¬(0:ℤ)≤(z.1.1:ℤ)-(z.1.2:ℤ) := by omega
    simp [h,hh]
  · have hh : (0:ℤ)≤(z.1.1:ℤ)-(z.1.2:ℤ) := by omega
    simp [h,hh]

private theorem pairObs_law (r t : ℝ≥0) :
    (tripleLaw r t).map (fun z ↦ (refObs z,negMark z)) =
      (poissonMeasure r).prod (binomial 1 (Lattice.leakage (law r t) (Ici (0:ℤ)))) := by
  let A := (poissonMeasure r).prod (poissonMeasure t)
  let B := poissonMeasure r
  let E : Set (ℕ×ℕ) := {z | z.1<z.2}
  let F : Set (ℕ×ℕ) := {z | 0<z.2 ∧ z.2≤z.1}
  let l := Lattice.leakage (law r t) (Ici (0:ℤ))
  have hE : A.real E=(l:ℝ) := by
    change A.real E=(law r t).real (Ici (0:ℤ))ᶜ
    unfold law
    rw [map_measureReal_apply (by fun_prop) MeasurableSet.of_discrete]
    congr 1
    ext z
    change z.1<z.2 ↔ ¬(0:ℤ)≤(z.1:ℤ)-(z.2:ℤ)
    omega
  have hF : A.real F+(poissonMeasure t).real {0}=1-(l:ℝ) := by
    have he : Eᶜ=F∪((univ:Set ℕ)×ˢ({0}:Set ℕ)) := by
      ext z
      change ¬z.1<z.2 ↔ (0<z.2 ∧ z.2≤z.1)∨(z.1∈(univ:Set ℕ) ∧ z.2=0)
      simp
      omega
    have hd : Disjoint F ((univ:Set ℕ)×ˢ({0}:Set ℕ)) := by
      rw [Set.disjoint_left]
      intro z hz hz'
      have h : 0<z.2 := hz.1
      have h' : z.2=0 := hz'.2
      omega
    have hh := probReal_compl_eq_one_sub (μ:=A) (MeasurableSet.of_discrete : MeasurableSet E)
    rw [he,measureReal_union hd MeasurableSet.of_discrete,hE] at hh
    have hz : A.real ((univ:Set ℕ)×ˢ({0}:Set ℕ))=(poissonMeasure t).real {0} := by
      unfold A
      rw [measureReal_def,Measure.prod_prod,measure_univ,one_mul,← measureReal_def]
    rw [hz] at hh
    exact hh
  have hm : Measurable (fun z : Triple ↦ (refObs z,negMark z)) := Measurable.of_discrete
  have hprod (S : Set (ℕ×ℕ)) (T : Set ℕ) :
      (tripleLaw r t).real (S×ˢT)=A.real S*B.real T := by
    unfold tripleLaw A B
    rw [measureReal_def,Measure.prod_prod,ENNReal.toReal_mul,← measureReal_def,← measureReal_def]
  apply Measure.ext_of_measureReal_singleton
  rintro ⟨k,b⟩
  have hprod' : ((poissonMeasure r).prod (binomial 1 l)).real {(k,b)} =
      B.real {k}*(binomial 1 l).real {b} := by
    rw [show ({(k,b)}:Set (ℕ×ℕ))={k}×ˢ{b} by ext z; simp [Prod.ext_iff],
      measureReal_def,Measure.prod_prod,ENNReal.toReal_mul,← measureReal_def,← measureReal_def]
  rw [map_measureReal_apply hm (measurableSet_singleton _)]
  change (tripleLaw r t).real ((fun z ↦ (refObs z,negMark z)) ⁻¹' {(k,b)}) =
    ((poissonMeasure r).prod (binomial 1 l)).real {(k,b)}
  rw [hprod']
  cases b with
  | zero =>
    let S : Set Triple := (({k}:Set ℕ)×ˢ({0}:Set ℕ))×ˢ(univ:Set ℕ)
    let T : Set Triple := F×ˢ({k}:Set ℕ)
    have hpre : (fun z : Triple ↦ (refObs z,negMark z)) ⁻¹' {(k,0)}=S∪T := by
      ext z
      rcases z with ⟨⟨x,y⟩,u⟩
      by_cases h : y=0 <;> by_cases h' : x<y <;> simp_all [refObs,negMark,S,T,F,Prod.ext_iff] <;> omega
    have hd : Disjoint S T := by
      rw [Set.disjoint_left]
      intro z hz hz'
      have h : z.1.2=0 := hz.1.2
      have h' : 0<z.1.2 := hz'.1.1
      omega
    rw [hpre,measureReal_union hd MeasurableSet.of_discrete]
    change (tripleLaw r t).real ((({k}:Set ℕ)×ˢ({0}:Set ℕ))×ˢ(univ:Set ℕ))+
      (tripleLaw r t).real (F×ˢ({k}:Set ℕ))=_
    rw [hprod,hprod,probReal_univ,mul_one,binomial_real_zero,pow_one]
    have he : A.real (({k}:Set ℕ)×ˢ({0}:Set ℕ))=B.real {k}*(poissonMeasure t).real {0} := by
      unfold A B
      rw [measureReal_def,Measure.prod_prod,ENNReal.toReal_mul,← measureReal_def,← measureReal_def]
    rw [he]
    change B.real {k}*(poissonMeasure t).real {0}+A.real F*B.real {k}=B.real {k}*(1-(l:ℝ))
    nlinarith [congrArg (fun x : ℝ ↦ B.real {k}*x) hF]
  | succ b =>
    cases b with
    | zero =>
      have hpre : (fun z : Triple ↦ (refObs z,negMark z)) ⁻¹' {(k,1)}=E×ˢ({k}:Set ℕ) := by
        ext z
        by_cases h : z.1.2=0 <;> simp [refObs,negMark,h,E] <;> omega
      rw [hpre,hprod,hE,binomial_real_self,pow_one]
      exact mul_comm _ _
    | succ b =>
      have hpre : (fun z : Triple ↦ (refObs z,negMark z)) ⁻¹' {(k,b+2)}=∅ := by
        ext z
        by_cases h : z.1.1<z.1.2 <;> simp [negMark,h]
      rw [show b+1+1=b+2 by omega,hpre,measureReal_empty,
        binomial_real_singleton,Nat.choose_eq_zero_of_lt (by omega : 1<b+2)]
      simp

private noncomputable def piSample {A : Type*} [MeasurableSpace A]
    (μ : Measure A) [IsProbabilityMeasure μ] :
    IIDSample (Measure.infinitePi (fun _ : ℕ ↦ μ)) μ :=
  ⟨fun i ω ↦ ω i,iIndepFun_infinitePi (X:=fun _ x ↦ x) (fun _ ↦ measurable_id),
    fun i ↦ (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ μ) i).hasLaw⟩

private noncomputable def rowLaw (r t : ℝ≥0) : Measure (ℕ→Triple) :=
  Measure.infinitePi (fun _ : ℕ ↦ tripleLaw r t)

private instance rowLaw_prob (r t : ℝ≥0) : IsProbabilityMeasure (rowLaw r t) := by
  unfold rowLaw
  infer_instance

private noncomputable def refStat (r : ℝ≥0) (n : ℕ) (z : ℕ→Triple) : ℝ×ℕ :=
  ((sqrt (n:ℝ))⁻¹*((∑ i∈Finset.range n, (refObs (z i):ℝ))-(n:ℝ)*(r:ℝ)),
    ∑ i∈Finset.range n, negMark (z i))

private noncomputable def actStat (r : ℝ≥0) (n : ℕ) (z : ℕ→Triple) : ℝ×ℕ :=
  ((sqrt (n:ℝ))⁻¹*((∑ i∈Finset.range n, (diffObs (z i):ℝ))-(n:ℝ)*(r:ℝ)),
    ∑ i∈Finset.range n, negMark (z i))

private noncomputable def normalCount (r : ℝ≥0) (n : ℕ) (z : ℕ→ℕ) : ℝ :=
  (sqrt (n:ℝ))⁻¹*((∑ i∈Finset.range n,(z i:ℝ))-(n:ℝ)*(r:ℝ))

private theorem refStat_map (r t : ℝ≥0) (n : ℕ) :
    (rowLaw r t).map (refStat r n)=
      ((Measure.infinitePi (fun _ : ℕ ↦ poissonMeasure r)).map (normalCount r n)).prod
        (binomial n (Lattice.leakage (law r t) (Ici (0:ℤ)))) := by
  let l := Lattice.leakage (law r t) (Ici (0:ℤ))
  let u := piSample (tripleLaw r t)
  let s : IIDSample (rowLaw r t) ((poissonMeasure r).prod (binomial 1 l)) :=
    ⟨fun i ω ↦ (refObs (ω i),negMark (ω i)),
      u.independent.comp (fun _ z ↦ (refObs z,negMark z)) (fun _ ↦ Measurable.of_discrete),
      fun i ↦ (show HasLaw (fun z : Triple ↦ (refObs z,negMark z))
          ((poissonMeasure r).prod (binomial 1 l)) (tripleLaw r t) from
          ⟨Measurable.of_discrete.aemeasurable,pairObs_law r t⟩).comp (u.law i)⟩
  let e := MeasurableEquiv.arrowProdEquivProdArrow ℕ ℕ (Fin n)
  have he := measurePreserving_arrowProdEquivProdArrow ℕ ℕ (Fin n)
    (fun _ ↦ poissonMeasure r) (fun _ ↦ binomial 1 l)
  let f : (Fin n→ℕ)→ℝ := fun z ↦ (sqrt (n:ℝ))⁻¹*((∑ i,(z i:ℝ))-(n:ℝ)*(r:ℝ))
  let g : (Fin n→ℕ)→ℕ := fun z ↦ ∑ i,z i
  have hf : Measurable f := by unfold f; fun_prop
  have hg : Measurable g := by unfold g; fun_prop
  have h1 := (piSample (poissonMeasure r)).tupleLaw (index:=fun i : Fin n ↦ i.val) Fin.val_injective
  have h2 := (piSample (binomial 1 l)).tupleLaw (index:=fun i : Fin n ↦ i.val) Fin.val_injective
  have hA : (Measure.pi (fun _ : Fin n ↦ poissonMeasure r)).map f =
      (Measure.infinitePi (fun _ : ℕ ↦ poissonMeasure r)).map (normalCount r n) := by
    rw [← h1.map_eq,Measure.map_map hf (by change Measurable (fun (x : ℕ→ℕ) (i : Fin n) ↦ x i.val); fun_prop)]
    congr 1
    funext x
    unfold f normalCount
    change (sqrt (n:ℝ))⁻¹*((∑ i : Fin n,(x i.val:ℝ))-(n:ℝ)*(r:ℝ))=_
    rw [Fin.sum_univ_eq_sum_range (f:=fun i ↦ (x i:ℝ))]
  have hB : (Measure.pi (fun _ : Fin n ↦ binomial 1 l)).map g=binomial n l := by
    rw [← h2.map_eq,Measure.map_map hg (by change Measurable (fun (x : ℕ→ℕ) (i : Fin n) ↦ x i.val); fun_prop)]
    have hh := Lattice.binomial_total_law (piSample (binomial 1 l)) n |>.map_eq
    rw [Nat.mul_one] at hh
    convert hh using 2
    funext x
    exact Fin.sum_univ_eq_sum_range x n
  have htuple := s.tupleLaw (index:=fun i : Fin n ↦ i.val) Fin.val_injective
  rw [← hA,← hB,Measure.map_prod_map _ _ hf hg,← he.map_eq,← htuple.map_eq,
    Measure.map_map e.measurable (by
      change Measurable (fun (z : ℕ→Triple) (i : Fin n) ↦ (refObs (z i.val),negMark (z i.val)))
      exact Measurable.of_eval (fun (i : Fin n) ↦ (Measurable.of_discrete : Measurable (fun z : Triple ↦ (refObs z,negMark z))).comp (measurable_pi_apply i.val))),
    Measure.map_map (by fun_prop) (e.measurable.comp
      (by change Measurable (fun (z : ℕ→Triple) (i : Fin n) ↦ (refObs (z i.val),negMark (z i.val)))
          exact Measurable.of_eval (fun (i : Fin n) ↦ (Measurable.of_discrete : Measurable (fun z : Triple ↦ (refObs z,negMark z))).comp (measurable_pi_apply i.val))))]
  congr 1
  funext z
  unfold refStat f g
  apply Prod.ext
  · change _=(sqrt (n:ℝ))⁻¹*((∑ i : Fin n,(refObs (z i.val):ℝ))-(n:ℝ)*(r:ℝ))
    rw [Fin.sum_univ_eq_sum_range (f:=fun i ↦ (refObs (z i):ℝ))]
  · exact (Fin.sum_univ_eq_sum_range (fun i ↦ negMark (z i)) n).symm

private theorem leakage_local_limit (r h : ℝ≥0) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(Lattice.leakage (law r (h/n)) (Ici (0:ℤ)):ℝ))
      atTop (𝓝 (intensity r h:ℝ)) := by
  apply tendsto_iff_dist_tendsto_zero.mpr
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ dist_nonneg) ?_
    ((tendsto_const_nhds (x:=(h:ℝ)^2)).div_atTop (tendsto_natCast_atTop_atTop (R:=ℝ)))
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [Real.dist_eq]
  change |(n:ℝ)*(law r (h/n)).real (Ici (0:ℤ))ᶜ-(intensity r h:ℝ)|≤(h:ℝ)^2/n
  rw [compl_Ici]
  exact local_leakage_mean_bound r h n hn

private theorem refStat_limit (r h : ℝ≥0) :
    TendstoInDistribution (refStat r) atTop id (fun n ↦ rowLaw r (h/n))
      ((gaussianReal 0 r).prod (poissonMeasure (intensity r h))) := by
  let l (n : ℕ) := Lattice.leakage (law r (h/n)) (Ici (0:ℤ))
  let p := piSample (poissonMeasure r)
  have hc := poisson_mean_clt r p
  let A (n : ℕ) : ProbabilityMeasure ℝ :=
    ⟨(Measure.infinitePi (fun _ : ℕ ↦ poissonMeasure r)).map (normalCount r n),
      (Measure.isProbabilityMeasure_map_iff (show AEMeasurable (normalCount r n) _ from hc.forall_aemeasurable n)).2 inferInstance⟩
  let B (n : ℕ) : ProbabilityMeasure ℕ := ⟨binomial n (l n),inferInstance⟩
  let a : ProbabilityMeasure ℝ := ⟨gaussianReal 0 r,inferInstance⟩
  let b : ProbabilityMeasure ℕ := ⟨poissonMeasure (intensity r h),inferInstance⟩
  have hA : Tendsto A atTop (𝓝 a) := by
    have H := hc.tendsto
    have he : (⟨(gaussianReal 0 r).map id,inferInstance⟩ : ProbabilityMeasure ℝ)=a := by
      apply Subtype.ext
      exact Measure.map_id
    rw [he] at H
    exact H
  have hB : Tendsto B atTop (𝓝 b) := by
    let U (n : ℕ) := piSample (law r (h/n))
    have H := Lattice.escapeCount_limit U measurableSet_Ici (intensity r h) (leakage_local_limit r h)
    have hh := H.tendsto
    have he : (⟨(poissonMeasure (intensity r h)).map id,inferInstance⟩ : ProbabilityMeasure ℕ)=b := by
      apply Subtype.ext
      exact Measure.map_id
    rw [he] at hh
    apply hh.congr
    intro n
    apply Subtype.ext
    exact (Lattice.escapeCount_law (U n) measurableSet_Ici n).map_eq
  have hf (n : ℕ) : Measurable (refStat r n) := by
    unfold refStat
    have h1 (i : ℕ) : Measurable (fun z : ℕ→Triple ↦ (refObs (z i):ℝ)) :=
      (Measurable.of_discrete : Measurable (fun z : Triple ↦ (refObs z:ℝ))).comp (measurable_pi_apply i)
    have h2 (i : ℕ) : Measurable (fun z : ℕ→Triple ↦ negMark (z i)) :=
      (Measurable.of_discrete : Measurable negMark).comp (measurable_pi_apply i)
    fun_prop
  refine ⟨fun n ↦ (hf n).aemeasurable,aemeasurable_id,?_⟩
  have H := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp (hA.prodMk_nhds hB)
  have he : (⟨((gaussianReal 0 r).prod (poissonMeasure (intensity r h))).map id,inferInstance⟩ :
      ProbabilityMeasure (ℝ×ℕ))=a.prod b := by
    apply Subtype.ext
    exact Measure.map_id
  rw [he]
  apply H.congr
  intro n
  apply Subtype.ext
  exact (refStat_map r (h/n) n).symm

private noncomputable def cost (z : Triple) : ℝ :=
  ((z.1.1:ℝ)+1)*(z.1.2:ℝ)+(z.1.2:ℝ)*(z.2:ℝ)

private theorem cost_moment (r t : ℝ≥0) :
    Integrable cost (tripleLaw r t) ∧
      (∫ z, cost z ∂tripleLaw r t)=(t:ℝ)*(1+2*(r:ℝ)) := by
  have hr : Integrable (fun k : ℕ ↦ (k:ℝ)) (poissonMeasure r) := by simpa using Face.NBinom.integrable_power r 1
  have ht : Integrable (fun k : ℕ ↦ (k:ℝ)) (poissonMeasure t) := by simpa using Face.NBinom.integrable_power t 1
  have h1 : Integrable (fun z : Triple ↦ ((z.1.1:ℝ)+1)*(z.1.2:ℝ)) (tripleLaw r t) :=
    ((hr.add (integrable_const 1)).mul_prod ht).comp_fst (poissonMeasure r)
  have h2 : Integrable (fun z : Triple ↦ (z.1.2:ℝ)*(z.2:ℝ)) (tripleLaw r t) :=
    (ht.comp_snd (poissonMeasure r)).mul_prod hr
  refine ⟨h1.add h2,?_⟩
  unfold cost
  rw [integral_add h1 h2]
  unfold tripleLaw
  rw [integral_fun_fst (f:=fun z : ℕ×ℕ ↦ ((z.1:ℝ)+1)*(z.2:ℝ)),probReal_univ,one_smul,
    integral_prod_mul (f:=fun k : ℕ ↦ (k:ℝ)+1) (g:=fun k : ℕ ↦ (k:ℝ)),
    integral_prod_mul (f:=fun z : ℕ×ℕ ↦ (z.2:ℝ)) (g:=fun k : ℕ ↦ (k:ℝ)),
    integral_fun_snd,probReal_univ,one_smul,
    integral_add hr (integrable_const 1),integral_const,probReal_univ,one_smul,
    (Face.NBinom.poisson_raw_moments r).1,(Face.NBinom.poisson_raw_moments t).1]
  ring

private theorem one_cost_bound (z : Triple) :
    |(refObs z:ℝ)-(diffObs z:ℝ)|≤cost z := by
  rcases z with ⟨⟨x,y⟩,u⟩
  by_cases h : y=0
  · subst y
    simp [refObs,diffObs,cost]
  · have hy : (1:ℝ)≤y := by exact_mod_cast Nat.pos_of_ne_zero h
    have hx := Nat.cast_nonneg (α:=ℝ) x
    have hu := Nat.cast_nonneg (α:=ℝ) u
    have h1 := mul_nonneg hx (sub_nonneg.mpr hy)
    have h2 := mul_nonneg hu (sub_nonneg.mpr hy)
    simp only [refObs,diffObs,cost,h,ite_false,Int.cast_sub,Int.cast_natCast,abs_le]
    constructor <;> nlinarith

private theorem stat_dist_bound (r : ℝ≥0) (n : ℕ) (z : ℕ→Triple) :
    dist (refStat r n z) (actStat r n z)≤ (sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,cost (z i) := by
  unfold refStat actStat
  rw [dist_prod_same_right,Real.dist_eq,← mul_sub,abs_mul,abs_of_nonneg (by positivity : 0≤(sqrt (n:ℝ))⁻¹),
    sub_sub_sub_cancel_right,← Finset.sum_sub_distrib]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  exact (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i _ ↦ one_cost_bound (z i))

private theorem actStat_measurable (r : ℝ≥0) (n : ℕ) : Measurable (actStat r n) := by
  unfold actStat
  have hf (i : ℕ) : Measurable (fun z : ℕ→Triple ↦ (diffObs (z i):ℝ)) :=
    (Measurable.of_discrete : Measurable (fun z : Triple ↦ (diffObs z:ℝ))).comp (measurable_pi_apply i)
  have hg (i : ℕ) : Measurable (fun z : ℕ→Triple ↦ negMark (z i)) :=
    (Measurable.of_discrete : Measurable negMark).comp (measurable_pi_apply i)
  fun_prop

private theorem refStat_measurable (r : ℝ≥0) (n : ℕ) : Measurable (refStat r n) := by
  unfold refStat
  have hf (i : ℕ) : Measurable (fun z : ℕ→Triple ↦ (refObs (z i):ℝ)) :=
    (Measurable.of_discrete : Measurable (fun z : Triple ↦ (refObs z:ℝ))).comp (measurable_pi_apply i)
  have hg (i : ℕ) : Measurable (fun z : ℕ→Triple ↦ negMark (z i)) :=
    (Measurable.of_discrete : Measurable negMark).comp (measurable_pi_apply i)
  fun_prop

private theorem stat_cost (r t : ℝ≥0) (n : ℕ) :
    Integrable (fun z ↦ dist (refStat r n z) (actStat r n z)) (rowLaw r t) ∧
      (∫ z, dist (refStat r n z) (actStat r n z) ∂rowLaw r t)≤
        (sqrt (n:ℝ))⁻¹*((n:ℝ)*((t:ℝ)*(1+2*(r:ℝ)))) := by
  let s := piSample (tripleLaw r t)
  have hi (i : ℕ) : Integrable (fun z ↦ cost (z i)) (rowLaw r t) :=
    (s.law i).integrable_comp (cost_moment r t).1
  have he (i : ℕ) : (∫ z, cost (z i) ∂rowLaw r t)=(t:ℝ)*(1+2*(r:ℝ)) :=
    ((s.law i).integral_comp Measurable.of_discrete.aestronglyMeasurable).trans (cost_moment r t).2
  have hsum : Integrable (fun z ↦ (sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,cost (z i)) (rowLaw r t) :=
    (integrable_finsetSum _ fun i _ ↦ hi i).const_mul _
  have hD : Integrable (fun z ↦ dist (refStat r n z) (actStat r n z)) (rowLaw r t) :=
    hsum.mono' ((refStat_measurable r n).dist (actStat_measurable r n)).aestronglyMeasurable
      (ae_of_all _ fun z ↦ by rw [Real.norm_of_nonneg dist_nonneg]; exact stat_dist_bound r n z)
  refine ⟨hD,?_⟩
  calc
    _ ≤ ∫ z, (sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,cost (z i) ∂rowLaw r t :=
      integral_mono hD hsum (stat_dist_bound r n)
    _ = _ := by rw [integral_const_mul,integral_finsetSum _ (fun i _ ↦ hi i)]; simp [he,nsmul_eq_mul]

private theorem actStat_limit (r h : ℝ≥0) :
    TendstoInDistribution (actStat r) atTop id (fun n ↦ rowLaw r (h/n))
      ((gaussianReal 0 r).prod (poissonMeasure (intensity r h))) := by
  apply Lattice.triangular_expected_dist (refStat_limit r h)
    (fun n ↦ (actStat_measurable r n).aemeasurable)
    (fun n ↦ (stat_cost r (h/n) n).1)
  apply squeeze_zero' (Eventually.of_forall fun n ↦ integral_nonneg fun _ ↦ dist_nonneg)
    (Eventually.of_forall fun n : ℕ ↦ (stat_cost r (h/n) n).2)
  have H : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹*((h:ℝ)*(1+2*(r:ℝ)))) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ)))).mul_const ((h:ℝ)*(1+2*(r:ℝ)))
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  congr 1
  have hne : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  push_cast
  field_simp [hne]

private noncomputable def observedStat {Ω : Type*} (r : ℝ≥0) (n : ℕ) (x : ℕ→Ω→ℤ) (ω : Ω) : ℝ×ℕ :=
  ((sqrt (n:ℝ))⁻¹*((∑ i∈Finset.range n,(x i ω:ℝ))-(n:ℝ)*(r:ℝ)),
    ∑ i∈Finset.range n,Lattice.escapeMark (Ici (0:ℤ)) (x i ω))

private noncomputable def finObservedStat (r : ℝ≥0) (n : ℕ) (z : Fin n→ℤ) : ℝ×ℕ :=
  ((sqrt (n:ℝ))⁻¹*((∑ i,(z i:ℝ))-(n:ℝ)*(r:ℝ)),∑ i,Lattice.escapeMark (Ici (0:ℤ)) (z i))

private theorem observedStat_tuple {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    (r t : ℝ≥0) (n : ℕ) (ss : IIDSample Q (law r t)) :
    Q.map (observedStat r n ss.obs)=(Measure.pi (fun _ : Fin n ↦ law r t)).map (finObservedStat r n) := by
  have hf : Measurable (finObservedStat r n) := by
    unfold finObservedStat
    have hm : Measurable (Lattice.escapeMark (Ici (0:ℤ))) := Measurable.of_discrete
    fun_prop
  have htuple := ss.tupleLaw (index:=fun i : Fin n ↦ i.val) Fin.val_injective
  rw [← htuple.map_eq,AEMeasurable.map_map_of_aemeasurable hf.aemeasurable htuple.aemeasurable]
  congr 1
  funext ω
  unfold observedStat finObservedStat
  apply Prod.ext
  · change _=(sqrt (n:ℝ))⁻¹*((∑ i : Fin n,(ss.obs i.val ω:ℝ))-(n:ℝ)*(r:ℝ))
    rw [Fin.sum_univ_eq_sum_range (f:=fun i ↦ (ss.obs i ω:ℝ))]
  · exact (Fin.sum_univ_eq_sum_range (fun i ↦ Lattice.escapeMark (Ici (0:ℤ)) (ss.obs i ω)) n).symm

private theorem observedStat_map {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (r t : ℝ≥0) (s : IIDSample P (law r t)) (n : ℕ) :
    P.map (observedStat r n s.obs)=(rowLaw r t).map (actStat r n) := by
  let u := piSample (tripleLaw r t)
  let v : IIDSample (rowLaw r t) (law r t) :=
    ⟨fun i z ↦ diffObs (z i),u.independent.comp (fun _ ↦ diffObs) (fun _ ↦ Measurable.of_discrete),
      fun i ↦ (show HasLaw diffObs (law r t) (tripleLaw r t) from
        ⟨Measurable.of_discrete.aemeasurable,diffObs_law r t⟩).comp (u.law i)⟩
  rw [observedStat_tuple r t n s,← observedStat_tuple r t n v]
  congr 1
  funext z
  unfold observedStat actStat
  simp only [negMark_eq]
  rfl

/-- Joint experiment on actual signed Skellam observations at rates
(r,h/n). The normalized signed sum and the negative-count mark have
independent Gaussian and Poisson limits. -/
theorem joint_positive_face_limit {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (r h : ℝ≥0) (s : ∀ n, IIDSample (P n) (law r (h/n))) :
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((sqrt (n:ℝ))⁻¹*((∑ i∈Finset.range n,((s n).obs i ω:ℝ))-(n:ℝ)*(r:ℝ)),
        ∑ i∈Finset.range n,Lattice.escapeMark (Ici (0:ℤ)) ((s n).obs i ω)))
      atTop id P ((gaussianReal 0 r).prod (poissonMeasure (intensity r h))) := by
  have hm (n : ℕ) : AEMeasurable (observedStat r n (s n).obs) (P n) := by
    unfold observedStat
    have hf (i : ℕ) := (Measurable.of_discrete : Measurable (fun a : ℤ ↦ (a:ℝ))).comp_aemeasurable ((s n).law i).aemeasurable
    have hg (i : ℕ) := (Measurable.of_discrete : Measurable (Lattice.escapeMark (Ici (0:ℤ)))).comp_aemeasurable ((s n).law i).aemeasurable
    exact (((Finset.aemeasurable_fun_sum _ fun i _ ↦ hf i).sub aemeasurable_const).const_mul _).prodMk
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg i)
  change TendstoInDistribution (fun n ↦ observedStat r n (s n).obs) atTop id P _
  refine ⟨hm,aemeasurable_id,?_⟩
  apply (actStat_limit r h).tendsto.congr
  intro n
  apply Subtype.ext
  exact (observedStat_map r (h/n) (s n) n).symm

/-- Reflected orientation, using the positive nuisance rate coordinate
minus the signed mean and the wrong-positive count. -/
theorem joint_negative_face_limit {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (r h : ℝ≥0) (s : ∀ n, IIDSample (P n) (law (h/n) r)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((sqrt (n:ℝ))⁻¹*((∑ i∈Finset.range n,-((s n).obs i ω:ℝ))-(n:ℝ)*(r:ℝ)),
        ∑ i∈Finset.range n,Lattice.escapeMark (Iic (0:ℤ)) ((s n).obs i ω)))
      atTop id P ((gaussianReal 0 r).prod (poissonMeasure (intensity r h))) := by
  let u (n : ℕ) : IIDSample (P n) (law r (h/n)) :=
    ⟨fun i ω ↦ -((s n).obs i ω),
      (s n).independent.comp (fun _ ↦ Neg.neg) (fun _ ↦ Measurable.of_discrete),
      fun i ↦ by
        have H : HasLaw (Neg.neg : ℤ→ℤ) (law r (h/n)) (law (h/n) r) :=
          ⟨Measurable.of_discrete.aemeasurable,(reflection (h/n) r).symm⟩
        exact H.comp ((s n).law i)⟩
  have hmark (z : ℤ) : Lattice.escapeMark (Ici (0:ℤ)) (-z)=Lattice.escapeMark (Iic (0:ℤ)) z := by
    simp [Lattice.escapeMark]
  have H := joint_positive_face_limit r h u
  simp only [u,Int.cast_neg,hmark] at H
  exact H

end Asymptotics.SkellamLeakage
end
