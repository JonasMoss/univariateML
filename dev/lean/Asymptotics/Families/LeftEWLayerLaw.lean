module
public import Asymptotics.Families.LeftEWLayerSample

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWLayerLaw
open LeftLayerKernel LayerKernel
variable [LayerKernel]
open Twopiece4GedRaceConvergence Twopiece4GedProfilePath Twopiece4ExponentialRace
open Twopiece4UniformSoftmin Twopiece4GedPathLaw LeftEWLayerProcess LeftEWLayerSample LeftLayerRace

abbrev Window (d R S : ℝ) := Icc d R × Icc (0:ℝ) S

theorem markSum_cont {K : ℝ→ℝ} (hK : Continuous K) {n : ℕ} (hn : 0<n)
    {d R S : ℝ} (hd : 0<d) :
    Continuous (fun z : (Fin n→ℝ)×Window d R S ↦
      markSum K hn z.1 (z.2.1,z.2.2)) := by
  unfold markSum
  apply continuous_finsetSum
  intro i _
  apply hK.comp (continuous_exp.comp _)
  apply (continuous_subtype_val.comp continuous_snd.snd).add
  exact (((first_continuous hn).comp continuous_fst).sub
    ((continuous_apply i).comp continuous_fst)).div
    (continuous_subtype_val.comp continuous_snd.fst) (fun z ↦ (hd.trans_le z.2.1.prop.1).ne')

theorem markGain_cont {n : ℕ} (hn : 0<n) {d R S : ℝ} (hd : 0<d) :
    Continuous (fun z : (Fin n→ℝ)×Window d R S ↦
      markGain hn z.1 1 (z.2.1,z.2.2)) := by
  unfold markGain
  have h1 : Continuous (fun z : (Fin n→ℝ)×Window d R S ↦ (z.2.1:ℝ)) :=
    continuous_subtype_val.comp continuous_snd.fst
  have h2 : Continuous (fun z : (Fin n→ℝ)×Window d R S ↦ (z.2.2:ℝ)) :=
    continuous_subtype_val.comp continuous_snd.snd
  exact (((h1.const_mul 1).mul h2).sub (markSum_cont loss_continuous hn hd)).add
    (((h1.const_mul 1).div_const _).mul (markSum_cont err_continuous hn hd))

noncomputable def markPath (d R S : ℝ) (hd : 0<d) (n : ℕ) (x : Fin n→ℝ) :
    C(Window d R S,ℝ) :=
  if hn : 0<n then ⟨fun p ↦ markGain hn x 1 (p.1,p.2),
    (markGain_cont hn hd).comp (continuous_const.prodMk continuous_id)⟩ else 0

theorem markPath_measurable (d R S : ℝ) (hd : 0<d) (n : ℕ) : Measurable (markPath d R S hd n) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro p
  by_cases hn : 0<n
  · simp only [markPath,dite_eq_left hn,ContinuousMap.coe_mk]
    exact ((markGain_cont hn hd).comp (continuous_id.prodMk continuous_const)).measurable
  · simp [markPath,hn]

theorem markSum_perm (K : ℝ→ℝ) {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    (e : Equiv.Perm (Fin n)) (p : ℝ×ℝ) : markSum K hn (x ∘ e) p=markSum K hn x p := by
  unfold markSum
  rw [first_perm hn e x]
  exact Equiv.sum_comp e (fun i ↦ K (exp (p.2+(first hn x-x i)/p.1)))

theorem markPath_perm (d R S : ℝ) (hd : 0<d) (n : ℕ) (x : Fin n→ℝ)
    (e : Equiv.Perm (Fin n)) : markPath d R S hd n (x ∘ e)=markPath d R S hd n x := by
  by_cases hn : 0<n
  · ext p
    simp only [markPath,dite_eq_left hn,ContinuousMap.coe_mk,markGain,
      markSum_perm]
  · simp [markPath,hn]

noncomputable def racePath (d R S : ℝ) (hd : 0<d) (n : ℕ) (x : ℕ→ℝ) :=
  markPath d R S hd n (arrivals n (1/(n:ℝ)) (fun i ↦ x i.val))

theorem racePath_measurable (d R S : ℝ) (hd : 0<d) (n : ℕ) :
    Measurable (racePath d R S hd n) :=
  (markPath_measurable d R S hd n).comp ((arrivals_measurable n _).comp
    (Measurable.of_eval fun j ↦ measurable_pi_apply j.val))

def good : Set (ℕ→ℝ) := {x | (∀ j,0<x j) ∧ (headTail x).1∈goodTail}

theorem good_measurable : MeasurableSet good := by
  have h : MeasurableSet {x : ℕ→ℝ | ∀ j,0<x j} := by
    rw [show {x : ℕ→ℝ | ∀ j,0<x j}= ⋂ j, (fun x : ℕ→ℝ ↦ x j) ⁻¹' Ioi 0 by ext x; simp]
    exact MeasurableSet.iInter fun j ↦ measurableSet_Ioi.preimage (measurable_pi_apply j)
  exact h.inter (goodTail_measurable.preimage (measurable_fst.comp headTail_measurable))

theorem good_ae : ∀ᵐ x ∂stdExpSpace,x∈good := by
  filter_upwards [raw_positive,tail_good] with x hx ht
  exact ⟨hx,ht⟩

theorem coupled_uniform {d R S : ℝ} (hd : 0<d) (hR : 0<R) (hS : 0≤S)
    {x : ℕ→ℝ} (hx : x∈good) :
    TendstoUniformly (fun n (p : Window d R S) ↦ racePath d R S hd n x p)
      (fun p ↦ limitGain x (p.1,p.2)) atTop := by
  have h := raceGain_uniform hx.1 hR hS (gap_summable x hx.1 hx.2 hR)
    (r:=fun _ ↦ 1) tendsto_const_nhds
  rw [Metric.tendstoUniformlyOn_iff] at h
  rw [Metric.tendstoUniformly_iff]
  intro ε hε
  filter_upwards [h ε hε,eventually_gt_atTop (0:ℕ)] with n hn hn' p
  have H := hn ((p.1:ℝ),(p.2:ℝ)) ⟨⟨hd.le.trans p.1.prop.1,p.1.prop.2⟩,p.2.prop⟩
  simpa only [racePath,markPath,dite_eq_left hn',ContinuousMap.coe_mk,
    markGain_race hn' x hx.1 1 ((p.1:ℝ),(p.2:ℝ)) (hd.trans_le p.1.prop.1)] using H

noncomputable def limitPath (d R S : ℝ) (hd : 0<d) (hR : 0<R) (hS : 0≤S)
    (x : ℕ→ℝ) : C(Window d R S,ℝ) := by
  classical
  exact if hx : x∈good then ⟨fun p ↦ limitGain x (p.1,p.2),
    (coupled_uniform hd hR hS hx).continuous (Frequently.of_forall fun n ↦ (racePath d R S hd n x).continuous)⟩
    else 0

theorem limitPath_measurable (d R S : ℝ) (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    Measurable (limitPath d R S hd hR hS) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro p
  have h : Measurable (fun x : ℕ→ℝ ↦ limitGain x (p.1,p.2)) := by
    unfold limitGain transformedLimit
    apply measurable_const.sub
    apply Measurable.tsum
    intro i
    have hg : Measurable (fun x : ℕ→ℝ ↦ gap x i) := by
      unfold gap
      exact Finset.measurable_fun_sum _ fun j _ ↦ measurable_pi_apply _
    unfold heat
    simp only [Prod.fst,Prod.snd,ite_eq_right (hd.trans_le p.1.prop.1).ne']
    exact loss_continuous.measurable.comp (measurable_const.mul
      ((hg.neg.div_const (p.1:ℝ)).exp))
  classical
  have H : Measurable (fun x : ℕ→ℝ ↦ if x∈good then limitGain x (p.1,p.2) else 0) :=
    h.ite good_measurable measurable_const
  convert H using 1
  funext x
  by_cases hx : x∈good <;> simp [limitPath,hx]

theorem coupled_limit {d R S : ℝ} (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    ∀ᵐ x ∂stdExpSpace,Tendsto (fun n ↦ racePath d R S hd n x) atTop
      (𝓝 (limitPath d R S hd hR hS x)) := by
  filter_upwards [good_ae] with x hx
  rw [ContinuousMap.tendsto_iff_tendstoUniformly]
  simpa only [limitPath,dite_eq_left hx,ContinuousMap.coe_mk] using coupled_uniform hd hR hS hx

theorem race_law (d R S : ℝ) (hd : 0<d) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (racePath d R S hd n) =
      (product n (1/(n:ℝ))).map (markPath d R S hd n) := by
  have hp := prefix_law n
  have hm : Measurable (fun x : ℕ→ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  let path := markPath d R S hd n
  have hpath := markPath_measurable d R S hd n
  have ha := hpath.comp (arrivals_measurable n (1/(n:ℝ)))
  have hr : 0<1/(n:ℝ) := by positivity
  change stdExpSpace.map ((path ∘ arrivals n (1/(n:ℝ))) ∘ (fun w i ↦ w i.val))=_
  rw [← Measure.map_map ha hm,hp]
  ext A hA
  rw [Measure.map_apply ha hA,Measure.map_apply hpath hA]
  let F (x : Fin n→ℝ) := (path ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) x
  have hF : Measurable F := measurable_const.indicator (hpath hA)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : F (x ∘ e)=F x := by
    have hmem : (x ∘ e)∈path ⁻¹' A ↔ x∈path ⁻¹' A := by
      change markPath d R S hd n (x ∘ e)∈A ↔ markPath d R S hd n x∈A
      rw [markPath_perm]
    by_cases hx : x∈path ⁻¹' A
    · unfold F; rw [indicator_of_mem hx,indicator_of_mem (hmem.mpr hx)]; rfl
    · unfold F; rw [indicator_of_notMem hx,indicator_of_notMem (fun h ↦ hx (hmem.mp h))]
  have hh := arrivals_lintegral n hr F hF hsym
  have he : (fun x ↦ F (arrivals n (1/(n:ℝ)) x))=
      ((path ∘ arrivals n (1/(n:ℝ))) ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) := by
    funext x
    rfl
  rw [he,lintegral_indicator_one (ha hA)] at hh
  rw [show F=(path ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) by rfl,
    lintegral_indicator_one (hpath hA)] at hh
  exact hh

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def samplePath (d R S : ℝ) (hd : 0<d) (s : IIDSample P (expMeasure a))
    (n : ℕ) (w : Ω) := markPath d R S hd n (LeftGammaRace.marks s n w)

/-- Unprofiled two-coordinate EW layer process on every positive-width
compact window; exact exponential-race law, not a Poisson heuristic. -/
theorem sample_path_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    {d R S : ℝ} (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    TendstoInDistribution (samplePath d R S hd s) atTop (limitPath d R S hd hR hS)
      (fun _ ↦ P) stdExpSpace := by
  have h := tendstoInDistribution_of_ae_tendsto
    (fun n ↦ (racePath_measurable d R S hd n).aemeasurable)
    (limitPath_measurable d R S hd hR hS).aemeasurable (coupled_limit hd hR hS)
  refine ⟨fun n ↦ (markPath_measurable d R S hd n).comp_aemeasurable (LeftGammaRace.marks_measurable s n),
    (limitPath_measurable d R S hd hR hS).aemeasurable,?_⟩
  apply h.tendsto.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change stdExpSpace.map (racePath d R S hd n)=P.map (samplePath d R S hd s n)
  rw [race_law d R S hd hn]
  change _=P.map (markPath d R S hd n ∘ LeftGammaRace.marks s n)
  rw [← AEMeasurable.map_map_of_aemeasurable (markPath_measurable d R S hd n).aemeasurable
    (LeftGammaRace.marks_measurable s n),LeftGammaRace.marks_law ha s hn]

#print axioms sample_path_limit
end Asymptotics.LeftEWLayerLaw
