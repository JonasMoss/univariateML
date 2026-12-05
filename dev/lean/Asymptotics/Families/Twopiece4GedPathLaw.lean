module
public import Asymptotics.Families.Twopiece4GedProfilePath
public import Asymptotics.Families.RateupWindowArgmax
import TauCeti.Probability.Independence.InfinitePi
import Mathlib.MeasureTheory.Function.ConvergenceInDistribution

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4GedPathLaw
open Twopiece4GedRaceConvergence Twopiece4UniformSoftmin Twopiece4ExponentialRace Twopiece4GedProfilePath

abbrev Z := (ℕ→ℝ)×(ℝ×ℝ)
noncomputable def law : Measure Z := stdExpSpace.prod ((expMeasure 1).prod (expMeasure 1))
instance : IsProbabilityMeasure law := by
  unfold law
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  infer_instance

def headTail (x : ℕ→ℝ) : Z := (fun j ↦ x (j+2),(x 0,x 1))

theorem headTail_measurable : Measurable headTail :=
  (Measurable.of_eval fun j ↦ measurable_pi_apply (j+2)).prodMk
    ((measurable_pi_apply 0).prodMk (measurable_pi_apply 1))

theorem headTail_law : stdExpSpace.map headTail=law := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  let e : ℕ→ℕ := fun j ↦ j+2
  let g : Fin 2→ℕ := Fin.val
  have hd : Disjoint (range e) (range g) := by
    rw [Set.disjoint_left]
    rintro a ⟨j,rfl⟩ ⟨i,hi⟩
    have h := i.isLt
    dsimp [g,e] at hi
    omega
  have h := TauCeti.Probability.infinitePi_map_pair_comp
    (fun _ : ℕ ↦ expMeasure 1) (e:=e) (g:=g) Fin.val_injective hd
  rw [Measure.map_infinitePi_infinitePi_of_inj (show Function.Injective e from add_left_injective 2),
    Measure.infinitePi_eq_pi (fun _ : Fin 2 ↦ expMeasure 1)] at h
  let f (x : Fin 2→ℝ) : ℝ×ℝ := (x 0,x 1)
  have hf : Measurable f := (measurable_pi_apply 0).prodMk (measurable_pi_apply 1)
  have hP : (Measure.pi fun _ : Fin 2 ↦ expMeasure 1).map f=(expMeasure 1).prod (expMeasure 1) := by
    have hi := (iIndepFun_pi (μ:=fun _ : Fin 2 ↦ expMeasure 1) (fun _ ↦ aemeasurable_id)).indepFun
      (show (0:Fin 2)≠1 by decide)
    have hmap := hi.map_prod_eq_prod_map_map (measurable_pi_apply 0).aemeasurable (measurable_pi_apply 1).aemeasurable
    rw [(measurePreserving_eval (fun _ : Fin 2 ↦ expMeasure 1) 0).map_eq,
      (measurePreserving_eval (fun _ : Fin 2 ↦ expMeasure 1) 1).map_eq] at hmap
    exact hmap
  have hh := congrArg (fun μ : Measure ((ℕ→ℝ)×(Fin 2→ℝ)) ↦ μ.map (Prod.map id f)) h
  rw [← Measure.map_prod_map _ _ measurable_id hf,Measure.map_id,hP] at hh
  have hm : Measurable (fun x : ℕ→ℝ ↦ (fun a : ℕ ↦ x (e a),fun b : Fin 2 ↦ x (g b))) :=
    (Measurable.of_eval fun j ↦ measurable_pi_apply (e j)).prodMk
      (Measurable.of_eval fun j ↦ measurable_pi_apply (g j))
  rw [Measure.map_map (measurable_id.prodMap hf) hm] at hh
  rw [stdExpSpace_def,law,stdExpSpace_def]
  exact hh

theorem raw_positive : ∀ᵐ x ∂stdExpSpace,∀ j,0<x j := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  apply ae_all_iff.2
  intro j
  rw [stdExpSpace_def]
  exact TauCeti.Probability.ae_pos_of_hasLaw_expMeasure
    (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ expMeasure 1) j).hasLaw

theorem tail_good : ∀ᵐ x ∂stdExpSpace,(headTail x).1∈goodTail := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have h : ∀ᵐ z ∂law,z.1∈goodTail := by
    unfold law
    apply (Measure.ae_prod_iff_ae_ae (goodTail_measurable.preimage measurable_fst)).2
    exact goodTail_ae.mono fun w hw ↦ ae_of_all _ fun _ ↦ hw
  rw [← headTail_law] at h
  exact ae_of_ae_map headTail_measurable.aemeasurable h

theorem gap_eq (x : ℕ→ℝ) (hx : ∀ j,0<x j) (i : ℕ) :
    gap x i=x 1+offset (headTail x).1 i := by
  unfold gap offset
  rw [Finset.sum_range_succ']
  simp only [Nat.zero_add]
  rw [add_comm (∑ k ∈ Finset.range i, x (k+1+1)) (x 1)]
  congr 1
  apply Finset.sum_congr rfl
  intro j _
  have h : 0<(headTail x).1 j := hx (j+2)
  rw [stdPoissonInterarrival_def,ite_eq_left h,Real.coe_toNNReal _ h.le]
  congr 1

theorem limiting_path_eval (R : ℝ) (hR : 0<R) (x : ℕ→ℝ) (hx : ∀ j,0<x j)
    (hw : (headTail x).1∈goodTail) (τ : Icc (0:ℝ) R) :
    poissonPath R hR (headTail x) τ=
      x 0+(eulerMascheroniConstant-1)*τ+τ*log τ-τ*log (1+limitTail x τ) := by
  have ht : (headTail x).2.1<(headTail x).2.1+(headTail x).2.2 := by
    change x 0<x 0+x 1
    linarith [hx 1]
  unfold poissonPath
  rw [dite_eq_left hw,trianglePath_eval _ _ hR _ ht]
  unfold edgeProfile tail limitTail
  change x 0+(eulerMascheroniConstant-1)*τ+τ*log τ-τ*log (1+∑' i,if (τ:ℝ)=0 then 0 else
    exp ((x 0-(x 0+x 1+offset (headTail x).1 i))/τ))=_
  simp only [heat,gap_eq x hx]
  congr 4
  apply tsum_congr
  intro i
  congr 1
  ring

theorem gap_summable (x : ℕ→ℝ) (hx : ∀ j,0<x j) (hw : (headTail x).1∈goodTail)
    {R : ℝ} (hR : 0<R) : Summable (fun i ↦ exp (-gap x i/R)) := by
  convert (offset_summable hw hR).mul_left (exp (-x 1/R)) using 1
  ext i
  rw [gap_eq x hx,← exp_add]
  congr 1
  ring

noncomputable def racePath (R : ℝ) (n : ℕ) (w : ℕ→ℝ) :=
  path R n (arrivals n (1/(n:ℝ)) (fun j ↦ w j.val))

theorem racePath_measurable (R : ℝ) (n : ℕ) : Measurable (racePath R n) :=
  (path_measurable R n).comp ((arrivals_measurable n _).comp
    (Measurable.of_eval fun j ↦ measurable_pi_apply j.val))

theorem coupled_path_limit {R : ℝ} (hR : 0<R) :
    ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ racePath R n w) atTop
      (𝓝 (poissonPath R hR (headTail w))) := by
  filter_upwards [raw_positive,tail_good] with w hw hgood
  have h := race_profile_uniform hw hR (gap_summable w hw hgood hR)
  rw [Metric.tendstoUniformlyOn_iff] at h
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [h (ε/2) (half_pos hε),eventually_gt_atTop (0:ℕ)] with n hn hn'
  rw [dist_eq_norm]
  apply lt_of_le_of_lt _ (half_lt_self hε)
  rw [ContinuousMap.norm_le _ (half_pos hε).le]
  intro τ
  have hc := hn (τ:ℝ) τ.property
  rw [dite_eq_left hn'] at hc
  rw [ContinuousMap.sub_apply,racePath,path_eval hn',limiting_path_eval R hR w hw hgood,Real.norm_eq_abs]
  rw [Real.dist_eq,abs_sub_comm] at hc
  exact hc.le


theorem prefix_law (n : ℕ) :
    stdExpSpace.map (fun x : ℕ→ℝ ↦ fun i : Fin n ↦ x i.val)=product n 1 := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  rw [stdExpSpace_def,Measure.map_infinitePi_infinitePi_of_inj Fin.val_injective,
    Measure.infinitePi_eq_pi,product]

theorem racePath_law (R : ℝ) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (racePath R n)=(product n (1/(n:ℝ))).map (path R n) := by
  have hp := prefix_law n
  have hm : Measurable (fun x : ℕ→ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have ha := (path_measurable R n).comp (arrivals_measurable n (1/(n:ℝ)))
  have hr : 0<1/(n:ℝ) := by positivity
  change stdExpSpace.map ((path R n ∘ arrivals n (1/(n:ℝ))) ∘ (fun w i ↦ w i.val))=_
  rw [← Measure.map_map ha hm,hp]
  ext A hA
  rw [Measure.map_apply ha hA,Measure.map_apply (path_measurable R n) hA]
  let F (x : Fin n→ℝ) := ((path R n) ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) x
  have hF : Measurable F := measurable_const.indicator ((path_measurable R n) hA)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : F (x ∘ e)=F x := by
    have hmem : (x ∘ e)∈path R n ⁻¹' A ↔ x∈path R n ⁻¹' A := by
      change path R n (x ∘ e)∈A ↔ path R n x∈A
      rw [path_perm]
    by_cases hx : x∈path R n ⁻¹' A
    · unfold F; rw [indicator_of_mem hx,indicator_of_mem (hmem.mpr hx)]; rfl
    · unfold F; rw [indicator_of_notMem hx,indicator_of_notMem (fun h ↦ hx (hmem.mp h))]
  have hh := arrivals_lintegral n hr F hF hsym
  have he : (fun x ↦ F (arrivals n (1/(n:ℝ)) x))=
      ((path R n ∘ arrivals n (1/(n:ℝ))) ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) := by
    funext x
    rfl
  rw [he,lintegral_indicator_one (ha hA)] at hh
  rw [show F=(path R n ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) by rfl,
    lintegral_indicator_one ((path_measurable R n) hA)] at hh
  exact hh

section Sample
open Threshold Twopiece4GedMarkProfile
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ ρ : ℝ}
noncomputable def sampleMarks (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) (w : Ω) : Fin n→ℝ :=
  fun i ↦ mark (fun j : Fin n ↦ s.obs j w) μ ρ i

omit [IsProbabilityMeasure P] in
theorem sampleMarks_measurable (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) :
    AEMeasurable (sampleMarks s n) P := by
  apply AEMeasurable.of_eval
  intro i
  exact ((show Measurable (fun x : ℝ ↦ -(n:ℝ)*log (|x-μ|/ρ)) by fun_prop).comp_aemeasurable
    (s.law i).aemeasurable)

theorem sampleMarks_law (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n) :
    P.map (sampleMarks s n)=product n (1/(n:ℝ)) := by
  let f (x : ℝ) := -(n:ℝ)*log (|x-μ|/ρ)
  have hf : Measurable f := by unfold f; fun_prop
  have h : iIndepFun (fun i : Fin n ↦ fun w ↦ sampleMarks s n w i) P := (s.independent.precomp (Fin.val_injective (n:=n))).comp (fun _ : Fin n ↦ f) (fun _ ↦ hf)
  have hl (i : Fin n) : P.map (fun w ↦ sampleMarks s n w i)=expMeasure (1/(n:ℝ)) := by
    change P.map (f ∘ s.obs i.val)=_
    rw [← AEMeasurable.map_map_of_aemeasurable hf.aemeasurable (s.law i).aemeasurable,
      (s.law i).map_eq,log_mark_law hρ (Nat.cast_pos.mpr hn)]
  rw [show P.map (sampleMarks s n)=Measure.pi (fun i : Fin n ↦ P.map (fun w ↦ sampleMarks s n w i)) from
    (iIndepFun_iff_map_fun_eq_pi_map (fun i : Fin n ↦ (hf.comp_aemeasurable (s.law i).aemeasurable))).1 h]
  simp_rw [hl,product]

noncomputable def samplePath (R : ℝ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) (w : Ω) :=
  path R n (sampleMarks s n w)

/-- The entire profiled likelihood on a compact inverse-shape window
converges in law to the canonical Poisson profile, including zero. -/
theorem sample_path_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (samplePath R s) atTop (poissonPath R hR) (fun _ ↦ P) law := by
  have h := tendstoInDistribution_of_ae_tendsto
    (fun n ↦ (racePath_measurable R n).aemeasurable)
    ((poissonPath_measurable R hR).comp headTail_measurable).aemeasurable (coupled_path_limit hR)
  refine ⟨fun n ↦ (path_measurable R n).comp_aemeasurable (sampleMarks_measurable s n),
    (poissonPath_measurable R hR).aemeasurable,?_⟩
  have hlim := h.tendsto
  have he : stdExpSpace.map (poissonPath R hR ∘ headTail)=law.map (poissonPath R hR) := by
    rw [← Measure.map_map (poissonPath_measurable R hR) headTail_measurable,headTail_law]
  have hlim' : (⟨stdExpSpace.map (poissonPath R hR ∘ headTail),inferInstance⟩ :
      ProbabilityMeasure C(↑(Icc (0:ℝ) R),ℝ))=⟨law.map (poissonPath R hR),inferInstance⟩ :=
    Subtype.ext he
  rw [hlim'] at hlim
  apply hlim.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change stdExpSpace.map (racePath R n)=P.map (samplePath R s n)
  rw [racePath_law R hn]
  change _=P.map (path R n ∘ sampleMarks s n)
  rw [← AEMeasurable.map_map_of_aemeasurable (path_measurable R n).aemeasurable (sampleMarks_measurable s n),
    sampleMarks_law hρ s hn]

end Sample

#print axioms sample_path_limit
#print axioms headTail_law
#print axioms coupled_path_limit
end Asymptotics.Twopiece4GedPathLaw
