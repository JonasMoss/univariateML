module

public import Asymptotics.Families.RateupSubcriticalArgmax
import all Asymptotics.Families.RateupSubcriticalArgmax
import all Asymptotics.Families.RateupGaussianProcess
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic
import Mathlib.Topology.ContinuousMap.SecondCountableSpace
import Mathlib.MeasureTheory.Constructions.KolmogorovExtension

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupGlobalWindows

local notation "K" => Metric.closedBall (0:ℝ) 1
local notation "F" => C(K,ℝ)

theorem abs_le_unit (x : K) : |(x:ℝ)|≤1 := by
  have h : dist (x:ℝ) 0≤1 := x.property
  simpa [Real.dist_eq] using h

/-- Change the representative unit interval to a smaller physical window. -/
noncomputable def rescale (r s : ℝ) (hr : 0<r) (h : r≤s) : C(K,K) :=
  ⟨fun t ↦ ⟨r/s*(t:ℝ), by
    rw [mem_closedBall,Real.dist_eq,sub_zero,abs_mul,abs_of_nonneg (div_nonneg hr.le (hr.trans_le h).le)]
    exact (mul_le_of_le_one_right (div_nonneg hr.le (hr.trans_le h).le) (abs_le_unit t)).trans
      ((div_le_one (hr.trans_le h)).mpr h)⟩,
    (continuous_const.mul continuous_subtype_val).subtype_mk _⟩

noncomputable def shrink (r s : ℝ) (hr : 0<r) (h : r≤s) (f : F) : F :=
  f.comp (rescale r s hr h)

theorem shrink_continuous (r s : ℝ) (hr : 0<r) (h : r≤s) :
    Continuous (shrink r s hr h) := ContinuousMap.continuous_precomp _

theorem shrink_self (r : ℝ) (hr : 0<r) (f : F) :
    shrink r r hr le_rfl f=f := by
  ext t
  have he : rescale r r hr le_rfl t=t := by
    apply Subtype.ext
    change r/r*(t:ℝ)=_
    rw [div_self hr.ne',one_mul]
  exact congrArg f he

theorem shrink_comp {r s u : ℝ} (hr : 0<r) (hrs : r≤s) (hsu : s≤u) (f : F) :
    shrink r s hr hrs (shrink s u (hr.trans_le hrs) hsu f)=shrink r u hr (hrs.trans hsu) f := by
  ext t
  apply congrArg f
  apply Subtype.ext
  change s/u*(r/s*(t:ℝ))=r/u*(t:ℝ)
  field_simp [(hr.trans_le hrs).ne',(hr.trans_le (hrs.trans hsu)).ne']

noncomputable def radius (n : ℕ) : ℝ := (n:ℝ)+1
theorem radius_pos (n : ℕ) : 0<radius n := by unfold radius; positivity
theorem radius_mono : Monotone radius := by intro m n h; unfold radius; gcongr
theorem radius_tendsto : Tendsto radius atTop atTop := by
  unfold radius
  exact tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop

/-- Projective finite law from the largest window in a finite set. -/
noncomputable def nestedMarginal (Q : ℕ→ProbabilityMeasure F) (I : Finset ℕ) : Measure (I→F) :=
  (Q (I.sup id) : Measure F).map (fun f i ↦
    shrink (radius i) (radius (I.sup id)) (radius_pos _) (radius_mono (Finset.le_sup (f:=id) i.property)) f)

theorem nestedMarginal_map_measurable (I : Finset ℕ) :
    Measurable (fun (f : F) (i : I) ↦
      shrink (radius i) (radius (I.sup id)) (radius_pos _) (radius_mono (Finset.le_sup (f:=id) i.property)) f) :=
  Measurable.of_eval fun i ↦ (shrink_continuous _ _ _ _).measurable

instance (Q : ℕ→ProbabilityMeasure F) (I : Finset ℕ) : IsProbabilityMeasure (nestedMarginal Q I) := by
  unfold nestedMarginal
  exact (Measure.isProbabilityMeasure_map_iff (nestedMarginal_map_measurable I).aemeasurable).mpr inferInstance

theorem nestedMarginal_projective (Q : ℕ→ProbabilityMeasure F)
    (hQ : ∀ m n (hmn : m≤n), (Q n : Measure F).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn))=Q m) :
    IsProjectiveMeasureFamily (α:=fun _ : ℕ ↦ F) (nestedMarginal Q) := by
  intro I J hJI
  unfold nestedMarginal
  have hm : Measurable (Finset.restrict₂ («π» := fun _ : ℕ ↦ F) hJI) := Finset.measurable_restrict₂ _
  rw [Measure.map_map hm (nestedMarginal_map_measurable I)]
  have hsup : J.sup id≤I.sup id := Finset.sup_mono hJI
  rw [← hQ _ _ hsup]
  rw [Measure.map_map (nestedMarginal_map_measurable J) (shrink_continuous _ _ _ _).measurable]
  congr 1
  funext f i
  exact shrink_comp (radius_pos _) (radius_mono (Finset.le_sup (f:=id) i.property)) (radius_mono hsup) f

noncomputable def nestedLaw (Q : ℕ→ProbabilityMeasure F)
    (hQ : ∀ m n (hmn : m≤n), (Q n : Measure F).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn))=Q m) :
    Measure (ℕ→F) := projectiveLimit (nestedMarginal Q) (nestedMarginal_projective Q hQ)

instance (Q : ℕ→ProbabilityMeasure F)
    (hQ : ∀ m n (hmn : m≤n), (Q n : Measure F).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn))=Q m) :
    IsProbabilityMeasure (nestedLaw Q hQ) := isProbabilityMeasure_projectiveLimit _

theorem nestedLaw_marginal (Q : ℕ→ProbabilityMeasure F)
    (hQ : ∀ m n (hmn : m≤n), (Q n : Measure F).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn))=Q m) (I : Finset ℕ) :
    (nestedLaw Q hQ).map I.restrict=nestedMarginal Q I :=
  isProjectiveLimit_projectiveLimit (nestedMarginal_projective Q hQ) I

theorem nestedLaw_eval (Q : ℕ→ProbabilityMeasure F)
    (hQ : ∀ m n (hmn : m≤n), (Q n : Measure F).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn))=Q m) (n : ℕ) :
    (nestedLaw Q hQ).map (fun f ↦ f n) = Q n := by
  let I : Finset ℕ := {n}
  let i : I := ⟨n,by simp [I]⟩
  have h := congrArg (Measure.map (fun g : I→F ↦ g i)) (nestedLaw_marginal Q hQ I)
  have hm : Measurable (I.restrict : (ℕ→F)→I→F) := Finset.measurable_restrict _
  have heval : Measurable (fun f : I→F ↦ f i) := measurable_pi_apply i
  rw [Measure.map_map heval hm] at h
  unfold nestedMarginal at h
  rw [Measure.map_map heval (nestedMarginal_map_measurable I)] at h
  have he : I.sup id=n := by simp [I]
  change (nestedLaw Q hQ).map (fun f ↦ f n) =
    (Q (I.sup id) : Measure F).map (fun f ↦ shrink (radius n) (radius (I.sup id)) (radius_pos _) (radius_mono (Finset.le_sup (f:=id) i.property)) f) at h
  exact h.trans (hQ n (I.sup id) (Finset.le_sup (f:=id) i.property))

theorem nestedLaw_coherent (Q : ℕ→ProbabilityMeasure F)
    (hQ : ∀ m n (hmn : m≤n), (Q n : Measure F).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn))=Q m) :
    ∀ᵐ f ∂nestedLaw Q hQ, ∀ m n (hmn : m≤n),
      shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn) (f n)=f m := by
  apply ae_all_iff.mpr
  intro m
  apply ae_all_iff.mpr
  intro n
  by_cases hmn : m≤n
  · suffices H : ∀ᵐ f ∂nestedLaw Q hQ,
        shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn) (f n)=f m by
      exact H.mono fun f hf _ ↦ hf
    let I : Finset ℕ := {m,n}
    let i : I := ⟨m,by simp [I]⟩
    let j : I := ⟨n,by simp [I]⟩
    let A : Set (I→F) := {g | shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn) (g j)=g i}
    have hA : MeasurableSet A := measurableSet_eq_fun ((shrink_continuous _ _ _ _).measurable.comp (measurable_pi_apply j)) (measurable_pi_apply i)
    have h := nestedLaw_marginal Q hQ I
    have hm : Measurable (I.restrict : (ℕ→F)→I→F) := Finset.measurable_restrict _
    change ∀ᵐ (f : ℕ→F) ∂nestedLaw Q hQ, (I.restrict f : I→F)∈A
    apply (ae_map_iff hm.aemeasurable hA).mp
    rw [h]
    unfold nestedMarginal
    apply (ae_map_iff (nestedMarginal_map_measurable I).aemeasurable hA).mpr
    apply ae_of_all
    intro f
    change shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn)
      (shrink (radius n) (radius (I.sup id)) (radius_pos _) (radius_mono (Finset.le_sup (f:=id) j.property)) f) =
      shrink (radius m) (radius (I.sup id)) (radius_pos _) (radius_mono (Finset.le_sup (f:=id) i.property)) f
    exact shrink_comp _ _ _ _
  · exact ae_of_all _ fun f hh ↦ (hmn hh).elim

/-- The joint restrictions of actual local criteria are exact.
Consequently the compact limiting laws are compatible. -/
theorem criterion_consistency {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
    (sample : IIDSample P ν) (ℓ : X→ℝ→ℝ) (θ v : ℝ)
    (W : ℝ→ProbabilityMeasure F)
    (hW : ∀ R>0,∃ G : ℕ→Ω→F,
      (∀ n w t,G n w t=∑ i ∈ Finset.range n,
        (ℓ (sample.obs i w) (θ+Cusp.subcriticalStep v n*(R*t))-ℓ (sample.obs i w) θ)) ∧
      TendstoInDistribution G atTop id (fun _ ↦ P) (W R : Measure F)) :
    ∀ r s (hr : 0<r) (hrs : r≤s), (W s : Measure F).map (shrink r s hr hrs)=W r := by
  intro r s hr hrs
  obtain ⟨G,hG,hlim⟩ := hW r hr
  obtain ⟨H,hH,hl⟩ := hW s (hr.trans_le hrs)
  have hh := hl.continuous_comp (shrink_continuous r s hr hrs)
  have he (n : ℕ) (w : Ω) : shrink r s hr hrs (H n w)=G n w := by
    ext t
    change H n w (rescale r s hr hrs t)=G n w t
    rw [hH,hG]
    have he : s*((rescale r s hr hrs t:K):ℝ)=r*(t:ℝ) := by
      change s*(r/s*(t:ℝ))=_
      field_simp [(hr.trans_le hrs).ne']
    rw [he]
  have hh' := hh.congr (fun n ↦ ae_of_all _ fun w ↦ he n w) (ae_of_all _ fun _ ↦ rfl)
  have h := tendsto_nhds_unique hh'.tendsto hlim.tendsto
  simpa using congrArg (fun p : ProbabilityMeasure F ↦ (p : Measure F)) h

/-- Compatibility does not depend on the choice of a continuous-path
Gaussian law with the specified finite marginals. -/
theorem fractional_windows_compatible {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
    (sample : IIDSample P ν) (ℓ : X→ℝ→ℝ) (θ v J : ℝ) (hv : 0<v)
    (Q : ℝ→ProbabilityMeasure F)
    (hQ : ∀ R>0,∀ I : Finset K,(Q R : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
      RateupGaussianProcess.gaussianMarginal (RateupSubcriticalArgmax.kernel (2*v+1) J R) I)
    (hwindow : ∀ R>0,∃ (G : ℕ→Ω→F) (Q' : ProbabilityMeasure F),
      (∀ n w t,G n w t=∑ i ∈ Finset.range n,
        (ℓ (sample.obs i w) (θ+Cusp.subcriticalStep v n*(R*t))-ℓ (sample.obs i w) θ)) ∧
      TendstoInDistribution G atTop (fun f : F ↦ f+RateupSubcriticalArgmax.drift (2*v+1) J R (by linarith))
        (fun _ ↦ P) (Q' : Measure F) ∧
      (∀ I : Finset K,(Q' : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
        RateupGaussianProcess.gaussianMarginal (RateupSubcriticalArgmax.kernel (2*v+1) J R) I)) :
    ∀ r s (hr : 0<r) (hrs : r≤s),
      (RateupSubcriticalArgmax.windowCriterionLaw (2*v+1) J s (by linarith) (Q s) : Measure F).map (shrink r s hr hrs)=
      RateupSubcriticalArgmax.windowCriterionLaw (2*v+1) J r (by linarith) (Q r) := by
  classical
  let W (R : ℝ) := RateupSubcriticalArgmax.windowCriterionLaw (2*v+1) J R (by linarith) (Q R)
  apply criterion_consistency sample ℓ θ v W
  intro R hR
  obtain ⟨G,Q',hG,hl,hF⟩ := hwindow R hR
  have he : Q'=Q R := by
    letI : IsProbabilityMeasure (Q' : Measure F) := Q'.property
    letI : IsProbabilityMeasure (Q R : Measure F) := (Q R).property
    apply Subtype.ext
    exact RateupFunctionalLimit.measure_ext_evaluations (Q' : Measure F) (Q R : Measure F) (fun I ↦ (hF I).trans (hQ R hR I).symm)
  subst Q'
  refine ⟨G,hG,hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (⟨(W R : Measure F).map id,inferInstance⟩ : ProbabilityMeasure F)=W R := by apply Subtype.ext; simp
  rw [he]
  exact hl.tendsto


/-- Physical point of a unit window. -/
noncomputable def unitPoint (n : ℕ) (x : ℝ) (hx : |x|≤radius n) : K :=
  ⟨x/radius n,by rw [mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos (radius_pos n)]
                 exact (div_le_one (radius_pos n)).mpr hx⟩

theorem point_exists (x : ℝ) : |x|<radius ⌈|x|⌉₊ := by
  unfold radius
  linarith [Nat.le_ceil |x|]

noncomputable def globalValue (f : ℕ→F) (x : ℝ) : ℝ :=
  f ⌈|x|⌉₊ (unitPoint _ x (point_exists x).le)

theorem globalValue_measurable (x : ℝ) : Measurable (fun f : ℕ→F ↦ globalValue f x) :=
  (ContinuousMap.measurable_eval _).comp (measurable_pi_apply _)

def Coherent (f : ℕ→F) : Prop :=
  ∀ m n (hmn : m≤n), shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn) (f n)=f m

theorem window_value_eq {f : ℕ→F} (hf : Coherent f) (m n : ℕ) (hmn : m≤n)
    (x : ℝ) (hx : |x|≤radius m) :
    f m (unitPoint m x hx)=f n (unitPoint n x (hx.trans (radius_mono hmn))) := by
  rw [← hf m n hmn]
  change f n (rescale (radius m) (radius n) (radius_pos m) (radius_mono hmn) (unitPoint m x hx))=_
  apply congrArg (f n)
  apply Subtype.ext
  change radius m/radius n*(x/radius m)=x/radius n
  field_simp [(radius_pos m).ne',(radius_pos n).ne']

theorem globalValue_window {f : ℕ→F} (hf : Coherent f) (n : ℕ) (x : ℝ) (hx : |x|≤radius n) :
    globalValue f x=f n (unitPoint n x hx) := by
  unfold globalValue
  rcases le_total ⌈|x|⌉₊ n with h|h
  · exact window_value_eq hf _ _ h x (point_exists x).le
  · exact (window_value_eq hf _ _ h x hx).symm

theorem globalValue_continuous {f : ℕ→F} (hf : Coherent f) : Continuous (globalValue f) := by
  apply continuous_iff_continuousAt.mpr
  intro x
  let n := ⌈|x|⌉₊
  let A := {y : ℝ | |y|≤radius n}
  have hA : A∈𝓝 x := by
    apply mem_of_superset ((isOpen_lt continuous_abs continuous_const).mem_nhds (point_exists x))
    intro y hy
    exact le_of_lt hy
  have hmap : Continuous (fun y : A ↦ unitPoint n y y.property) :=
    (continuous_subtype_val.div_const _).subtype_mk _
  have hc : ContinuousOn (globalValue f) A := by
    apply continuousOn_iff_continuous_domRestrict.mpr
    exact ((f n).continuous.comp hmap).congr (fun y ↦ (globalValue_window hf n y y.property).symm)
  exact hc.continuousAt hA

/-- On nested windows with unique maximizers, a larger-window
maximizer that is inside a smaller window must equal its maximizer. -/
theorem stable_if_inside {f : ℕ→F} (hf : Coherent f) (a : F→K)
    (ha : ∀ g : F,IsMaxOn (g:K→ℝ) univ (a g))
    (hu : ∀ n s t,IsMaxOn (f n:K→ℝ) univ s → IsMaxOn (f n:K→ℝ) univ t → s=t)
    (m n : ℕ) (hmn : m≤n) (hin : |radius n*(a (f n):ℝ)|≤radius m) :
    radius n*(a (f n):ℝ)=radius m*(a (f m):ℝ) := by
  let x := radius n*(a (f n):ℝ)
  let t := unitPoint m x hin
  have ht : IsMaxOn (f m:K→ℝ) univ t := by
    intro s _
    rw [← hf m n hmn]
    change f n (rescale (radius m) (radius n) (radius_pos m) (radius_mono hmn) s)≤
      f n (rescale (radius m) (radius n) (radius_pos m) (radius_mono hmn) t)
    have he : rescale (radius m) (radius n) (radius_pos m) (radius_mono hmn) t=a (f n) := by
      apply Subtype.ext
      change radius m/radius n*(x/radius m)=(a (f n):ℝ)
      unfold x
      field_simp [(radius_pos m).ne',(radius_pos n).ne']
    rw [he]
    exact ha (f n) (mem_univ _)
  have he := hu m t (a (f m)) ht (ha (f m))
  have hh := congrArg (fun t : K ↦ radius m*(t:ℝ)) he
  change radius m*(x/radius m)=_ at hh
  simpa [x,mul_div_cancel₀ _ (radius_pos m).ne',mul_comm] using hh

/-- Projectively compatible compact laws with tight maximizer laws
yield a global continuous criterion, with an attained almost surely
unique maximum. This avoids an additional coercivity estimate. -/
theorem global_argmax (Q : ℕ→ProbabilityMeasure F)
    (hQ : ∀ m n (hmn : m≤n), (Q n : Measure F).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn))=Q m)
    (a : F→K) (ha : Measurable a) (hA : ∀ g : F,IsMaxOn (g:K→ℝ) univ (a g))
    (hu : ∀ n,∀ᵐ (f : F) ∂(Q n : Measure F),
      ∀ s t : K,IsMaxOn (f:K→ℝ) univ s → IsMaxOn (f:K→ℝ) univ t → s=t)
    (L : ProbabilityMeasure ℝ)
    (hL : Tendsto (fun n ↦ (Q n).map (fun f ↦ radius n*(a f:ℝ))) atTop (𝓝 L)) :
    ∃ A : (ℕ→F)→ℝ,
      AEMeasurable A (nestedLaw Q hQ) ∧ (nestedLaw Q hQ).map A=L ∧
      (∀ᵐ f ∂nestedLaw Q hQ, Continuous (globalValue f) ∧
        IsMaxOn (globalValue f) univ (A f) ∧
        ∀ x : ℝ,IsMaxOn (globalValue f) univ x → x=A f) := by
  classical
  let P := nestedLaw Q hQ
  let u (n : ℕ) (f : ℕ→F) := radius n*(a (f n):ℝ)
  have hum (n : ℕ) : Measurable (u n) :=
    ((continuous_subtype_val.const_mul _).measurable.comp ha).comp (measurable_pi_apply n)
  have hU (n : ℕ) : P.map (u n)=(Q n : Measure F).map (fun f ↦ radius n*(a f:ℝ)) := by
    let g (f : F) := radius n*(a f:ℝ)
    have hg : Measurable g := (continuous_subtype_val.const_mul _).measurable.comp ha
    change P.map (g ∘ (fun f ↦ f n))=_
    rw [← Measure.map_map hg (measurable_pi_apply n),nestedLaw_eval Q hQ]
  have hD : TendstoInDistribution u atTop id (fun _ ↦ P) (L : Measure ℝ) := by
    refine ⟨fun n ↦ (hum n).aemeasurable,aemeasurable_id,?_⟩
    have he (n : ℕ) : (⟨P.map (u n),inferInstance⟩ : ProbabilityMeasure ℝ)=(Q n).map (fun f ↦ radius n*(a f:ℝ)) := Subtype.ext (hU n)
    have he' : (⟨(L : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ)=L := by apply Subtype.ext; simp
    simp_rw [he,he']
    exact hL
  let good : Set (ℕ→F) := {f | Coherent f ∧ ∀ n s t,IsMaxOn (f n:K→ℝ) univ s → IsMaxOn (f n:K→ℝ) univ t → s=t}
  have hg : ∀ᵐ f ∂P,f∈good := by
    have huniq : ∀ᵐ (f : ℕ→F) ∂P, ∀ n s t,IsMaxOn (f n:K→ℝ) univ s → IsMaxOn (f n:K→ℝ) univ t → s=t := by
      apply ae_all_iff.mpr
      intro n
      apply ae_of_ae_map (f:=fun f : ℕ→F ↦ f n)
        (p:=fun f : F ↦ ∀ s t,IsMaxOn (f:K→ℝ) univ s → IsMaxOn (f:K→ℝ) univ t → s=t)
        (measurable_pi_apply n).aemeasurable
      rw [nestedLaw_eval Q hQ]
      exact hu n
    filter_upwards [nestedLaw_coherent Q hQ,huniq] with f hf hh
    exact ⟨hf,hh⟩
  have hmon (f : ℕ→F) (hf : f∈good) : Monotone (fun n ↦ |u n f|) := by
    intro m n hmn
    by_cases hin : |u n f|≤radius m
    · change |u m f|≤|u n f|
      have h : u n f=u m f := stable_if_inside hf.1 a hA hf.2 m n hmn hin
      rw [h]
    · exact (show |u m f|≤radius m by
        unfold u; rw [abs_mul,abs_of_pos (radius_pos m)]
        exact mul_le_of_le_one_right (radius_pos m).le (abs_le_unit _)).trans (not_le.mp hin).le
  have hb : ∀ᵐ f ∂P, ∃ R : ℝ,∀ n,|u n f|≤R := by
    rw [ae_iff]
    apply le_antisymm _ bot_le
    apply ENNReal.le_of_forall_pos_le_add
    intro η hη _
    obtain ⟨R,hR,hRt⟩ := boundedInProbability_of_limit hD (η:ℝ≥0∞) (by exact_mod_cast hη)
    let B (n : ℕ) := good ∩ {f | R < |u n f| }
    have hmono : Monotone B := by
      intro m n hmn f hf
      exact ⟨hf.1,hf.2.trans_le (hmon f hf.1 hmn)⟩
    have hbound : P (⋃ n,B n)≤(η:ℝ≥0∞) := by
      rw [hmono.measure_iUnion]
      apply iSup_le
      intro n
      obtain ⟨m,hm,hm'⟩ := ((eventually_ge_atTop n).and hRt).exists
      exact (measure_mono (hmono hm)).trans ((measure_mono (inter_subset_right (s:=good))).trans
        (by simpa [Real.norm_eq_abs] using hm'.le))
    have hsub : ∀ᵐ f ∂P, f∈{f | ¬∃ R : ℝ,∀ n,|u n f|≤R} → f∈⋃ n,B n := by
      filter_upwards [hg] with f hf
      intro bad
      simp only [mem_setOf_eq,not_exists,not_forall,not_le] at bad
      obtain ⟨n,hn⟩ := bad R
      exact mem_iUnion.mpr ⟨n,hf,hn⟩
    simpa using (measure_mono_ae hsub).trans hbound
  have hstable : ∀ᵐ f ∂P,∃ n,∀ m≥n,u m f=u n f := by
    filter_upwards [hg,hb] with f hf ⟨R,hR⟩
    obtain ⟨n,hn⟩ := (radius_tendsto.eventually (eventually_ge_atTop R)).exists
    exact ⟨n,fun m hm ↦ stable_if_inside hf.1 a hA hf.2 n m hm ((hR m).trans hn)⟩
  let A (f : ℕ→F) := if h : ∃ n,∀ m≥n,u m f=u n f then u (Classical.choose h) f else 0
  have hAt : ∀ᵐ f ∂P,Tendsto (fun n ↦ u n f) atTop (𝓝 (A f)) := by
    filter_upwards [hstable] with f hf
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop (Classical.choose hf)] with n hn
    simp only [A,dif_pos hf]
    exact (Classical.choose_spec hf n hn).symm
  have hAm : AEMeasurable A P := aemeasurable_of_tendsto_metrizable_ae atTop (fun n ↦ (hum n).aemeasurable) hAt
  have hAL := tendstoInDistribution_of_ae_tendsto (fun n ↦ (hum n).aemeasurable) hAm hAt
  have he := congrArg (fun p : ProbabilityMeasure ℝ ↦ (p : Measure ℝ)) (tendsto_nhds_unique hAL.tendsto hD.tendsto)
  refine ⟨A,hAm,by simpa using he,?_⟩
  filter_upwards [hg,hstable] with f hf hstab
  let n := Classical.choose hstab
  have hAf : A f=u n f := by simp [A,hstab,n]
  have hstab' : ∀ m≥n,u m f=A f := by intro m hm; rw [hAf]; exact Classical.choose_spec hstab m hm
  have hwindow (m : ℕ) (hm : m≥n) : ∀ x,|x|≤radius m → globalValue f x≤globalValue f (A f) := by
    intro x hx
    have hin : |A f|≤radius m := by
      rw [← hstab' m hm]
      unfold u
      rw [abs_mul,abs_of_pos (radius_pos m)]
      exact mul_le_of_le_one_right (radius_pos m).le (abs_le_unit _)
    rw [globalValue_window hf.1 m x hx,globalValue_window hf.1 m (A f) hin]
    have he : unitPoint m (A f) hin=a (f m) := by
      apply Subtype.ext
      change A f/radius m=(a (f m):ℝ)
      rw [← hstab' m hm]
      unfold u
      field_simp [(radius_pos m).ne']
    rw [he]
    exact hA (f m) (mem_univ _)
  refine ⟨globalValue_continuous hf.1,?_,?_⟩
  · intro x _
    let m := max n ⌈|x|⌉₊
    exact hwindow m (le_max_left _ _) x ((point_exists x).le.trans (radius_mono (le_max_right _ _)))
  · intro x hx
    let m := max n ⌈|x|⌉₊
    have hm : m≥n := le_max_left _ _
    have hin : |x|≤radius m := (point_exists x).le.trans (radius_mono (le_max_right _ _))
    let t := unitPoint m x hin
    have ht : IsMaxOn (f m:K→ℝ) univ t := by
      intro y _
      have hy : |radius m*(y:ℝ)|≤radius m := by
        rw [abs_mul,abs_of_pos (radius_pos m)]
        exact mul_le_of_le_one_right (radius_pos m).le (abs_le_unit y)
      have h := hx (mem_univ (radius m*(y:ℝ)))
      change globalValue f (radius m*(y:ℝ))≤globalValue f x at h
      rw [globalValue_window hf.1 m _ hy, globalValue_window hf.1 m _ hin] at h
      have he : unitPoint m (radius m*(y:ℝ)) hy=y := by
        apply Subtype.ext
        change radius m*(y:ℝ)/radius m=_
        field_simp [(radius_pos m).ne']
      rwa [he] at h
    have he := hf.2 m t (a (f m)) ht (hA (f m))
    have H := congrArg (fun y : K ↦ radius m*(y:ℝ)) he
    change radius m*(x/radius m)=u m f at H
    rw [hstab' m hm] at H
    have hEq : radius m*(x/radius m)=x := by field_simp [(radius_pos m).ne']
    rwa [hEq] at H


/-- Mean zero follows directly from the centered finite marginals. -/
theorem centered_eval_mean (Q : Measure F) [IsProbabilityMeasure Q] (C : K→K→ℝ)
    (hF : ∀ I : Finset K,Q.map (fun f : F ↦ I.restrict (f:K→ℝ))=RateupGaussianProcess.gaussianMarginal C I)
    (t : K) : (∫ f : F,f t ∂Q)=0 := by
  classical
  let I : Finset K := {t}
  let i : I := ⟨t,by simp [I]⟩
  let r (f : F) : I→ℝ := I.restrict (f:K→ℝ)
  have hr : Measurable r := (continuous_pi fun t : I ↦ continuous_eval_const (t:K)).measurable
  have he := integral_map (μ:=Q) (φ:=r) (f:=fun v : I→ℝ ↦ v i)
    hr.aemeasurable (continuous_apply i).aestronglyMeasurable
  change (∫ v : I→ℝ,v i ∂Q.map r)=(∫ f : F,f t ∂Q) at he
  rw [← he,show Q.map r=RateupGaussianProcess.gaussianMarginal C I from hF I]
  unfold RateupGaussianProcess.gaussianMarginal
  rw [integral_map (MeasurableEquiv.toLp 2 (I→ℝ)).symm.measurable.aemeasurable (continuous_apply i).aestronglyMeasurable]
  change (∫ v : EuclideanSpace ℝ I,v i ∂multivariateGaussian 0 (Matrix.of (fun s t : I ↦ C s t)))=0
  have H := (EuclideanSpace.proj i : EuclideanSpace ℝ I→L[ℝ] ℝ).integral_comp_comm
    (IsGaussian.integrable_id (μ:=multivariateGaussian (0:EuclideanSpace ℝ I) (Matrix.of (fun s t : I ↦ C s t))))
  change (∫ v : EuclideanSpace ℝ I,v i ∂multivariateGaussian 0 (Matrix.of (fun s t : I ↦ C s t)))= _ at H
  rw [H]
  simp only [id_eq]
  rw [integral_id_multivariateGaussian]
  simp

/-- Global fractional-Brownian criterion with exact mean/covariance,
continuous paths and an attained almost surely unique argmax whose
law is the increasing-window limit. -/
theorem fractional_global_argmax {q J : ℝ} (hq : 0<q) (hJ : 0<J)
    (Q : ℝ→ProbabilityMeasure F)
    (hF : ∀ R>0,∀ I : Finset K,(Q R : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
      RateupGaussianProcess.gaussianMarginal (RateupSubcriticalArgmax.kernel q J R) I)
    (hPSD : ∀ R>0,∀ I : Finset K,(Matrix.of (fun s t : I ↦ RateupSubcriticalArgmax.kernel q J R s t)).PosSemidef)
    (hcompat : ∀ r s (hr : 0<r) (hrs : r≤s),
      (RateupSubcriticalArgmax.windowCriterionLaw q J s hq (Q s) : Measure F).map (shrink r s hr hrs)=
      RateupSubcriticalArgmax.windowCriterionLaw q J r hq (Q r))
    (a : F→K) (ha : Measurable a) (hA : ∀ g : F,IsMaxOn (g:K→ℝ) univ (a g))
    (L : ProbabilityMeasure ℝ)
    (hL : Tendsto (fun R ↦ (RateupSubcriticalArgmax.windowCriterionLaw q J R hq (Q R)).map (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)) :
    ∃ (P : Measure (ℕ→F)) (X : ℝ→(ℕ→F)→ℝ) (A : (ℕ→F)→ℝ),
      IsProbabilityMeasure P ∧ IsGaussianProcess X P ∧
      (∀ t, (∫ w,X t w ∂P)=0) ∧
      (∀ s t, cov[X s,X t;P]=J*(|s|^q+|t|^q-|s-t|^q)/2) ∧
      AEMeasurable A P ∧ P.map A=L ∧
      (∀ᵐ w ∂P, Continuous (fun t ↦ X t w) ∧
        IsMaxOn (fun t ↦ X t w-J*|t|^q/2) univ (A w) ∧
        ∀ t : ℝ,IsMaxOn (fun t ↦ X t w-J*|t|^q/2) univ t → t=A w) := by
  classical
  let W (n : ℕ) := RateupSubcriticalArgmax.windowCriterionLaw q J (radius n) hq (Q (radius n))
  have hW (m n : ℕ) (hmn : m≤n) : (W n : Measure F).map
      (shrink (radius m) (radius n) (radius_pos _) (radius_mono hmn))=W m :=
    hcompat _ _ (radius_pos m) (radius_mono hmn)
  let P := nestedLaw W hW
  have hu (n : ℕ) : ∀ᵐ (f : F) ∂(W n : Measure F),∀ s t : K,
      IsMaxOn (f:K→ℝ) univ s → IsMaxOn (f:K→ℝ) univ t → s=t :=
    RateupSubcriticalArgmax.window_unique hq hJ (radius_pos n) (Q (radius n))
      (hPSD _ (radius_pos n)) (hF _ (radius_pos n))
  obtain ⟨A,hAm,hAL,hmax⟩ := global_argmax W hW a ha hA hu L (hL.comp radius_tendsto)
  let X (t : ℝ) (f : ℕ→F) := globalValue f t+J*|t|^q/2
  let B (n : ℕ) (f : ℕ→F) := f n-RateupSubcriticalArgmax.drift q J (radius n) hq
  have hBm (n : ℕ) : Measurable (B n) := (measurable_pi_apply n).sub_const _
  have hB (n : ℕ) : P.map (B n)=Q (radius n) := by
    let d := RateupSubcriticalArgmax.drift q J (radius n) hq
    change P.map ((fun f : F ↦ f-d) ∘ (fun f : ℕ→F ↦ f n))=_
    have hsub : Measurable (fun f : F ↦ f-d) := (continuous_id.sub continuous_const).measurable
    have hadd : Measurable (fun f : F ↦ f+d) := (continuous_id.add continuous_const).measurable
    rw [← Measure.map_map hsub (measurable_pi_apply n),nestedLaw_eval W hW]
    change ((Q (radius n) : Measure F).map (fun f : F ↦ f+d)).map (fun f : F ↦ f-d)=_
    rw [Measure.map_map hsub hadd]
    have he : ((fun f : F ↦ f-d) ∘ (fun f : F ↦ f+d))=id := by funext f; simp
    rw [he,Measure.map_id]
  have hX (n : ℕ) (t : ℝ) (ht : |t|≤radius n) :
      X t =ᵐ[P] fun f ↦ B n f (unitPoint n t ht) := by
    filter_upwards [nestedLaw_coherent W hW] with f hf
    change globalValue f t+J*|t|^q/2=(f n-RateupSubcriticalArgmax.drift q J (radius n) hq) (unitPoint n t ht)
    rw [globalValue_window hf n t ht]
    change _ = f n (unitPoint n t ht)-(-RateupSubcriticalArgmax.kernel q J (radius n) (unitPoint n t ht) (unitPoint n t ht)/2)
    have he : radius n*(unitPoint n t ht:ℝ)=t := by
      change radius n*(t/radius n)=t
      field_simp [(radius_pos n).ne']
    unfold RateupSubcriticalArgmax.kernel
    rw [he]
    simp only [sub_self,abs_zero,zero_rpow hq.ne',sub_zero]
    ring
  have hGauss (n : ℕ) := (RateupArgmaxUnique.gaussian_marginals_process (Q (radius n) : Measure F)
      (RateupSubcriticalArgmax.kernel q J (radius n)) (hPSD _ (radius_pos n)) (hF _ (radius_pos n)))
  have hG : IsGaussianProcess X P := by
    constructor
    intro I
    let n := I.sup (fun t ↦ ⌈|t|⌉₊)
    have hb (t : I) : |(t:ℝ)|≤radius n :=
      (point_exists (t:ℝ)).le.trans (radius_mono (Finset.le_sup (f:=fun t : ℝ ↦ ⌈|t|⌉₊) t.property))
    let e (t : ℝ) : K := if h : |t|≤radius n then unitPoint n t h else ⟨0,mem_closedBall_self zero_le_one⟩
    have H := ((hGauss n).1.comp_right e).hasGaussianLaw I
    let g (f : F) := fun t : I ↦ f (e t)
    have hg : Measurable g := (continuous_pi fun t : I ↦ continuous_eval_const (e t)).measurable
    have h' : HasGaussianLaw (g ∘ B n) P := by
      refine ⟨hg.aemeasurable.comp_measurable (hBm n),?_⟩
      rw [← Measure.map_map hg (hBm n),hB]
      exact H.isGaussian_map
    apply h'.congr
    filter_upwards [ae_all_iff.mpr (fun t : I ↦ hX n t (hb t))] with f hf
    funext t
    exact (by simpa [g,e,hb t,Function.comp_def] using (hf t).symm)
  have hm (t : ℝ) : (∫ f,X t f ∂P)=0 := by
    let n := ⌈|t|⌉₊
    rw [integral_congr_ae (hX n t (point_exists t).le)]
    let e := unitPoint n t (point_exists t).le
    have H := integral_map (μ:=P) (φ:=B n) (f:=fun f : F ↦ f e)
      (hBm n).aemeasurable (continuous_eval_const e).aestronglyMeasurable
    change (∫ f : F,f e ∂P.map (B n))=(∫ f,B n f e ∂P) at H
    rw [← H,hB]
    exact centered_eval_mean _ _ (hF _ (radius_pos n)) e
  have hc (s t : ℝ) : cov[X s,X t;P]=J*(|s|^q+|t|^q-|s-t|^q)/2 := by
    let n := max ⌈|s|⌉₊ ⌈|t|⌉₊
    have hs : |s|≤radius n := (point_exists s).le.trans (radius_mono (le_max_left _ _))
    have ht : |t|≤radius n := (point_exists t).le.trans (radius_mono (le_max_right _ _))
    let i := unitPoint n s hs
    let j := unitPoint n t ht
    have H : cov[X s,X t;P]=cov[fun f ↦ B n f i,fun f ↦ B n f j;P] := by
      unfold covariance
      rw [integral_congr_ae (hX n s hs),integral_congr_ae (hX n t ht)]
      apply integral_congr_ae
      filter_upwards [hX n s hs,hX n t ht] with f hf hg
      rw [hf,hg]
    rw [H]
    have H' := covariance_map_fun (μ:=P) (Z:=B n) (X:=fun f : F ↦ f i) (Y:=fun f : F ↦ f j)
      (continuous_eval_const i).aestronglyMeasurable (continuous_eval_const j).aestronglyMeasurable (hBm n).aemeasurable
    change cov[fun f : F ↦ f i,fun f : F ↦ f j;P.map (B n)]=cov[fun f ↦ B n f i,fun f ↦ B n f j;P] at H'
    rw [← H',hB,(hGauss n).2]
    unfold RateupSubcriticalArgmax.kernel
    have he (x : ℝ) (hx : |x|≤radius n) : radius n*(unitPoint n x hx:ℝ)=x := by
      change radius n*(x/radius n)=x
      field_simp [(radius_pos n).ne']
    rw [he s hs,he t ht]
  refine ⟨P,X,A,inferInstance,hG,hm,hc,hAm,hAL,?_⟩
  filter_upwards [hmax] with f hf
  have he : (fun t ↦ X t f-J*|t|^q/2)=globalValue f := by funext t; unfold X; ring
  rw [he]
  have hcont : Continuous (fun t : ℝ ↦ J*|t|^q/2) :=
    (((continuous_rpow_const hq.le).comp continuous_abs).const_mul _).div_const _
  exact ⟨hf.1.add hcont,hf.2⟩


/-- A law of the attained unique global argmax of the fractional
Brownian criterion with negative half-variance drift. -/
def FractionalArgmaxLaw (q J : ℝ) (L : ProbabilityMeasure ℝ) : Prop :=
  ∃ (P : Measure (ℕ→F)) (X : ℝ→(ℕ→F)→ℝ) (A : (ℕ→F)→ℝ),
      IsProbabilityMeasure P ∧ IsGaussianProcess X P ∧
      (∀ t, (∫ w,X t w ∂P)=0) ∧
      (∀ s t, cov[X s,X t;P]=J*(|s|^q+|t|^q-|s-t|^q)/2) ∧
      AEMeasurable A P ∧ P.map A=L ∧
      (∀ᵐ w ∂P, Continuous (fun t ↦ X t w) ∧
        IsMaxOn (fun t ↦ X t w-J*|t|^q/2) univ (A w) ∧
        ∀ t : ℝ,IsMaxOn (fun t ↦ X t w-J*|t|^q/2) univ t → t=A w)


end Asymptotics.RateupGlobalWindows
end
