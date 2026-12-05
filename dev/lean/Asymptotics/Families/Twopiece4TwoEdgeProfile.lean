module
public import Asymptotics.Families.Twopiece4GedGlobalPoisson
public import Asymptotics.Families.Twopiece2UniformProfile

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4TwoEdgeProfile
open Twopiece4UniformSoftmin Twopiece4GedPathLaw Twopiece4GedGlobalPoisson

/-- The independent first-mark perturbation also resolves ties in
the presence of an arbitrary fixed continuous contribution. -/
theorem poisson_tilt_unique (R : ℝ) (hR : 0<R) (H : C(↑(Icc (0:ℝ) R),ℝ)) :
    ∀ᵐ z ∂law,∀ a b : ↑(Icc (0:ℝ) R),
      IsMaxOn (poissonPath R hR z+H) univ a →
      IsMaxOn (poissonPath R hR z+H) univ b → a=b := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  let bad : Set C(↑(Icc (0:ℝ) R),ℝ) :=
    {f | ∃ a b : ↑(Icc (0:ℝ) R),a≠b ∧ IsMaxOn f univ a ∧ IsMaxOn f univ b}
  have hM : MeasurableSet {z | poissonPath R hR z+H∉bad} :=
    RateupArgmaxUnique.measurable_nonunique_max.compl.preimage ((poissonPath_measurable R hR).add measurable_const)
  have h : ∀ᵐ z ∂law,poissonPath R hR z+H∉bad := by
    rw [law]
    apply (Measure.ae_prod_iff_ae_ae hM).2
    filter_upwards [goodTail_ae] with w hw
    have hp : ∀ᵐ z ∂(expMeasure 1).prod (expMeasure 1),0<z.2 := by
      apply (Measure.ae_prod_iff_ae_ae (measurableSet_lt measurable_const measurable_snd)).2
      exact ae_of_all _ fun _ ↦ TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (HasLaw.id (μ:=expMeasure 1))
    filter_upwards [hp,first_two_arrival_tilt_unique (offset w) (offset_nonneg w) hR
      (offset_summable hw hR) H] with z hz hu
    rintro ⟨a,b,hab,ha,hb⟩
    exact hab (hu hz a b (by simpa [poissonPath,hw] using ha) (by simpa [poissonPath,hw] using hb))
  filter_upwards [h] with z hz a b ha hb
  by_contra hne
  exact hz ⟨a,b,hne,ha,hb⟩

/-- Pull a right-edge path back to the left effective temperature.
For a fixed width fraction w, k=(1-w)/w. -/
noncomputable def rescale {R k : ℝ} (hk : 0<k)
    (f : C(↑(Icc (0:ℝ) (k*R)),ℝ)) : C(↑(Icc (0:ℝ) R),ℝ) :=
  ⟨fun t ↦ f ⟨k*t,mul_nonneg hk.le t.property.1,mul_le_mul_of_nonneg_left t.property.2 hk.le⟩,
    f.continuous.comp ((continuous_const.mul continuous_subtype_val).subtype_mk _)⟩

theorem rescale_continuous {R k : ℝ} (hk : 0<k) : Continuous (rescale (R:=R) hk) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  exact continuous_eval.comp (continuous_fst.prodMk
    (((continuous_const.mul (continuous_subtype_val.comp continuous_snd))).subtype_mk _))

noncomputable def fixedRatioPath {R k : ℝ} (hR : 0<R) (hk : 0<k) (z : Z×Z) :
    C(↑(Icc (0:ℝ) R),ℝ) :=
  poissonPath R hR z.1+rescale hk (poissonPath (k*R) (mul_pos hk hR) z.2)

theorem fixedRatioPath_measurable {R k : ℝ} (hR : 0<R) (hk : 0<k) :
    Measurable (fixedRatioPath hR hk) :=
  ((poissonPath_measurable R hR).comp measurable_fst).add
    ((rescale_continuous hk).measurable.comp ((poissonPath_measurable (k*R) (mul_pos hk hR)).comp measurable_snd))

/-- Joint two-edge criterion for fixed width ratio: almost-sure
uniqueness of the profiled shape over each compact window.
The independent right edge contributes an arbitrary continuous tilt;
it need not be Gaussian or strictly concave. -/
theorem fixedRatioPath_unique {R k : ℝ} (hR : 0<R) (hk : 0<k) :
    ∀ᵐ z ∂law.prod law,∀ a b : ↑(Icc (0:ℝ) R),
      IsMaxOn (fixedRatioPath hR hk z) univ a →
      IsMaxOn (fixedRatioPath hR hk z) univ b → a=b := by
  let bad : Set C(↑(Icc (0:ℝ) R),ℝ) :=
    {f | ∃ a b : ↑(Icc (0:ℝ) R),a≠b ∧ IsMaxOn f univ a ∧ IsMaxOn f univ b}
  have hm : MeasurableSet {z | fixedRatioPath hR hk z∉bad} :=
    RateupArgmaxUnique.measurable_nonunique_max.compl.preimage (fixedRatioPath_measurable hR hk)
  have h : ∀ᵐ z ∂law.prod law,fixedRatioPath hR hk z∉bad := by
    apply (Measure.ae_prod_iff_ae_ae hm).2
    apply (Measure.ae_ae_comm hm).2
    apply ae_of_all
    intro z
    filter_upwards [poisson_tilt_unique R hR (rescale hk (poissonPath (k*R) (mul_pos hk hR) z))] with w hw
    rintro ⟨a,b,hab,ha,hb⟩
    exact hab (hw a b ha hb)
  filter_upwards [h] with z hz a b ha hb
  by_contra hne
  exact hz ⟨a,b,hne,ha,hb⟩

noncomputable def fixedRatioGlobal (k : ℝ) (z : Z×Z) (p : ℝ) :=
  globalProfile z.1 p+globalProfile z.2 (k*p)

theorem fixedRatioPath_eq {R k : ℝ} (hR : 0<R) (hk : 0<k) {z : Z×Z}
    (ha : z.1.1∈goodTail) (hb : z.2.1∈goodTail)
    (hc : 0<z.1.2.2) (hd : 0<z.2.2.2) (p : Icc (0:ℝ) R) :
    fixedRatioPath hR hk z p=fixedRatioGlobal k z p := by
  change poissonPath R hR z.1 p+
    poissonPath (k*R) (mul_pos hk hR) z.2 ⟨k*p,mul_nonneg hk.le p.property.1,
      mul_le_mul_of_nonneg_left p.property.2 hk.le⟩=_
  rw [globalProfile_eq ha hc hR,globalProfile_eq hb hd (mul_pos hk hR)]
  rfl

/-- For a fixed positive ratio, both edge profiles are eventually
below their hard traces; no larger window can introduce a new global
maximizer. -/
theorem fixedRatioGlobal_unique (k : ℝ) (hk : 0<k) :
    ∀ᵐ z ∂law.prod law,∃ p≥0,IsMaxOn (fixedRatioGlobal k z) (Ici 0) p ∧
      ∀ q≥0,IsMaxOn (fixedRatioGlobal k z) (Ici 0) q→q=p := by
  have hfst : ∀ᵐ z ∂law.prod law,z.1.1∈goodTail ∧ 0<z.1.2.2 ∧
      Tendsto (fun i : ℕ ↦ offset z.1.1 i/(i:ℝ)) atTop (𝓝 1) := by
    have hm : MeasurePreserving (Prod.fst : Z×Z→Z) (law.prod law) law :=
      ⟨measurable_fst,by simp⟩
    exact hm.quasiMeasurePreserving.ae poisson_good
  have hsnd : ∀ᵐ z ∂law.prod law,z.2.1∈goodTail ∧ 0<z.2.2.2 ∧
      Tendsto (fun i : ℕ ↦ offset z.2.1 i/(i:ℝ)) atTop (𝓝 1) := by
    have hm : MeasurePreserving (Prod.snd : Z×Z→Z) (law.prod law) law :=
      ⟨measurable_snd,by simp⟩
    exact hm.quasiMeasurePreserving.ae poisson_good
  have huniq : ∀ᵐ z ∂law.prod law,∀ n : ℕ,∀ a b : ↑(Icc (0:ℝ) ((n:ℝ)+1)),
      IsMaxOn (fixedRatioPath (R:=(n:ℝ)+1) (by positivity) hk z) univ a →
      IsMaxOn (fixedRatioPath (R:=(n:ℝ)+1) (by positivity) hk z) univ b → a=b := by
    apply ae_all_iff.2
    intro n
    exact fixedRatioPath_unique (R:=(n:ℝ)+1) (by positivity) hk
  filter_upwards [hfst,hsnd,huniq] with z hL hR hu
  have ha := eventual_below_zero hL.1 hL.2.1 hL.2.2
  have hb := (eventual_below_zero hR.1 hR.2.1 hR.2.2)
  have hK : Tendsto (fun p : ℝ ↦ k*p) atTop atTop :=
    (tendsto_const_mul_atTop_of_pos hk).2 tendsto_id
  have hneg : ∀ᶠ p : ℝ in atTop,fixedRatioGlobal k z p<fixedRatioGlobal k z 0 := by
    filter_upwards [ha,hK.eventually hb] with p hp hq
    unfold fixedRatioGlobal
    rw [mul_zero]
    exact add_lt_add hp hq
  obtain ⟨B,hB⟩ := eventually_atTop.mp hneg
  obtain ⟨n,hn⟩ := exists_nat_gt (max B 0)
  let R := (n:ℝ)+1
  have hRp : 0<R := by dsimp [R]; positivity
  let f := fixedRatioPath hRp hk z
  let a := selector R hRp f
  have hm := selector_max R hRp f
  have he (p : Icc (0:ℝ) R) : f p=fixedRatioGlobal k z p :=
    fixedRatioPath_eq hRp hk hL.1 hR.1 hL.2.1 hR.2.1 p
  have hmax : IsMaxOn (fixedRatioGlobal k z) (Icc 0 R) a := by
    intro p hp
    have h := hm (mem_univ (⟨p,hp⟩:Icc (0:ℝ) R))
    change f ⟨p,hp⟩≤f a at h
    rw [he,he] at h
    exact h
  have hg : IsMaxOn (fixedRatioGlobal k z) (Ici 0) a := by
    intro p hp
    by_cases h : p≤R
    · exact hmax ⟨hp,h⟩
    · exact (hB p (by dsimp [R] at h; linarith [le_max_left B 0])).le.trans
        (hmax ⟨le_rfl,hRp.le⟩)
  refine ⟨a,a.property.1,hg,fun p hp h ↦ ?_⟩
  have hpR : p≤R := by
    by_contra! h'
    exact (hB p (by dsimp [R] at h'; linarith [le_max_left B 0])).not_ge (h (show (0:ℝ)∈Ici 0 from le_rfl))
  have hh : IsMaxOn f univ (⟨p,hp,hpR⟩:Icc (0:ℝ) R) := by
    intro q _
    change f q≤f ⟨p,hp,hpR⟩
    rw [he,he]
    exact h q.property.1
  exact congrArg Subtype.val (hu n ⟨p,hp,hpR⟩ a hh hm)

#print axioms fixedRatioPath_unique
#print axioms fixedRatioGlobal_unique
end Asymptotics.Twopiece4TwoEdgeProfile
