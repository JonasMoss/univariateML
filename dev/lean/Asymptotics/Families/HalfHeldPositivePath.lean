module
public import Asymptotics.Families.HalfHeldPositiveUnique
public import Asymptotics.Families.HalfCompoundLimit

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfHeldPositivePath
open HalfHeldPositiveUnique (K mark mark_measurable)
open HalfPoissonFiniteLaw HalfCompoundLimit HalfFacePathLaw
open HalfHeldGlobalConfine SgedHalfFaceExperiment

theorem cutoff_zero {v b j R x : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (hR : 0<R)
    (hx : j*R<x) : mark hv hb hj R x=0 := by
  have hx0 : 0<x := (mul_pos hj hR).trans hx
  ext t
  have ht : (t:ℝ)≤1 := by
    have h := t.prop
    rw [mem_closedBall,Real.dist_eq,sub_zero] at h
    exact (le_abs_self _).trans h
  have h := mul_le_mul_of_nonneg_left (mul_le_of_le_one_right hR.le ht) hj.le
  simp [mark,hx0,max_eq_right (sub_nonpos.mpr (h.trans hx.le)),zero_rpow hv.ne']

noncomputable def cutoff (A : ℝ) := (max 1 A)⁻¹
theorem cutoff_pos (A : ℝ) : 0<cutoff A := inv_pos.mpr (zero_lt_one.trans_le (le_max_left _ _))
theorem cutoff_tendsto : Tendsto cutoff atTop (𝓝 0) := by
  apply tendsto_inv_atTop_zero.comp
  exact tendsto_atTop_mono (fun A ↦ le_max_right (1:ℝ) A) tendsto_id

noncomputable def approxMark {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (R A x : ℝ) : C(K,ℝ) :=
  min 1 (max x 0/cutoff A) • mark hv hb hj R (max x (cutoff A))

theorem approx_cont {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (R A : ℝ) :
    Continuous (approxMark hv hb hj R A) := by
  have hc := cutoff_pos A
  have hm : Continuous (fun x : ℝ ↦ mark hv hb hj R (max x (cutoff A))) := by
    apply ContinuousMap.continuous_of_continuous_uncurry
    let h (z : ℝ×K) := max z.1 (cutoff A)
    have hpos (z : ℝ×K) : 0<h z := hc.trans_le (le_max_right _ _)
    have hR : Continuous (fun z : ℝ×K ↦ R*(z.2:ℝ)) := (continuous_subtype_val.comp continuous_snd).const_mul _
    have hh : Continuous h := continuous_fst.max continuous_const
    have H : (fun z : ℝ×K ↦ mark hv hb hj R (max z.1 (cutoff A)) z.2)=
        (fun z : ℝ×K ↦ (max (j*(R*(z.2:ℝ))-h z) 0/(b*max (R*(z.2:ℝ)) (h z/(2*j))))^v) := by
      funext z
      simp [mark,show 0<max z.1 (cutoff A) from hpos z,h]
    change Continuous (fun z : ℝ×K ↦ mark hv hb hj R (max z.1 (cutoff A)) z.2)
    rw [H]
    apply Continuous.rpow_const
    · exact (((hR.const_mul j).sub hh).max continuous_const).div
        ((hR.max (hh.div_const _)).const_mul b) (fun z ↦
          (mul_pos hb ((div_pos (hpos z) (mul_pos two_pos hj)).trans_le (le_max_right _ _))).ne')
    · exact fun _ ↦ Or.inr hv.le
  unfold approxMark
  exact (continuous_const.min ((continuous_id.max continuous_const).div_const _)).smul hm

theorem approx_eq {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (R A : ℝ) {x : ℝ}
    (hx : cutoff A≤x) : approxMark hv hb hj R A x=mark hv hb hj R x := by
  unfold approxMark
  rw [max_eq_left hx,max_eq_left ((cutoff_pos A).le.trans hx),min_eq_left ((one_le_div (cutoff_pos A)).mpr hx),one_smul]

theorem approx_eventual {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (R x : ℝ) :
    ∀ᶠ A : ℝ in atTop,approxMark hv hb hj R A x=mark hv hb hj R x := by
  by_cases hx : 0<x
  · filter_upwards [cutoff_tendsto.eventually (Iio_mem_nhds hx)] with A hA
    exact approx_eq hv hb hj R A hA.le
  · exact Eventually.of_forall fun A ↦ by simp [approxMark,mark,hx,max_eq_right (not_lt.mp hx)]

theorem approx_zero {v b j R x : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (hR : 0<R)
    (A : ℝ) (hx : j*R<x) : approxMark hv hb hj R A x=0 := by
  unfold approxMark
  rw [cutoff_zero hv hb hj hR (hx.trans_le (le_max_left _ _)),smul_zero]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem path_limit {v b j R : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (hR : 0<R)
    (s : IIDSample P (halfLaw v b)) :
    let _ : IsProbabilityMeasure (compound (peak v b) (j*R) (mark hv hb hj R)) :=
      compound_probability (mul_pos hj hR) ((mark_measurable hv hb hj).comp (measurable_const.prodMk measurable_id))
    TendstoInDistribution (markPath s (mark hv hb hj R)) atTop id (fun _ ↦ P)
      (compound (peak v b) (j*R) (mark hv hb hj R)) := by
  classical
  let D := j*R
  have hD : 0<D := mul_pos hj hR
  let f := mark hv hb hj R
  let g := approxMark hv hb hj R
  have hf : Measurable f := (mark_measurable hv hb hj).comp (measurable_const.prodMk measurable_id)
  have hg (A : ℝ) : Measurable (g A) := (approx_cont hv hb hj R A).measurable
  have hpc : halfDensity v b 0=peak v b := by simp [halfDensity,zero_rpow hv.ne']
  have hp : Continuous (halfDensity v b) := by unfold halfDensity; fun_prop (disch := exact hv.le)
  have hbound (x : ℝ) (hx : 0<x) : halfDensity v b x≤peak v b := by
    unfold halfDensity
    exact mul_le_of_le_one_right (peak_pos hv hb).le
      (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (div_nonneg hx.le hb.le) _)))
  let _ := half_probability hv hb
  let _ := compound_probability (c:=peak v b) hD hf
  let N (A : ℝ) := probCompound (peak v b) D hD (g A) (hg A)
  let L := probCompound (peak v b) D hD f hf
  have hY (A : ℝ) (_ : 0<A) : TendstoInDistribution (markPath s (g A)) atTop id (fun _ ↦ P)
      (N A : Measure C(K,ℝ)) := by
    let _ : IsProbabilityMeasure (compound (peak v b) D (g A)) := compound_probability hD (hg A)
    obtain ⟨Q,hQ,hchar⟩ := marked_path_limit (ν:=halfLaw v b) hp (halfDensity_nonneg hv hb)
      (peak_pos hv hb) hpc hbound hD rfl s (g A) (hg A) (approx_cont hv hb hj R A).continuousOn
      (fun x hx ↦ approx_zero hv hb hj hR A hx)
    have he : (Q : Measure C(K,ℝ))=compound (peak v b) D (g A) := by
      apply ext_projection
      intro I a
      rw [hchar,compound_char (peak_pos hv hb) hD (hg A)]
    have he' : Q=N A := Subtype.ext he
    rwa [he'] at hQ
  have hN : Tendsto N atTop (𝓝 L) :=
    compound_tendsto hD f hf g hg (fun x ↦ approx_eventual hv hb hj R x)
  have hm (n : ℕ) : AEMeasurable (markPath s f n) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable ((s.law i).aemeasurable.const_mul _)
  apply RateupMarkedArgmax.window_transfer (markPath s f) hm (fun A ↦ markPath s (g A)) N L hY hN
  intro ε he
  have hpe : ∀ᶠ A : ℝ in atTop,peak v b*cutoff A<ε := (cutoff_tendsto.const_mul (peak v b)).eventually (Iio_mem_nhds (by simpa using he))
  filter_upwards [hpe] with A hA
  have edge : Edge.EdgeLaw (halfLaw v b) (peak v b) 1 := by
    rw [← hpc]
    exact Twopiece2PoissonWindows.half_density_edge hp (halfDensity_nonneg hv hb) (by rw [hpc]; exact peak_pos hv hb) _ rfl
  let e := cutoff A
  have he0 : 0<e := cutoff_pos A
  have htend : Tendsto (fun n : ℕ ↦ e/(n:ℝ)) atTop (𝓝[>] (0:ℝ)) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_,?_⟩
    · simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul e
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact div_pos he0 (Nat.cast_pos.mpr hn)
  have hmass : Tendsto (fun n : ℕ ↦ (n:ℝ)*(halfLaw v b).real (Iic (e/(n:ℝ)))) atTop (𝓝 (peak v b*e)) := by
    have h := (edge.tail.comp htend).mul_const e
    simp only [rpow_one] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    change (halfLaw v b).real (Iic (e/(n:ℝ)))/(e/(n:ℝ))*e=(n:ℝ)*(halfLaw v b).real (Iic (e/(n:ℝ)))
    field_simp [he0.ne',Nat.cast_ne_zero.mpr hn.ne']
  filter_upwards [eventually_gt_atTop (0:ℕ),hmass.eventually (Iio_mem_nhds hA)] with n hn hn'
  let Bad (i : Fin n) := {ω | s.obs i ω≤e/(n:ℝ)}
  have hsub : {ω | markPath s f n ω≠markPath s (g A) n ω}⊆⋃ i,Bad i := by
    intro ω hw
    by_contra hh
    apply hw
    unfold markPath
    apply Finset.sum_congr rfl
    intro i hi
    have h : ¬s.obs i ω≤e/(n:ℝ) := fun h ↦ hh (mem_iUnion.mpr ⟨i,h⟩)
    have h' : e≤(n:ℝ)*s.obs i ω := by
      have hh := (div_lt_iff₀ (Nat.cast_pos.mpr hn)).mp (lt_of_not_ge h)
      linarith
    exact (approx_eq hv hb hj R A h').symm
  have hB (i : Fin n) : P (Bad i)=(halfLaw v b) (Iic (e/(n:ℝ))) := by
    rw [← (s.law i).map_eq,Measure.map_apply_of_aemeasurable (s.law i).aemeasurable measurableSet_Iic]
    rfl
  calc
    _ ≤ P (⋃ i,Bad i) := measure_mono hsub
    _ ≤ ∑' i,P (Bad i) := measure_iUnion_le _
    _ = (n:ℝ≥0∞)*(halfLaw v b) (Iic (e/(n:ℝ))) := by simp_rw [hB]; simp
    _ ≤ ENNReal.ofReal ε := by
      rw [← ENNReal.ofReal_toReal (measure_ne_top _ _),← ENNReal.ofReal_natCast,← ENNReal.ofReal_mul (Nat.cast_nonneg n)]
      exact ENNReal.ofReal_le_ofReal hn'.le

end Sample
#print axioms path_limit
end Asymptotics.HalfHeldPositivePath
end
