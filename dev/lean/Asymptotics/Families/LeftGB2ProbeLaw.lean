module
public import Asymptotics.Families.LeftGB2RaceFaces

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftGB2ProbeLaw
open LeftGB2RaceFaces LeftGB2LimitFaces LeftGB2SmoothLimit LeftGB2KinkLimit
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4GedProfilePath Twopiece4ExponentialRace LeftLayerRace LeftEWLayerSample
open LeftLayerKernel GB2LayerCommon
open scoped LeftLayerKernel.Burr

noncomputable def gainMark (n : ℕ) (x : Fin n→ℝ) (ell z q : ℝ) :=
  if hn : 0<n then ell*z+(n:ℝ)*oneSidedCorrection (ell/(n:ℝ)) q-
    (ell/(n:ℝ)+q)*markSum Burr.L hn x (ell,z) else 0

theorem gainMark_meas (n : ℕ) (ell z q : ℝ) (hell : 0<ell) :
    Measurable (fun x : Fin n→ℝ ↦ gainMark n x ell z q) := by
  by_cases hn : 0<n
  · simp only [gainMark,dite_eq_left hn]
    have H : Continuous (fun x : Fin n→ℝ ↦ markSum Burr.L hn x (ell,z)) := by
      unfold markSum
      apply continuous_finsetSum
      intro i _
      exact Burr.L_cont.comp (continuous_exp.comp (((first_continuous hn).sub (continuous_apply i)).div_const ell |>.const_add z))
    exact measurable_const.sub (H.measurable.const_mul _)
  · simp [gainMark,hn]

theorem gainMark_perm (n : ℕ) (ell z q : ℝ) (x : Fin n→ℝ) (e : Equiv.Perm (Fin n)) :
    gainMark n (x ∘ e) ell z q=gainMark n x ell z q := by
  by_cases hn : 0<n
  · simp only [gainMark,dite_eq_left hn,LeftEWLayerLaw.markSum_perm]
  · simp [gainMark,hn]

theorem gainMark_race {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) (hx : ∀ i,0<x i)
    {ell : ℝ} (hell : 0<ell) (z q : ℝ) :
    gainMark n (arrivals n (1/(n:ℝ)) (fun j ↦ x j.val)) ell z q=raceSmooth n x ell z q := by
  simp only [gainMark,dite_eq_left hn,raceSmooth,markSum_race Burr.L hn x hx (ell,z) hell]

noncomputable def probes (ell z q β t : ℝ) (n : ℕ) (x : Fin n→ℝ) : ℝ×ℝ×ℝ :=
  (gainMark n x ell z q,
    gainMark n x ell (z-log ((n:ℝ)+1)) ((n:ℝ)+1),
    gainMark n x (1/(((n:ℝ)+1)*β)) (t/(1/(((n:ℝ)+1)*β))) (1/((n:ℝ)+1)))

noncomputable def raceProbes (ell z q β t : ℝ) (n : ℕ) (x : ℕ→ℝ) : ℝ×ℝ×ℝ :=
  (raceSmooth n x ell z q,raceSmooth n x ell (z-log ((n:ℝ)+1)) ((n:ℝ)+1),
    raceSmooth n x (1/(((n:ℝ)+1)*β)) (t/(1/(((n:ℝ)+1)*β))) (1/((n:ℝ)+1)))

noncomputable def limitProbes (ell z q β t : ℝ) (x : ℕ→ℝ) : ℝ×ℝ×ℝ :=
  (smooth x ell z q,gammaFace x ell z,criterion x β t)

theorem probes_meas {ell z q β t : ℝ} (hell : 0<ell) (hβ : 0<β) (n : ℕ) :
    Measurable (probes ell z q β t n) :=
  (gainMark_meas n _ _ _ hell).prodMk ((gainMark_meas n _ _ _ hell).prodMk
    (gainMark_meas n _ _ _ (by positivity)))

theorem probes_perm (ell z q β t : ℝ) (n : ℕ) (x : Fin n→ℝ) (e : Equiv.Perm (Fin n)) :
    probes ell z q β t n (x ∘ e)=probes ell z q β t n x := by
  unfold probes
  simp only [gainMark_perm]

theorem race_eq {ell z q β t : ℝ} (hell : 0<ell) (hβ : 0<β) {n : ℕ} (hn : 0<n)
    (x : ℕ→ℝ) (hx : ∀ i,0<x i) :
    probes ell z q β t n (arrivals n (1/(n:ℝ)) (fun i ↦ x i.val))=raceProbes ell z q β t n x := by
  unfold probes raceProbes
  simp only [gainMark_race hn x hx hell]
  rw [gainMark_race hn x hx (show 0<1/(((n:ℝ)+1)*β) by positivity)]

theorem race_limit_ae {ell z q β t : ℝ} (hell : 0<ell) (hq : 0<q) (hz : 0≤z) (hβ : 0<β) :
    ∀ᵐ x ∂stdExpSpace,Tendsto (fun n ↦ raceProbes ell z q β t n x) atTop (𝓝 (limitProbes ell z q β t x)) := by
  filter_upwards [raw_positive,tail_good] with x hx hg
  have h1 := smooth_limit hx hg hell hq z hz
  have h2 := gamma_race_limit hx hg hell z (tendsto_atTop_add_const_right _ 1 (tendsto_natCast_atTop_atTop (R:=ℝ)))
  have h0 : Tendsto (fun n : ℕ ↦ 1/((n:ℝ)+1)) atTop (𝓝 0) := by
    have H := tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_right _ 1 (tendsto_natCast_atTop_atTop (R:=ℝ)))
    simpa [Function.comp_def,one_div] using H
  have h3 := kink_race_limit hx hg hβ t h0 (Eventually.of_forall fun n ↦ by positivity)
  have H : Tendsto (fun n ↦ raceSmooth n x (1/(((n:ℝ)+1)*β)) (t/(1/(((n:ℝ)+1)*β))) (1/((n:ℝ)+1))) atTop
      (𝓝 (criterion x β t)) := by
    apply h3.congr
    intro n
    have he : 1/((n:ℝ)+1)/β=1/(((n:ℝ)+1)*β) := by rw [div_div]
    rw [he]
  exact h1.prodMk_nhds (h2.prodMk_nhds H)

theorem race_probe_law {ell z q β t : ℝ} (hell : 0<ell) (hβ : 0<β) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (raceProbes ell z q β t n)=(product n (1/(n:ℝ))).map (probes ell z q β t n) := by
  let f (x : Fin n→ℝ) := probes ell z q β t n (arrivals n (1/(n:ℝ)) x)
  have hf : Measurable f := (probes_meas hell hβ n).comp (arrivals_measurable n _)
  have hp : Measurable (fun x : ℕ→ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have he : raceProbes ell z q β t n =ᵐ[stdExpSpace] f ∘ (fun w i ↦ w i.val) := by
    filter_upwards [raw_positive] with w hw
    exact (race_eq hell hβ hn w hw).symm
  rw [Measure.map_congr he,← Measure.map_map hf hp,prefix_law]
  ext A hA
  rw [Measure.map_apply hf hA,Measure.map_apply (probes_meas hell hβ n) hA]
  let path := probes ell z q β t n
  let F (x : Fin n→ℝ) := (path ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) x
  have hF : Measurable F := measurable_const.indicator ((probes_meas hell hβ n) hA)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : F (x ∘ e)=F x := by
    have he : path (x ∘ e)=path x := probes_perm ell z q β t n x e
    have hmem : (x ∘ e)∈path ⁻¹' A ↔ x∈path ⁻¹' A := by
      change path (x ∘ e)∈A ↔ path x∈A
      rw [he]
    by_cases hx : x∈path ⁻¹' A
    · unfold F; rw [indicator_of_mem hx,indicator_of_mem (hmem.mpr hx)]; rfl
    · unfold F; rw [indicator_of_notMem hx,indicator_of_notMem (fun h ↦ hx (hmem.mp h))]
  have H := arrivals_lintegral n (show 0<1/(n:ℝ) by positivity) F hF hsym
  have he : (fun x ↦ F (arrivals n (1/(n:ℝ)) x))=
      (f ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) := by funext x; rfl
  rw [he,lintegral_indicator_one (hf hA)] at H
  rw [show F=(path ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) from rfl,
    lintegral_indicator_one ((probes_meas hell hβ n) hA)] at H
  exact H

theorem raceSmooth_meas (n : ℕ) (ell z q : ℝ) : Measurable (fun x : ℕ→ℝ ↦ raceSmooth n x ell z q) := by
  unfold raceSmooth transformedTail
  apply measurable_const.sub
  apply Measurable.const_mul
  apply measurable_const.add
  apply Finset.measurable_fun_sum
  intro i _
  apply Burr.L_cont.measurable.comp
  apply Measurable.const_mul
  unfold raceTerm
  split_ifs with hi
  · unfold heat
    split_ifs
    · exact measurable_const
    · apply Measurable.exp
      apply Measurable.div_const
      apply Measurable.neg
      unfold raceGap
      exact Finset.measurable_fun_sum _ (fun j _ ↦ ((measurable_pi_apply (j+1)).div_const _).mul_const _)
  · exact measurable_const

theorem raceProbes_meas (ell z q β t : ℝ) (n : ℕ) : Measurable (raceProbes ell z q β t n) :=
  (raceSmooth_meas n _ _ _).prodMk ((raceSmooth_meas n _ _ _).prodMk (raceSmooth_meas n _ _ _))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def sampleProbes (ell z q β t : ℝ) (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) :=
  probes ell z q β t n (LeftGammaRace.marks s n w)

/-- Joint comparison of three actual finite GB2 candidates on the same
sample. The three Poisson gains must not be treated as independent. -/
theorem sample_probe_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) {ell z q β t : ℝ}
    (hell : 0<ell) (hq : 0<q) (hz : 0≤z) (hβ : 0<β) :
    TendstoInDistribution (sampleProbes ell z q β t s) atTop (limitProbes ell z q β t)
      (fun _ ↦ P) stdExpSpace := by
  have hm (n : ℕ) := (raceProbes_meas ell z q β t n).aemeasurable (μ:=stdExpSpace)
  have H := race_limit_ae (t:=t) hell hq hz hβ
  have h := tendstoInDistribution_of_ae_tendsto hm
    (aemeasurable_of_tendsto_metrizable_ae atTop hm H) H
  refine ⟨fun n ↦ (probes_meas hell hβ n).comp_aemeasurable (LeftGammaRace.marks_measurable s n),
    h.aemeasurable_limit,?_⟩
  apply h.tendsto.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change stdExpSpace.map (raceProbes ell z q β t n)=P.map (sampleProbes ell z q β t s n)
  rw [race_probe_law hell hβ hn]
  change _=P.map (probes ell z q β t n ∘ LeftGammaRace.marks s n)
  rw [← AEMeasurable.map_map_of_aemeasurable (probes_meas hell hβ n).aemeasurable (LeftGammaRace.marks_measurable s n),
    LeftGammaRace.marks_law ha s hn]

#print axioms sample_probe_limit
#print axioms race_probe_law
#print axioms race_limit_ae
end Asymptotics.LeftGB2ProbeLaw
