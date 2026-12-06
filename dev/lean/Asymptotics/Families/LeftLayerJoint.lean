module
public import Asymptotics.Families.LeftLayerRace
public import Asymptotics.Families.LeftGammaJointRace

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftLayerJoint
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftGammaJointRace LeftLayerRace

/-- The discarded race tail after the shared prefix is small for any
loss bounded linearly in its heat argument. -/
theorem transformed_splice_diff {K : ℝ→ℝ} {C : ℝ} (hC : 0≤C)
    (hb : ∀ u≥0,‖K u‖≤C*u) {n : ℕ} {R S : ℝ} (hR : 0<R)
    (w : ℕ→ℝ) (hw : ∀ j,0<w j) (hk : 2≤Nat.sqrt n)
    (p : ℝ×ℝ) (hp : p∈Icc 0 R ×ˢ Icc 0 S) :
    |transformedTail K n (splice n w) p-transformedTail K n (even w) p|≤
      (2*C*exp S)*((n:ℝ)*exp (-gap (even w) (Nat.sqrt n-2)/R)) := by
  let k := Nat.sqrt n
  have hx : ∀ j,0<even w j := fun j ↦ hw _
  have hy : ∀ j,0<splice n w j := by intro j; unfold splice even odd; split <;> apply hw
  have he : gap (splice n w) (k-2)=gap (even w) (k-2) :=
    splice_prefix_gap n w _ (by omega)
  let B := exp (-gap (even w) (k-2)/R)
  unfold transformedTail
  rw [← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  calc
    _ ≤ ∑ i∈Finset.range (n-1),2*C*exp S*B := by
      apply Finset.sum_le_sum
      intro i hi
      by_cases h : i+1<k
      · have H := splice_gap_eq n w i h
        simp only [raceTerm,H,sub_self,abs_zero]
        positivity
      · have hb' : k - 2 ≤ i := by omega
        have heven := raceTerm_bound hx hR n i hp.1
        have hsplice := raceTerm_bound hy hR n i hp.1
        have h1 : raceTerm n (even w) i p.1≤B :=
          (heven.2.1.trans heven.2.2).trans (exp_le_exp.mpr
            (div_le_div_of_nonneg_right (neg_le_neg (gap_mono hx hb')) hR.le))
        have h2 : raceTerm n (splice n w) i p.1≤B :=
          (hsplice.2.1.trans hsplice.2.2).trans (exp_le_exp.mpr
            (div_le_div_of_nonneg_right (neg_le_neg (by rw [← he]; exact gap_mono hy hb')) hR.le))
        have hbound (u : ℝ) (hu : 0≤u) (hU : u≤B) :
            |K (exp p.2*u)|≤C*exp S*B := by
          rw [← Real.norm_eq_abs]
          apply (hb _ (mul_nonneg (exp_pos _).le hu)).trans
          rw [mul_assoc]
          exact mul_le_mul_of_nonneg_left (mul_le_mul (exp_le_exp.mpr hp.2.2) hU hu (exp_pos _).le) hC
        exact (abs_sub _ _).trans (by linarith [hbound _ heven.1 h1,hbound _ hsplice.1 h2])
    _ ≤ _ := by
      simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      have hn : ((n-1:ℕ):ℝ)≤n := Nat.cast_le.mpr (Nat.sub_le n 1)
      unfold B k
      nlinarith only [mul_le_mul_of_nonneg_right hn (show 0≤2*C*exp S*exp (-gap (even w) (Nat.sqrt n-2)/R) by positivity)]

theorem transformed_splice_vanishes {K : ℝ→ℝ} {C : ℝ} (hC : 0≤C)
    (hb : ∀ u≥0,‖K u‖≤C*u) {R S : ℝ} (hR : 0<R) (w : ℕ→ℝ)
    (hw : ∀ j,0<w j) (hg : (headTail (even w)).1∈goodTail) :
    TendstoUniformlyOn (fun n p ↦ transformedTail K n (splice n w) p-
      transformedTail K n (even w) p) (fun _ ↦ 0) atTop (Icc 0 R ×ˢ Icc 0 S) := by
  have ht := (splice_tail_vanishes hR w hw hg).const_mul (2*C*exp S)
  rw [mul_zero] at ht
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  filter_upwards [sqrt_tends.eventually (eventually_ge_atTop 2),ht.eventually (Iio_mem_nhds hε)] with n hn hεn p hp
  rw [dist_comm,Real.dist_eq,sub_zero]
  exact (transformed_splice_diff hC hb hR w hw hn p hp).trans_lt hεn

noncomputable def jointLaw : Measure ((ℕ→ℝ)×ℝ) := stdExpSpace.prod (gaussianReal 0 1)
instance : IsProbabilityMeasure jointLaw := by unfold jointLaw; infer_instance

/-- Independent early race marks and Gaussian bulk, using exactly the
gamma prefix splice. A new layer only supplies its uniform path limit. -/
theorem splice_joint_of {E : Type*} [NormedAddCommGroup E] [SecondCountableTopology E]
    [MeasurableSpace E] [BorelSpace E] (F : ℕ→(ℕ→ℝ)→E) (G : (ℕ→ℝ)→E)
    (hF : ∀ n,Measurable (F n)) (hG : Measurable G)
    (hconv : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ F n (splice n w)) atTop (𝓝 (G (even w)))) :
    TendstoInDistribution (fun n w ↦ (F n (splice n w),bulk n (splice n w)))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ (G z.1,z.2)) (fun _ ↦ stdExpSpace) jointLaw := by
  let A (w : ℕ→ℝ) := G (even w)
  let B (n : ℕ) (w : ℕ→ℝ) := bulk n (odd w)
  have hA : Measurable A := hG.comp even_meas
  have hB (n : ℕ) : Measurable (B n) := (bulk_meas n).comp odd_meas
  have hAB (n : ℕ) : stdExpSpace.map (fun w ↦ (A w,B n w))=
      (stdExpSpace.map G).prod (stdExpSpace.map (bulk n)) := by
    change stdExpSpace.map ((Prod.map G (bulk n)) ∘ (fun w ↦ (even w,odd w)))=_
    rw [← Measure.map_map (hG.prodMap (bulk_meas n)) (even_meas.prodMk odd_meas),
      even_odd_law,← Measure.map_prod_map _ _ hG (bulk_meas n)]
  let target (z : (ℕ→ℝ)×ℝ) := (G z.1,z.2)
  have htarget := (hG.comp measurable_fst).prodMk (measurable_snd : Measurable (Prod.snd : (ℕ→ℝ)×ℝ→ℝ))
  have hT : jointLaw.map target=(stdExpSpace.map G).prod (gaussianReal 0 1) := by
    unfold jointLaw target
    change (stdExpSpace.prod (gaussianReal 0 1)).map (Prod.map G id)=_
    rw [← Measure.map_prod_map _ _ hG measurable_id,Measure.map_id]
  have hlim : TendstoInDistribution (fun n w ↦ (A w,B n w)) atTop target
      (fun _ ↦ stdExpSpace) jointLaw := by
    refine ⟨fun n ↦ (hA.prodMk (hB n)).aemeasurable,htarget.aemeasurable,?_⟩
    let Q : ProbabilityMeasure E :=
      ⟨stdExpSpace.map G,(Measure.isProbabilityMeasure_map_iff hG.aemeasurable).mpr inferInstance⟩
    have H := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp
      ((tendsto_const_nhds (x:=Q) (f:=atTop)).prodMk_nhds bulk_clt.tendsto)
    have hEq : (⟨jointLaw.map target,inferInstance⟩ : ProbabilityMeasure (E×ℝ))=
        ProbabilityMeasure.prod Q (⟨(gaussianReal 0 1).map id,inferInstance⟩ : ProbabilityMeasure ℝ) := by
      apply Subtype.ext
      change jointLaw.map target=(stdExpSpace.map G).prod ((gaussianReal 0 1).map id)
      rw [hT,Measure.map_id]
    rw [hEq]
    apply H.congr
    intro n
    apply Subtype.ext
    exact (hAB n).symm
  have hma (n : ℕ) : Measurable (fun w ↦ (F n (splice n w),bulk n (splice n w))) :=
    ((hF n).comp (splice_meas n)).prodMk ((bulk_meas n).comp (splice_meas n))
  apply limit_of_sub_tendstoInMeasure hlim (fun n ↦ (hma n).aemeasurable)
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hma n).sub (hA.prodMk (hB n))).aestronglyMeasurable
  filter_upwards [hconv,splice_bulk_ae] with w hw hb
  have h : Tendsto (fun n ↦ F n (splice n w)-A w) atTop (𝓝 (0:E)) := by
    have H := hw.sub (tendsto_const_nhds (x:=A w) (f:=atTop))
    change Tendsto _ _ (𝓝 (A w-A w)) at H
    simpa only [sub_self] using H
  exact h.prodMk_nhds hb

#print axioms splice_joint_of
#print axioms transformed_splice_vanishes
end Asymptotics.LeftLayerJoint
