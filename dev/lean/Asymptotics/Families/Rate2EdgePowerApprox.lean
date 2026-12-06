module
public import Asymptotics.Families.Rate2EndpointCriterion
public import Asymptotics.Families.Rate2FullEdgePath

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Rate2EdgePowerApprox
open Rate2EndpointCriterion Rate2FullEdgePath Rate2JointGrid Threshold

/-- Parameters y (physical mark), d and e (outward endpoint displacements),
and t (total temperature). -/
abbrev MarkParam := ℝ×ℝ×ℝ×ℝ

/-- Uniform local power convergence for the actual moving total width.
The limit is the full exponential edge kernel in physical coordinates. -/
theorem actual_mark_uniform {K : Set MarkParam} (hK : IsCompact K)
    {w : ℝ} (hw : 0<w) (ht : ∀ q∈K,0<q.2.2.2) :
    TendstoUniformlyOn (fun (n : ℕ) q ↦ edgePower n
      (w*totalWidth n q.2.1 q.2.2.1) q.2.1 q.2.2.2 q.1)
      (fun q ↦ exp (-(q.1+q.2.1)/(w*q.2.2.2))) atTop K := by
  apply (tendstoLocallyUniformlyOn_iff_tendstoUniformlyOn_of_compact hK).1
  rw [tendstoLocallyUniformlyOn_iff_forall_tendsto]
  intro q hq
  let l := (atTop : Filter ℕ) ×ˢ 𝓝[K] q
  have hs : Tendsto (Prod.snd : ℕ×MarkParam→MarkParam) l (𝓝 q) :=
    tendsto_snd.mono_right nhdsWithin_le_nhds
  have hN : Tendsto (fun z : ℕ×MarkParam ↦ (z.1:ℝ)) l atTop :=
    tendsto_natCast_atTop_atTop.comp tendsto_fst
  have hy : Tendsto (fun z : ℕ×MarkParam ↦ z.2.1) l (𝓝 q.1) :=
    continuous_fst.continuousAt.tendsto.comp hs
  have hd : Tendsto (fun z : ℕ×MarkParam ↦ z.2.2.1) l (𝓝 q.2.1) :=
    (continuous_fst.comp continuous_snd).continuousAt.tendsto.comp hs
  have he : Tendsto (fun z : ℕ×MarkParam ↦ z.2.2.2.1) l (𝓝 q.2.2.1) :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousAt.tendsto.comp hs
  have hT : Tendsto (fun z : ℕ×MarkParam ↦ z.2.2.2.2) l (𝓝 q.2.2.2) :=
    (continuous_snd.comp (continuous_snd.comp continuous_snd)).continuousAt.tendsto.comp hs
  have hW : Tendsto (fun z : ℕ×MarkParam ↦ totalWidth z.1 z.2.2.1 z.2.2.2.1) l (𝓝 1) := by
    simpa [totalWidth,div_eq_mul_inv] using ((hd.add he).mul hN.inv_tendsto_atTop).const_add 1
  have hW' := hW.const_mul w
  rw [mul_one] at hW'
  have H := power_filter hN (hy.add hd) hW' hT hw (ht q hq)
  have H' := Real.continuous_exp.continuousAt.tendsto.comp
    ((hy.add hd).neg.div (hT.const_mul w) (mul_ne_zero hw.ne' (ht q hq).ne'))
  exact (H'.prodMk_nhds H).mono_right
    (nhds_le_uniformity (exp (-(q.1+q.2.1)/(w*q.2.2.2))))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform control of the number of observations in a finite edge window.
This expectation bound is exact for the physical uniform law. -/
theorem window_count_bound (s : IIDSample P (uniformLaw 0 1)) {n : ℕ} (hn : 0<n)
    {M K : ℝ} (hM : 0<M) (hK : 0<K) (hN : M<n) :
    P.real {ω | K<((Finset.range n).filter (fun i ↦
      (n:ℝ)*s.obs i ω∈Ioc (0:ℝ) M)).card}≤M/K := by
  classical
  let G := (Ioc (0:ℝ) (M/n)).indicator (fun _ : ℝ ↦ (1:ℝ))
  have hG : Measurable G := measurable_const.indicator measurableSet_Ioc
  let _ := uniformLaw_probability (by norm_num : (0:ℝ)<1)
  have hi : Integrable G (uniformLaw 0 1) := (integrable_const _).indicator measurableSet_Ioc
  let S (ω : Ω) := ∑ i∈Finset.range n,G (s.obs i ω)
  have hI : Integrable S P :=
    integrable_finsetSum _ (fun i _ ↦ (s.law i).integrable_comp hi)
  have he (ω : Ω) : S ω=((Finset.range n).filter (fun i ↦
      (n:ℝ)*s.obs i ω∈Ioc (0:ℝ) M)).card := by
    unfold S
    rw [Finset.card_filter,Nat.cast_sum]
    apply Finset.sum_congr rfl
    intro i _
    have hN' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have h : s.obs i ω∈Ioc (0:ℝ) (M/n) ↔ (n:ℝ)*s.obs i ω∈Ioc (0:ℝ) M := by
      simp only [mem_Ioc,le_div_iff₀ hN']
      rw [mul_pos_iff_of_pos_left hN']
      constructor <;> rintro ⟨h1,h2⟩ <;> exact ⟨h1,by simpa [mul_comm] using h2⟩
    by_cases hmem : s.obs i ω∈Ioc (0:ℝ) (M/n)
    · rw [show G (s.obs i ω)=1 from indicator_of_mem hmem _,ite_eq_left (h.mp hmem)]
      norm_num
    · rw [show G (s.obs i ω)=0 from indicator_of_notMem hmem _,ite_eq_right (fun hx ↦ hmem (h.mpr hx))]
      norm_num
  have hmean : (∫ ω,S ω ∂P)=M := by
    unfold S
    rw [integral_finsetSum _ (fun i _ ↦ show Integrable (fun ω ↦ G (s.obs i ω)) P from (s.law i).integrable_comp hi)]
    have hrow (i : ℕ) : (∫ ω,G (s.obs i ω) ∂P)=∫ x,G x ∂uniformLaw 0 1 :=
      (s.law i).integral_comp hi.aestronglyMeasurable
    simp_rw [hrow,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    unfold G
    rw [integral_indicator measurableSet_Ioc,integral_const,smul_eq_mul,mul_one,
      measureReal_def,Measure.restrict_apply_univ,←measureReal_def]
    have hN' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    rw [Rate2UniformCounts.uniform_box_mass (by norm_num) (div_nonneg hM.le hN'.le)
      ((div_lt_iff₀ hN').2 (by simpa using hN))]
    field_simp [hN'.ne'] <;> ring
  have hnon : ∀ᵐ ω ∂P,0≤S ω := ae_of_all _ fun ω ↦ by rw [he]; positivity
  have hu := mul_meas_ge_le_integral_of_nonneg hnon hI K
  rw [hmean] at hu
  apply (measureReal_mono (s₂:={ω | K≤S ω}) (fun ω hw ↦ by change K≤S ω; rw [he]; exact hw.le)).trans
  exact (le_div_iff₀ hK).2 (by simpa [mul_comm] using hu)

/-- The actual one-sided power penalty is uniformly approximated by
the physical exponential-mark sum on every bounded positive-shape
window. The same result applies to the reflected sample for the
right edge. -/
theorem sample_power_uniform (s : IIDSample P (uniformLaw 0 1))
    {w D a R ε : ℝ} (hw : 0<w) (hD : 0≤D) (ha : 0<a) (haR : a≤R) (hε : 0<ε) :
    Tendsto (fun n ↦ P.real {ω | ∃ d∈Icc (-D) D,∃ e∈Icc (-D) D,∃ t∈Icc a R,
      ε<abs ((∑ i∈Finset.range n,edgePower n (w*totalWidth n d e) d t ((n:ℝ)*s.obs i ω))-
        (∑ i∈Finset.range n,exp (-((n:ℝ)*s.obs i ω+d)/(w*t))))}) atTop (𝓝 0) := by
  classical
  let R' := 2*w*R
  have hR : 0<R := ha.trans_le haR
  have hR' : 0<R' := by dsimp [R']; positivity
  let C := 2*exp (D/R')
  have hC : 0<C := by dsimp [C]; positivity
  have heps : 0<ε/(2*C) := by positivity
  rw [tendsto_order]
  refine ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le measureReal_nonneg,?_⟩
  intro η hη
  have htend : Tendsto (fun M : ℝ ↦ R'*exp (-M/R')/(ε/(2*C))) atTop (𝓝 0) := by
    have hh := (tendsto_const_mul_atBot_of_neg (neg_lt_zero.mpr (one_div_pos.mpr hR'))).2
      (tendsto_id : Tendsto (id:ℝ→ℝ) atTop atTop)
    have H := ((tendsto_exp_atBot.comp hh).const_mul R').div_const (ε/(2*C))
    simp only [mul_zero,zero_div] at H
    apply H.congr
    intro m
    change R'*exp (-(1/R')*m)/(ε/(2*C))=_
    rw [show -(1/R')*m= -m/R' by ring]
  obtain ⟨M,hMtail,hMD⟩ := ((htend.eventually (Iio_mem_nhds (show (0:ℝ)<η/2 by positivity))).and
    (eventually_gt_atTop (max D 1))).exists
  have hMp : 0<M := zero_lt_one.trans ((le_max_right D 1).trans_lt hMD)
  have hMD' : D<M := (le_max_left D 1).trans_lt hMD
  let K := 2*M/η+1
  have hK : 0<K := by dsimp [K]; positivity
  have hKprob : M/K<η/2 := by
    apply (div_lt_iff₀ hK).2
    dsimp [K]
    field_simp [hη.ne']
    nlinarith
  let Q : Set MarkParam := Icc 0 M ×ˢ Icc (-D) D ×ˢ Icc (-D) D ×ˢ Icc a R
  have hQ : IsCompact Q := isCompact_Icc.prod (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))
  have ht : ∀ q∈Q,0<q.2.2.2 := fun _ h ↦ ha.trans_le h.2.2.2.1
  have hU := actual_mark_uniform hQ hw ht
  have hU' := (Metric.tendstoUniformlyOn_iff.mp hU) (ε/(2*(K+1))) (by positivity)
  have hs : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (0:ℝ) 1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff measurableSet_Ioo.mem).mpr
      (Twopiece4SgedMarkedUniform.uniform_on_support (by norm_num : (0:ℝ)<1))
  filter_upwards [hU',eventually_gt_atTop (0:ℕ),
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (max M (2*D)))] with n hnU hn hN
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let A := {ω | K<((Finset.range n).filter (fun i ↦
      (n:ℝ)*s.obs i ω∈Ioc (0:ℝ) M)).card}
  let B := {ω | ε/(2*C)≤∑ i∈Finset.range n,Rate2UniformTailProbability.tail n M R' (s.obs i ω)}
  have hAp : P.real A≤M/K := window_count_bound s hn hMp hK ((le_max_left _ _).trans_lt hN)
  have hBp : P.real B≤R'*exp (-M/R')/(ε/(2*C)) :=
    Rate2UniformTailProbability.sample_tail_probability s hn hR' heps M
  have hsub : {ω | ∃ d∈Icc (-D) D,∃ e∈Icc (-D) D,∃ t∈Icc a R,
      ε<abs ((∑ i∈Finset.range n,edgePower n (w*totalWidth n d e) d t ((n:ℝ)*s.obs i ω))-
        (∑ i∈Finset.range n,exp (-((n:ℝ)*s.obs i ω+d)/(w*t))))}≤ᵐ[P] A∪B := by
    filter_upwards [hs] with ω hw' hω
    obtain ⟨d,hd,e,he,t,ht,hbad⟩ := hω
    by_contra! hnot
    have hAc : ((Finset.range n).filter (fun i ↦
      (n:ℝ)*s.obs i ω∈Ioc (0:ℝ) M)).card≤K := le_of_not_gt (fun h ↦ hnot (Or.inl h))
    have hBc : (∑ i∈Finset.range n,Rate2UniformTailProbability.tail n M R' (s.obs i ω))<ε/(2*C) :=
      lt_of_not_ge (fun h ↦ hnot (Or.inr h))
    let W := totalWidth n d e
    have hD2 : 2*D<(n:ℝ) := (le_max_right _ _).trans_lt hN
    have hWp : 0<W := by
      dsimp [W,totalWidth]
      have H := (lt_div_iff₀ hn').2 (show (-1:ℝ)*(n:ℝ)<d+e by linarith [hd.1,he.1])
      linarith
    have hW2 : W≤2 := by
      dsimp [W,totalWidth]
      have H := (div_le_iff₀ hn').2 (show d+e≤1*(n:ℝ) by linarith [hd.2,he.2])
      linarith
    let y (i : ℕ) := (n:ℝ)*s.obs i ω
    let p (i : ℕ) := edgePower n (w*W) d t (y i)
    let q (i : ℕ) := exp (-(y i+d)/(w*t))
    let g (i : ℕ) := (Ioc (0:ℝ) M).indicator (fun _ ↦ ε/(2*(K+1))) (y i)
    let j (i : ℕ) := Rate2UniformTailProbability.tail n M R' (s.obs i ω)
    have hpq (i : ℕ) : |p i-q i|≤g i+C*j i := by
      have hy : 0<y i := mul_pos hn' (hw' i).1
      by_cases hi : y i≤M
      · have H := hnU (y i,d,e,t) ⟨⟨hy.le,hi⟩,hd,he,ht⟩
        have hg : g i=ε/(2*(K+1)) := indicator_of_mem (show y i ∈ Ioc (0:ℝ) M from ⟨hy,hi⟩) _
        rw [hg]
        have hterm : |p i-q i|<ε/(2*(K+1)) := by
          rw [Real.dist_eq,abs_sub_comm] at H
          exact H
        exact hterm.le.trans (le_add_of_nonneg_right (mul_nonneg hC.le
          (Rate2UniformTailProbability.tail_nonneg _ _ _ _)))
      · have hg : g i=0 := indicator_of_notMem (fun h : y i∈Ioc 0 M ↦ hi h.2) _
        have hj : j i=exp (-y i/R') := by
          have hm : s.obs i ω∈Ioi (M/(n:ℝ)) := (div_lt_iff₀ hn').2 (by
            rw [mul_comm]; exact lt_of_not_ge hi)
          unfold j Rate2UniformTailProbability.tail
          rw [indicator_of_mem hm]
          congr 1
          unfold y
          ring
        have hWwt : w*W*t≤R' := by
          dsimp [R']
          nlinarith only [mul_le_mul_of_nonneg_left hW2 hw.le,
            mul_le_mul_of_nonneg_left ht.2 (mul_nonneg hw.le hWp.le),
            mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hW2 hw.le) hR.le]
        have hb1 := Rate2PhysicalTail.physical_tail_bound hn' (mul_pos hw hWp)
          (ha.trans_le ht.1) hR' hWwt hd.1 (hMD'.le.trans (le_of_not_ge hi))
        have hb2 : q i≤exp (-(y i-D)/R') := by
          apply exp_le_exp.mpr
          rw [neg_div,neg_div]
          apply neg_le_neg
          have hwt : w*t≤R' := by dsimp [R']; nlinarith [mul_le_mul_of_nonneg_left ht.2 hw.le]
          exact (div_le_div_of_nonneg_left (by linarith [hMD',le_of_not_ge hi])
            (mul_pos hw (ha.trans_le ht.1)) hwt).trans
            (div_le_div_of_nonneg_right (by linarith [hd.1]) (mul_nonneg hw.le (ha.trans_le ht.1).le))
        have hp0 : 0≤p i := by unfold p edgePower; positivity
        have hq0 : 0≤q i := exp_nonneg _
        rw [hg,hj,zero_add]
        calc
          _ ≤ p i+q i := by simpa [abs_of_nonneg hp0,abs_of_nonneg hq0] using abs_sub (p i) (q i)
          _ ≤ exp (-(y i-D)/R')+exp (-(y i-D)/R') := add_le_add hb1 hb2
          _ = _ := by unfold C; rw [show -(y i-D)/R'=D/R'+ -y i/R' by ring,exp_add]; ring
    have hG : ∑ i∈Finset.range n,g i=ε/(2*(K+1))*((Finset.range n).filter (fun i ↦
      y i∈Ioc (0:ℝ) M)).card := by
      rw [Finset.card_filter,Nat.cast_sum,Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : y i∈Ioc (0:ℝ) M <;> simp [g,hi]
    have hsum : |(∑ i∈Finset.range n,p i)-(∑ i∈Finset.range n,q i)|≤
      ε/(2*(K+1))*K+C*(∑ i∈Finset.range n,j i) := by
      rw [←Finset.sum_sub_distrib]
      apply (Finset.abs_sum_le_sum_abs _ _).trans
      calc
        _ ≤ ∑ i∈Finset.range n,(g i+C*j i) := Finset.sum_le_sum fun i _ ↦ hpq i
        _ ≤ _ := by
          rw [Finset.sum_add_distrib,←Finset.mul_sum,hG]
          exact add_le_add_left (mul_le_mul_of_nonneg_left hAc (show 0≤ε/(2*(K+1)) by positivity)) _
    have hnear : ε/(2*(K+1))*K<ε/2 := by
      rw [div_mul_eq_mul_div]
      apply (div_lt_iff₀ (by positivity : 0<2*(K+1))).2
      nlinarith
    have hfar : C*(∑ i∈Finset.range n,j i)<ε/2 := by
      dsimp [j]
      have H := mul_lt_mul_of_pos_left hBc hC
      rw [show C*(ε/(2*C))=ε/2 by field_simp [hC.ne']] at H
      exact H
    change ε<abs ((∑ i∈Finset.range n,p i)-(∑ i∈Finset.range n,q i)) at hbad
    linarith
  have H := (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans
    (measureReal_union_le A B)
  exact lt_of_le_of_lt H (by linarith [hAp,hBp,hKprob,hMtail])

#print axioms sample_power_uniform
#print axioms actual_mark_uniform
end Asymptotics.Rate2EdgePowerApprox
