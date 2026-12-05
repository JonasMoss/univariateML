module

public import Asymptotics.Families.GenBetaConditionalAllFreeBounds
public import Asymptotics.Families.GenBetaConditionalHeldUpperConfine
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaConditionalAllFreeConfine
open GenBetaPowerLocal GenBetaConditionalHeldUpperBounds GenBetaConditionalHeldUpperConfine
open GenBetaConditionalHeldLowerBounds
open GenBetaConditionalHeldUpperFaces GenBetaConditionalHeldLower GenBetaConditionalAllFreeBounds
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem gamma_margin {p : V} (hp : p∈positiveDomain) (ha : p 2<1)
    {l u δ : ℝ} (hl : 0<l) (hlu : l≤u) (hd : 0<δ) (hd1 : δ≤1) :
    ∃ ε>0,∀ r∈Icc l u,∀ c∈Icc δ 1,
      (∫ z,gammaFace c r z ∂law p)≤(∫ z,logDensity z p ∂law p)-ε := by
  let K := Icc l u ×ˢ Icc δ 1
  let G (x : ℝ×ℝ) := ∫ z,gammaFace x.2 x.1 z ∂law p
  have hG : ContinuousOn G K := by
    have he : G=fun x ↦ x.2*log x.1-log (Gamma x.2)-x.1*(∫ z,exp z ∂law p)+x.2*(∫ z,z ∂law p) :=
      funext fun x ↦ mean_gamma_eq hp x.2 x.1
    rw [he]
    have hr : ContinuousOn (fun x : ℝ×ℝ ↦ log x.1) K :=
      continuousOn_log.comp continuous_fst.continuousOn (fun x hx ↦
        (hl.trans_le hx.1.1).ne')
    have hc : ContinuousOn (fun x : ℝ×ℝ ↦ log (Gamma x.2)) K := by
      intro x hx
      exact ((Beta.analyticAt_logGamma (hd.trans_le hx.2.1)).continuousAt.comp
        continuous_snd.continuousAt).continuousWithinAt
    fun_prop
  obtain ⟨x,hx,hmax⟩ := (isCompact_Icc.prod isCompact_Icc).exists_isMaxOn
    ((nonempty_Icc.mpr hlu).prod (nonempty_Icc.mpr hd1)) hG
  have hgap : G x < ∫ z,logDensity z p ∂law p := by
    rcases lt_or_eq_of_le hx.2.2 with h | h
    · exact gamma_gap hp (hd.trans_le hx.2.1) h (hl.trans_le hx.1.1)
    · change (∫ z,gammaFace x.2 x.1 z ∂law p)<_
      rw [h]
      simp_rw [← exponentialFace_eq]
      exact exponential_gap hp ha (hl.trans_le hx.1.1)
  refine ⟨_,sub_pos.mpr hgap,fun r hr c hc ↦ ?_⟩
  simpa [G] using hmax (show (r,c)∈K from ⟨hr,hc⟩)

theorem exp_face_max {r m : ℝ} (hr : 0<r) (hm : 0<m) :
    log r-r*m≤ -log m-1 := by
  have H := log_le_sub_one_of_pos (mul_pos hr hm)
  rw [log_mul hr.ne' hm.ne'] at H
  linarith

theorem mean_exponential_majorant {q : V} (hq : q∈positiveDomain) (hc : q 2≤1)
    {B : ℝ} (hB : 0<B) (hA : B≤q 0) {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) :
    meanLL d q≤log (tailRate q)-tailRate q*avg (fun i ↦ exp (d i))+avg d+
      avg (fun i ↦ -log (Kumar.base B (d i))) := by
  have H (z : ℝ) : logDensity z q≤exponentialFace (tailRate q) z+(-log (Kumar.base B z)) :=
    (exponential_majorant hq hc z).trans
      (by rw [sub_eq_add_neg]; exact add_le_add_right (neg_le_neg (log_le_log (Kumar.base_pos hB z) (base_mono hA z))) _)
  have HH := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ H (d i)))
    (inv_nonneg.mpr (Nat.cast_nonneg n))
  rw [Finset.sum_add_distrib,mul_add,empirical_exponential hn] at HH
  simpa [meanLL,avg,div_eq_mul_inv,mul_comm] using HH

theorem mean_gamma_majorant {q : V} (hq : q∈positiveDomain) (hc : q 2≤1)
    {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) :
    meanLL d q≤q 2*log (tailRate q)-log (Gamma (q 2))-tailRate q*avg (fun i ↦ exp (d i))+
      q 2*avg d+(1-q 2)*q 0*avg (fun i ↦ exp (d i)) := by
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ gamma_majorant hq hc (d i))
  have HH := mul_le_mul_of_nonneg_left H (inv_nonneg.mpr (Nat.cast_nonneg n))
  rw [Finset.sum_add_distrib,← Finset.mul_sum,mul_add,empirical_gamma hn] at HH
  convert HH using 1 <;> simp only [meanLL,avg,div_eq_mul_inv] <;> ring


theorem mean_bounded_power {q : V} (hq : q∈positiveDomain) (hc : q 2≤1) {B C G : ℝ}
    (hB : 0<B) (hA : q 0≤B)
    (H : ∀ z,logDensity z q≤C+log (q 2)+q 2*log (tailRate q)+
      (1-q 2)*log (1+q 0)-tailRate q*exp z+(1-q 2)*|z|+z)
    {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) (hG : avg (fun i ↦ |d i|)≤G) (hG0 : 0≤G) :
    meanLL d q≤C+log (1+B)+log (q 2)+q 2*log (tailRate q)+
      (1-q 2)*log (1+tailRate q)-tailRate q*avg (fun i ↦ exp (d i))+2*G := by
  have H1 := mean_rate_bound hq (c:=q 2) (C:=C+log (1+B)+log (q 2)) rfl
    (fun z ↦ by
      have HH := log_le_log (show 0<1+q 0 by positivity [hq.1]) (add_le_add_right hA 1)
      have hR : 0≤log (1+tailRate q) := log_nonneg (by unfold tailRate; linarith [mul_pos hq.1 hq.2.1])
      nlinarith [H z,mul_le_mul_of_nonneg_left HH (sub_nonneg.mpr hc),
        mul_nonneg hq.2.2.le (log_nonneg (by linarith : 1≤1+B)),
        mul_nonneg (sub_nonneg.mpr hc) hR]) hn d
  have hlogG : avg d≤G := by
    unfold avg
    exact (div_le_div_of_nonneg_right (Finset.sum_le_sum (fun i _ ↦ le_abs_self (d i))) (Nat.cast_nonneg n)).trans hG
  nlinarith [mul_le_mul_of_nonneg_left hG (sub_nonneg.mpr hc),mul_nonneg hq.2.2.le hG0]

set_option maxHeartbeats 800000 in
/-- Uniform confinement of the entire subunit-candidate region, even
when power and both beta shapes are allowed to move together. The
remaining all-free obligation is separation from superunit candidates. -/
theorem confines_non_superunit {p : V} (hp : p∈domain) (ha : p 2<1) (s : IIDSample P (law p)) :
    ∃ K : Set V,IsCompact K ∧ K⊆positiveDomain ∧ p∈K ∧
      ∃ δ>0,Excludes P (meanGap s logDensity p) {q | q∈positiveDomain ∧ q 2≤1 ∧ q∉K} δ := by
  let := law_isProbabilityMeasure hp.1
  let m := ∫ z,exp z ∂law p
  let g := ∫ z,z ∂law p
  let l := ∫ z,logDensity z p ∂law p
  let G := (∫ z,|z| ∂law p)+1
  have hi : Integrable exp (law p) := by simpa using integrable_exp hp.1 (t:=1) (by linarith [hp.1.2.2])
  have hm : 0<m := by
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ (exp_pos x).le) hi).mpr
    rw [show Function.support exp=univ by ext x; simp [Function.mem_support,exp_ne_zero]]
    simp
  have hG : 0<G := by dsimp [G]; linarith [integral_nonneg (μ:=law p) (fun z : ℝ ↦ abs_nonneg z)]
  have hExp := exponential_gap hp.1 ha (inv_pos.mpr hm)
  rw [mean_exponential_eq hp.1,log_inv,inv_mul_cancel₀ hm.ne'] at hExp
  change -log m-1+g<l at hExp
  let ε := min (1/16) ((l-(-log m-1+g))/16)
  have hε : 0<ε := lt_min (by norm_num) (by linarith)
  have hε1 : ε≤1/16 := min_le_left _ _
  have hεgap : 16*ε≤l-(-log m-1+g) := by dsimp [ε]; linarith [min_le_right (1/16:ℝ) ((l-(-log m-1+g))/16)]
  obtain ⟨B₀,hB₀⟩ := eventually_atTop.mp ((penalty_expectation_zero hp.1).eventually (Iio_mem_nhds hε))
  let B := max 1 B₀
  have hB : 0<B := zero_lt_one.trans_le (le_max_left _ _)
  have hpen : (∫ z,-log (Kumar.base B z) ∂law p)<ε :=
    hB₀ B (le_max_right _ _)
  have hpi : Integrable (fun z ↦ -log (Kumar.base B z)) (law p) := by
    apply ((integrable_obs hp.1).abs.add (integrable_const (log (1+B⁻¹)))).mono'
      ((measurable_log.comp (show Measurable (Kumar.base B) by unfold Kumar.base; fun_prop)).neg.aestronglyMeasurable)
    exact ae_of_all _ fun z ↦ by
      change |-log (Kumar.base B z)|≤|z|+log (1+B⁻¹)
      rw [abs_of_nonneg (Kumar.log_base_bounds hB z).1]
      exact (Kumar.log_base_bounds hB z).2
  obtain ⟨C,hC⟩ := logDensity_uniform_subunit
  obtain ⟨lo,hlo,up,hup,c0,hc0,hbox⟩ := rate_shape_box (half_pos hm) hG.le (l-1) (C+log (1+B))
  let c := min c0 1
  have hc : 0<c := lt_min hc0 zero_lt_one
  have hc1 : c≤1 := min_le_right _ _
  obtain ⟨δ,hδ,hface⟩ := gamma_margin hp.1 ha hlo hup hc hc1
  let ζ := min ε (δ/16)
  have hζ : 0<ζ := lt_min hε (by positivity)
  have hζε : ζ≤ε := min_le_left _ _
  have hζδ : 16*ζ≤δ := by dsimp [ζ]; linarith [min_le_right ε (δ/16)]
  let A := min B (ζ/(2*m))
  have hA : 0<A := lt_min hB (div_pos hζ (by positivity [hm]))
  have hAB : A≤B := min_le_left _ _
  let K₀ := {q : V | q 0∈Icc A B ∧ q 2∈Icc c 1 ∧ tailRate q∈Icc lo up}
  have hK0 : IsCompact K₀ := by
    let f (z : ℝ×ℝ×ℝ) : V := WithLp.toLp 2 ![z.1,z.2.2/z.1,z.2.1]
    have hf : ContinuousOn f (Icc A B ×ˢ (Icc c 1 ×ˢ Icc lo up)) := by
      intro x hx
      apply ContinuousAt.continuousWithinAt
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
      apply continuousAt_pi.mpr
      intro i
      fin_cases i <;> fun_prop (disch := exact (hA.trans_le hx.1.1).ne')
    have he : f '' (Icc A B ×ˢ (Icc c 1 ×ˢ Icc lo up))=K₀ := by
      ext q
      constructor
      · rintro ⟨z,hz,rfl⟩
        refine ⟨hz.1,hz.2.1,?_⟩
        change z.1*(z.2.2/z.1)∈Icc lo up
        rw [mul_div_cancel₀ _ (hA.trans_le hz.1.1).ne']
        exact hz.2.2
      · rintro ⟨h0,h2,hr⟩
        refine ⟨(q 0,q 2,tailRate q),⟨h0,h2,hr⟩,?_⟩
        ext i
        fin_cases i
        · rfl
        · change tailRate q/q 0=q 1
          unfold tailRate
          field_simp [(hA.trans_le h0.1).ne']
        · rfl
    rw [← he]
    exact (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).image_of_continuousOn hf
  let K := K₀∪{p}
  have hKD : K⊆positiveDomain := by
    rintro q (⟨h0,h2,hr⟩|h)
    · have hq0 := hA.trans_le h0.1
      have hqrate : 0<q 0*q 1 := hlo.trans_le hr.1
      exact ⟨hq0,pos_of_mul_pos_right hqrate hq0.le,hc.trans_le h2.1⟩
    · exact (show q=p from h) ▸ hp.1
  let D := {q | q∈positiveDomain ∧ q 2≤1 ∧ q∉K}
  let E (n : ℕ) := {w | ∀ q∈D,ζ≤meanGap s logDensity p n w q}
  refine ⟨K,hK0.union isCompact_singleton,hKD,Or.inr rfl,ζ/2,half_pos hζ,
    E,?_,fun n w hw q hq ↦ (half_lt_self hζ).trans_le (hw q hq)⟩
  apply nullEvent_failure
  · intro n
    let Z (w : Ω) (i : Fin n) := s.obs i w
    let T := ⋂ q : D,{d : Fin n→ℝ | ζ≤meanLL d p-meanLL d q.val}
    have hT : MeasurableSet T := (isClosed_iInter fun q : D ↦
      isClosed_le continuous_const ((GenBetaConditionalHeldLower.meanLL_continuous p).sub
        (GenBetaConditionalHeldLower.meanLL_continuous q.val))).measurableSet
    have he : E n=Z⁻¹' T := by
      ext w
      simp only [E,T,mem_setOf_eq,mem_preimage,mem_iInter,Subtype.forall]
      unfold meanGap Z
      simp_rw [meanLL_eq s]
    rw [he]
    exact (SupportDeletedDomination.data_aemeasurable s n).nullMeasurableSet_preimage hT
  · filter_upwards [s.empiricalMean_tendsto_ae measurable_exp hi,
      s.empiricalMean_tendsto_ae measurable_id (integrable_obs hp.1),
      s.empiricalMean_tendsto_ae (continuous_abs.measurable) (integrable_obs hp.1).abs,
      s.empiricalMean_tendsto_ae (continuous_logDensity p).measurable (integrable_logDensity hp hp),
      s.empiricalMean_tendsto_ae (measurable_log.comp (show Measurable (Kumar.base B) by unfold Kumar.base; fun_prop)).neg hpi] with w hm' hg' hG' hl' hP'
    let ν := ζ/(up+1)
    have hν : 0<ν := by dsimp [ν]; positivity [hlo.trans_le hup]
    have hlogm : Tendsto (fun n ↦ log (empiricalMean s exp n w)) atTop (𝓝 (log m)) :=
      (continuousAt_log hm.ne').tendsto.comp hm'
    filter_upwards [hm'.eventually_const_lt (show m/2<m by linarith),
      hm'.eventually_lt_const (show m<2*m by linarith),
      hm'.eventually (Metric.ball_mem_nhds m hν),hg'.eventually (Metric.ball_mem_nhds g hζ),
      hG'.eventually_lt_const (show (∫ z,|z| ∂law p)<G by dsimp [G]; linarith),
      hl'.eventually_const_lt (show l-ζ<l by linarith),
      hP'.eventually_lt_const (show (∫ z,-log (Kumar.base B z) ∂law p)<2*ε by linarith),
      hlogm.eventually (Metric.ball_mem_nhds (log m) hζ),
      eventually_gt_atTop (0:ℕ)] with n hm0 hm1 hm2 hg hG0 hl hP hlog hn
    intro q hq
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    have hm0' : m/2≤avg (fun i ↦ exp (d i)) := by rw [GenBetaConditionalHeldLower.avg_eq' s]; exact hm0.le
    have hm1' : avg (fun i ↦ exp (d i))≤2*m := by rw [GenBetaConditionalHeldLower.avg_eq' s]; exact hm1.le
    have hm2' : |avg (fun i ↦ exp (d i))-m|<ν := by
      rw [GenBetaConditionalHeldLower.avg_eq' s]
      exact Metric.mem_ball.mp hm2
    have hg' : |avg d-g|<ζ := by
      change |avg (fun i : Fin n ↦ id (s.obs i w))-g|<ζ
      rw [GenBetaConditionalHeldLower.avg_eq' s]
      exact Metric.mem_ball.mp hg
    have habs : avg (fun i ↦ |d i|)≤G := by rw [GenBetaConditionalHeldLower.avg_eq' s]; exact hG0.le
    have hl' : l-ζ<meanLL d p := by rw [meanLL_eq s]; exact hl
    have hP' : avg (fun i ↦ -log (Kumar.base B (d i)))≤2*ε := by
      change avg (fun i : Fin n ↦ (-log ∘ Kumar.base B) (s.obs i w))≤2*ε
      rw [GenBetaConditionalHeldLower.avg_eq' s]
      exact hP.le
    have hlog' : |log (avg (fun i ↦ exp (d i)))-log m|<ζ := by
      rw [GenBetaConditionalHeldLower.avg_eq' s]
      exact Metric.mem_ball.mp hlog
    have hr : 0<tailRate q := mul_pos hq.1.1 hq.1.2.1
    have hmain : meanLL d q<meanLL d p-ζ := by
      by_cases hlevel : l-2*ζ≤meanLL d q
      · have hBq : q 0≤B := by
          by_contra! hbad
          have H := mean_exponential_majorant hq.1 hq.2.1 hB hbad.le hn d
          have HH := exp_face_max hr ((half_pos hm).trans_le hm0')
          linarith only [hlevel,H,HH,hP',(abs_lt.mp hlog').1,(abs_lt.mp hg').2,hζε,hεgap,hε]
        have H := mean_bounded_power hq.1 hq.2.1 hB hBq (hC q hq.1 hq.2.1) hn d habs hG.le
        have H' := hbox (tailRate q) (q 2) hr hq.1.2.2 hq.2.1
          ((show l-1≤meanLL d q by linarith only [hlevel,hζε,hε1]).trans
            (H.trans (by linarith only [mul_le_mul_of_nonneg_left hm0' hr.le])))
        have hcb : c≤q 2 := (min_le_left _ _).trans H'.2
        have hAq : q 0<A := by
          by_contra! hbad
          exact hq.2.2 (Or.inl ⟨⟨hbad,hBq⟩,⟨hcb,hq.2.1⟩,H'.1⟩)
        have Hga := mean_gamma_majorant hq.1 hq.2.1 hn d
        have Hgap := hface _ H'.1 _ ⟨hcb,hq.2.1⟩
        rw [mean_gamma_eq hp.1] at Hgap
        have h_err := mul_le_mul_of_nonneg_left (show m-avg (fun i ↦ exp (d i))≤ν by linarith [(abs_lt.mp hm2').1]) hr.le
        have h1 := mul_le_mul_of_nonneg_left ((abs_lt.mp hg').2.le) hq.1.2.2.le
        have h2 : tailRate q*ν≤ζ := by
          dsimp [ν]
          have hU : 0<up+1 := by linarith [hlo.trans_le hup]
          have H := mul_le_mul_of_nonneg_right H'.1.2 (div_nonneg hζ.le hU.le)
          have HH : up*(ζ/(up+1))≤ζ := by
            rw [← mul_div_assoc]
            apply (div_le_iff₀ hU).mpr
            nlinarith
          exact H.trans HH
        have h3 : (1-q 2)*q 0*avg (fun i ↦ exp (d i))≤ζ := by
          have hqA := hAq.le.trans (min_le_right B (ζ/(2*m)))
          have hqM : q 0*(2*m)≤ζ := (le_div_iff₀ (by positivity [hm])).mp hqA
          have Hq := mul_le_mul_of_nonneg_left hm1' hq.1.1.le
          have hQ : 0≤q 0*avg (fun i ↦ exp (d i)) := by positivity [hq.1.1,(half_pos hm).trans_le hm0']
          nlinarith only [mul_nonneg hq.1.2.2.le hQ,Hq,hqM]
        have h4 := mul_le_mul_of_nonneg_right hq.2.1 hζ.le
        change _≤l-δ at Hgap
        nlinarith only [Hga,Hgap,h_err,h1,h2,h3,h4,hl',hζδ,hζ]
      · linarith only [hl',hlevel]
    change ζ≤meanGap s logDensity p n w q
    unfold meanGap
    rw [← meanLL_eq s n w p,← meanLL_eq s n w q]
    linarith only [hmain]

end Asymptotics.GenBetaConditionalAllFreeConfine
