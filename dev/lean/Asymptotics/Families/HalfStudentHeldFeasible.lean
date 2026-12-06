module
public import Asymptotics.Families.HalfStudentHeldTrials

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory Metric
namespace Asymptotics.HalfStudentHeldFeasible
open HalfStudentNormalHeldGeometry HalfStudentHeldTrials
open TwoPieceStudentRegular (V halfOrdExt halfOrdExt_zero halfOrdExt_derivative)

noncomputable def join2 (b : ℝ) (p : ℝ×ℝ) :=
  b*H₀-halfOrdExt p.2*(varianceWidth b p.1 p.2-p.1)

theorem join2_zero {b : ℝ} (hb : 0<b) : join2 b 0=0 := by
  simp [join2,halfOrdExt_zero,width_zero hb,H₀]
  ring

theorem join2_diff {b : ℝ} (hb : 0<b) : DifferentiableAt ℝ (join2 b) 0 := by
  have hs : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ p.2) 0 := differentiableAt_snd
  have hc : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ C p.2) 0 := by
    exact C_derivative.differentiableAt.comp (0:ℝ×ℝ) hs
  have hl : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ L p.2) 0 := by
    exact L_derivative.differentiableAt.comp (0:ℝ×ℝ) hs
  have hh : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ halfOrdExt p.2) 0 := by
    exact DifferentiableAt.comp (f:=fun p : ℝ×ℝ ↦ p.2) (g:=halfOrdExt) (0:ℝ×ℝ) halfOrdExt_derivative.differentiableAt hs
  have hd : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ disc b p.1 p.2) 0 := by
    unfold disc
    fun_prop
  have hroot := hd.sqrt (disc_pos hb).ne'
  have hw : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ varianceWidth b p.1 p.2) 0 := by
    unfold varianceWidth
    have hnum : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ -(L p.2)*p.1+sqrt (disc b p.1 p.2)) 0 :=
      (hl.neg.mul differentiableAt_fst).add hroot
    have hden : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ 2*C p.2) 0 := hc.const_mul 2
    have h := hnum.mul (hden.inv (mul_ne_zero two_ne_zero C_zero_pos.ne'))
    convert h using 1
    funext p
    simp [div_eq_mul_inv,disc]
  unfold join2
  fun_prop

theorem join2_fderiv_eq {b : ℝ} (hb : 0<b) (p : ℝ×ℝ) :
    fderiv ℝ (join2 b) 0 p=H₀*p.1/(2*C 0)+b*H₀*p.2/(4*C 0) := by
  have h := (join2_diff hb).hasFDerivAt
  have hline := (hasDerivAt_id (0:ℝ)).smul_const p
  have h' := h.comp_hasDerivAt_of_eq 0 hline (by simp)
  have ho := bothTrial_join_derivative hb p.1 p.2
  have he : (fun h : ℝ ↦ join2 b (h•p))=(fun h ↦ bothTrial b p.1 p.2 h 0) := by
    funext h
    change b*H₀-halfOrdExt (h*p.2)*(varianceWidth b (h*p.1) (h*p.2)-h*p.1)=
      b*H₀-halfOrdExt (p.2*h)*(varianceWidth b (p.1*h) (p.2*h)-p.1*h)
    rw [mul_comm h p.1,mul_comm h p.2]
  change HasDerivAt (fun h : ℝ ↦ join2 b (h•p)) ((fderiv ℝ (join2 b) 0) (1•p)) 0 at h'
  rw [one_smul,he] at h'
  exact h'.unique ho

/-- Uniform tangent estimate of the two-moment feasible chart. -/
theorem join2_uniform {b : ℝ} (hb : 0<b) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0,∀ a t : ℝ, |a|<δ→|t|<δ→
      |join2 b (a,t)-(H₀*a/(2*C 0)+b*H₀*t/(4*C 0))|≤ε*max |a| |t| := by
  have h := (join2_diff hb).hasFDerivAt.isLittleO.bound hε
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp h
  refine ⟨δ,hδ,fun a t ha ht ↦ ?_⟩
  have hdist : dist (a,t) (0:ℝ×ℝ)<δ := by
    rw [dist_zero_right,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs]
    exact max_lt ha ht
  have hh := hδ' hdist
  simpa [join2_zero hb,join2_fderiv_eq hb,Prod.norm_def,Real.norm_eq_abs] using hh

/-- All join/width pairs in the strict positive-profile region admit
an exact, moment-preserving feasible trial with inverse df O(d).
The proof uses a uniform tangent and the intermediate value theorem,
not a pointwise approximate moment constraint. -/
theorem exact_pair_trial {b : ℝ} (hb : 0<b) :
    ∃ δ>0,∃ K>0,∀ d a : ℝ, 0≤d→d<δ→0≤a→a≤H₀*d→
      ∃ t∈Icc (0:ℝ) (K*d),∃ r>0,
        (WithLp.toLp 2 ![d,a,r,t] : V)∈HalfStudentNormalConfine.D ∧
        mean (WithLp.toLp 2 ![d,a,r,t])=b*H₀ ∧
        variance (WithLp.toLp 2 ![d,a,r,t])=b^2*C 0 := by
  let α := H₀/(2*C 0)
  let β := b*H₀/(4*C 0)
  have hα : 0<α := by unfold α; positivity [C_zero_pos,H₀_pos]
  have hβ : 0<β := by unfold β; positivity [C_zero_pos,H₀_pos]
  have hgap : α*H₀<1 := by
    unfold α
    rw [div_mul_eq_mul_div]
    apply (div_lt_one (by positivity [C_zero_pos])).mpr
    rw [C_zero]
    nlinarith [H₀_sq_lt_two_thirds]
  let K := H₀+2/β+1
  have hK : 0<K := by unfold K; positivity [H₀_pos]
  have hKH : H₀≤K := by unfold K; linarith [div_pos two_pos hβ]
  have hKb : 2<β*K := by
    unfold K
    have h := mul_pos hβ H₀_pos
    have h' : β*(2/β)=2 := by field_simp [hβ.ne']
    linarith
  let ε := min ((1-α*H₀)/(2*H₀)) (1/(2*K))
  have hε : 0<ε := lt_min (div_pos (sub_pos.mpr hgap) (by positivity [H₀_pos])) (by positivity)
  obtain ⟨δ,hδ,huniform⟩ := join2_uniform hb hε
  -- The root branch and discriminant remain positive on a fixed ball.
  have hc : ContinuousAt (fun p : ℝ×ℝ ↦ C p.2) 0 :=
    C_derivative.continuousAt.comp (f:=Prod.snd) (x:=(0:ℝ×ℝ)) continuous_snd.continuousAt
  have hl : ContinuousAt (fun p : ℝ×ℝ ↦ L p.2) 0 :=
    L_cont.comp (f:=Prod.snd) (x:=(0:ℝ×ℝ)) continuous_snd.continuousAt
  have hd : ContinuousAt (fun p : ℝ×ℝ ↦ disc b p.1 p.2) 0 := by unfold disc; fun_prop
  have hr : ContinuousAt (fun p : ℝ×ℝ ↦ varianceWidth b p.1 p.2) 0 := by
    unfold varianceWidth
    exact ((hl.neg.mul continuous_fst.continuousAt).add (continuous_sqrt.continuousAt.comp hd)).div
      (hc.const_mul 2) (mul_ne_zero two_ne_zero C_zero_pos.ne')
  obtain ⟨δ',hδ',hball⟩ := Metric.mem_nhds_iff.mp
    ((hc.eventually (Ioi_mem_nhds C_zero_pos)).and
      ((hd.eventually (Ioi_mem_nhds (disc_pos hb))).and
      (hr.eventually (Ioi_mem_nhds (show 0<varianceWidth b 0 0 by rwa [width_zero hb])))))
  let δ₀ := min δ (min δ' (1/4))/(K+1)
  have hδ₀ : 0<δ₀ := by unfold δ₀; positivity
  refine ⟨δ₀,hδ₀,K,hK,fun d a hd0 hdlt ha0 ha ↦ ?_⟩
  have hKd : K*d<min δ (min δ' (1/4)) := by
    have h := (lt_div_iff₀ (show 0<K+1 by positivity)).mp hdlt
    linarith
  have hA : a<δ := (ha.trans (mul_le_mul_of_nonneg_right hKH hd0)).trans_lt (hKd.trans_le (min_le_left _ _))
  have hT : K*d<δ := hKd.trans_le (min_le_left _ _)
  have hT' : K*d<1/4 := hKd.trans_le ((min_le_right _ _).trans (min_le_right _ _))
  have hbnd (t : ℝ) (ht : t∈Icc (0:ℝ) (K*d)) :
      0<C t ∧ 0<disc b a t ∧ 0<varianceWidth b a t := by
    have hh : dist (a,t) (0:ℝ×ℝ)<δ' := by
      rw [dist_zero_right,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,abs_of_nonneg ha0,abs_of_nonneg ht.1]
      have hhK : K*d<δ' := hKd.trans_le ((min_le_right _ _).trans (min_le_left _ _))
      exact max_lt ((ha.trans (mul_le_mul_of_nonneg_right hKH hd0)).trans_lt hhK) (ht.2.trans_lt hhK)
    exact hball hh
  have h0 := huniform a 0 (by rwa [abs_of_nonneg ha0]) (by simpa using hδ)
  rw [abs_zero,max_eq_left (abs_nonneg a),abs_of_nonneg ha0] at h0
  have h0' : join2 b (a,0)≤d := by
    rw [abs_le] at h0
    have he := (min_le_left ((1-α*H₀)/(2*H₀)) (1/(2*K)))
    change ε≤_ at he
    have hh := (le_div_iff₀ (show 0<2*H₀ by positivity [H₀_pos])).mp he
    have h1 := mul_le_mul_of_nonneg_left ha (show 0≤α+ε by positivity)
    have h2 := mul_le_mul_of_nonneg_right (show (α+ε)*H₀≤1 by nlinarith) hd0
    dsimp [α,β] at *
    ring_nf at h0 h1 h2 ⊢
    linarith [h0.2]
  have hK0 : 0≤K*d := mul_nonneg hK.le hd0
  have htop := huniform a (K*d) (by rwa [abs_of_nonneg ha0]) (by rwa [abs_of_nonneg hK0])
  rw [abs_of_nonneg ha0,abs_of_nonneg hK0,max_eq_right (ha.trans (mul_le_mul_of_nonneg_right hKH hd0)),abs_le] at htop
  have htop' : d≤join2 b (a,K*d) := by
    have he : ε≤1/(2*K) := min_le_right _ _
    have hh := (le_div_iff₀ (show 0<2*K by positivity)).mp he
    have h1 := mul_le_mul_of_nonneg_right (show ε*K≤1/2 by linarith) hd0
    have h2 := mul_le_mul_of_nonneg_right hKb.le hd0
    have h3 := mul_nonneg hα.le ha0
    dsimp [α,β] at *
    ring_nf at htop h1 h2 h3 ⊢
    linarith [htop.1]
  have hhcont : ContinuousOn halfOrdExt (Icc (0:ℝ) (K*d)) := by
    apply ContinuousOn.congr (f:=fun t ↦ halfOrdExt t) (g:=halfOrdExt)
    · apply continuousOn_of_forall_continuousAt
      intro t ht
      unfold halfOrdExt
      have hs : 0<1-t := by linarith [ht.2]
      have harg : -1<t/(1-t) := by rw [lt_div_iff₀ hs]; linarith
      have htr := (Binet.tRatioExt_hasDeriv harg).continuousAt
      fun_prop (disch := positivity)
    · exact fun _ _ ↦ rfl
  have hcc : ContinuousOn C (Icc (0:ℝ) (K*d)) := by
    unfold C
    exact (continuousOn_const.div (by fun_prop) (fun t ht ↦ by linarith [ht.2])).sub (hhcont.pow 2)
  have hlc : ContinuousOn L (Icc (0:ℝ) (K*d)) := by
    unfold L
    exact (continuousOn_const.div (by fun_prop) (fun t ht ↦ by linarith [ht.2])).neg.add ((hhcont.pow 2).const_mul 2)
  have hrc : ContinuousOn (varianceWidth b a) (Icc (0:ℝ) (K*d)) := by
    unfold varianceWidth
    exact ((hlc.neg.mul_const a).add (continuous_sqrt.comp_continuousOn
      (((hlc.pow 2).mul_const (a^2)).add ((hcc.const_mul 4).mul (continuousOn_const.sub (hcc.mul_const (a^2))))))).div
      (hcc.const_mul 2) (fun t ht ↦ mul_ne_zero two_ne_zero (hbnd t ht).1.ne')
  have hj : ContinuousOn (fun t ↦ join2 b (a,t)) (Icc (0:ℝ) (K*d)) := by
    unfold join2
    exact continuousOn_const.sub (hhcont.mul (hrc.sub continuousOn_const))
  obtain ⟨t,ht,htEq⟩ := intermediate_value_Icc hK0 hj ⟨h0',htop'⟩
  obtain ⟨hC,hD,hR⟩ := hbnd t ht
  refine ⟨t,ht,varianceWidth b a t,hR,⟨ha0,hR.le,add_pos_of_nonneg_of_pos ha0 hR,ht.1,(ht.2.trans (hT'.le.trans (by norm_num)))⟩,?_,?_⟩
  · change d+halfOrdExt t*(varianceWidth b a t-a)=b*H₀
    change join2 b (a,t)=d at htEq
    unfold join2 at htEq
    linarith
  · exact varianceWidth_exact hC hD.le d

#print axioms exact_pair_trial
#print axioms join2_uniform
end Asymptotics.HalfStudentHeldFeasible
end
