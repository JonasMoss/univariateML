module

public import Asymptotics.Families.ParetoClanMixed
public import Asymptotics.Inference.Wilks

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal NNReal InnerProductSpace Matrix
namespace Asymptotics.ParetoClanMixedUniform
open ParetoClanMixed ParetoClanEdgeScore
local notation "V" => GB2.Parameter

/-- Uniform change of the regular score on a multiplicatively cleared
endpoint window. The bound uses the first inverse moment, not the
(infinite) second inverse moment. -/
theorem score_shift_majorant {S : Set V} (hS : IsCompact S) (hSD : S⊆GB2.domain)
    {B : ℝ} (hB : 1≤B) :
    ∃ C≥0, ∃ N : ℕ, ∀ i q, q∈S → ∀ d u : ℝ, 0<d →
      d/B≤d+u → d+u≤B*d →
      |GB2.score (log (d+u)) q i-GB2.score (log d) q i| ≤
        C*(TrGamma.growthProfile 0 (log d))^N*d⁻¹*|u| := by
  obtain ⟨C,hC,N,hC'⟩ := ParetoClanJoint.obsScore_growth hS hSD
  have hBp : 0<B := zero_lt_one.trans_le hB
  have hlog : 0≤log B := log_nonneg hB
  let K := C*(1+log B)^N*B
  refine ⟨K,by dsimp [K]; positivity,N,?_⟩
  intro i q hq d u hd hlu huu
  have hdlo : d/B≤d := div_le_self hd.le hB
  have hdhi : d≤B*d := le_mul_of_one_le_left hd.le hB
  let f (x : ℝ) := GB2.score (log x) q i
  let A := Icc (d/B) (B*d)
  have hD (x : ℝ) (hx : x∈A) : HasDerivAt f (ParetoClanJoint.obsScore (log x) q i*x⁻¹) x :=
    (ParetoClanJoint.obsScore_coord_deriv (hSD hq) (log x) i).comp x
      (Real.hasDerivAt_log ((div_pos hd hBp).trans_le hx.1).ne')
  have hbound (x : ℝ) (hx : x∈A) :
      ‖deriv f x‖≤K*(TrGamma.growthProfile 0 (log d))^N*d⁻¹ := by
    have hxpos : 0<x := (div_pos hd hBp).trans_le hx.1
    have hlow := log_le_log (div_pos hd hBp) hx.1
    have hhigh := log_le_log hxpos hx.2
    rw [log_div hd.ne' hBp.ne'] at hlow
    rw [log_mul hBp.ne' hd.ne'] at hhigh
    have hab : |log x|≤|log d|+log B := abs_le.mpr
      ⟨by linarith [neg_abs_le (log d)],by linarith [le_abs_self (log d)]⟩
    have hprof : TrGamma.growthProfile 0 (log x) ≤
        (1+log B)*TrGamma.growthProfile 0 (log d) := by
      simp only [TrGamma.growthProfile,zero_mul,exp_zero]
      nlinarith [mul_nonneg hlog (abs_nonneg (log d))]
    have hpow := pow_le_pow_left₀ (show 0≤TrGamma.growthProfile 0 (log x) from
      zero_le_one.trans (TrGamma.growthProfile_one_le _ _)) hprof N
    have hinv : x⁻¹≤B*d⁻¹ := by
      have hh := inv_anti₀ (div_pos hd hBp) hx.1
      rwa [inv_div,div_eq_mul_inv] at hh
    rw [(hD x hx).deriv,Real.norm_eq_abs,abs_mul,abs_of_pos (inv_pos.mpr hxpos)]
    calc
      _ ≤ C*(TrGamma.growthProfile 0 (log x))^N*(B*d⁻¹) :=
        mul_le_mul (hC' i (log x) q hq) hinv (inv_nonneg.mpr hxpos.le) (mul_nonneg hC (pow_nonneg (zero_le_one.trans (TrGamma.growthProfile_one_le _ _)) _))
      _ ≤ C*((1+log B)*TrGamma.growthProfile 0 (log d))^N*(B*d⁻¹) :=
        mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hpow hC) (by positivity)
      _ = _ := by rw [mul_pow]; dsimp [K]; ring
  have H := Convex.norm_image_sub_le_of_norm_deriv_le
    (fun x hx ↦ (hD x hx).differentiableAt) hbound (convex_Icc _ _)
    (show d∈A from ⟨hdlo,hdhi⟩) (show d+u∈A from ⟨hlu,huu⟩)
  simpa [f,Real.norm_eq_abs] using H

theorem inverse_growth_integrable {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1)
    (N : ℕ) : Integrable (fun d ↦ (TrGamma.growthProfile 0 (log d))^N*d⁻¹) (distanceLaw p) := by
  have hα : ∃ t : ℝ, 1<t ∧ t<p 0*p 1 := exists_between ha
  obtain ⟨t,ht,ht'⟩ := hα
  have hi := ParetoClanThreshold.exp_integrable hp (t:= -t) (by linarith)
    (by have H := mul_pos hp.1 hp.2.2.1; linarith)
  have hm : Measurable (fun d : ℝ ↦ (TrGamma.growthProfile 0 (log d))^N*d⁻¹) := by
    unfold TrGamma.growthProfile
    fun_prop
  rw [distanceLaw_map,integrable_map_measure hm.aestronglyMeasurable measurable_exp.aemeasurable]
  obtain ⟨m,hm'⟩ := exists_nat_gt (t/(t-1))
  have hPow : 1≤(m:ℝ) := by
    have hdiv : 1<t/(t-1) := (lt_div_iff₀ (by linarith)).mpr (by linarith)
    linarith
  have hpoly := GB2.growthProfile_pow_integrable hp (N*m)
  apply (hi.add hpoly).mono' (hm.comp measurable_exp).aestronglyMeasurable
  filter_upwards [] with y
  change ‖(TrGamma.growthProfile 0 (log (exp y)))^N*(exp y)⁻¹‖≤
    exp (-t*y)+(TrGamma.growthProfile 0 y)^(N*m)
  rw [log_exp,← exp_neg,Real.norm_of_nonneg (mul_nonneg
    (pow_nonneg (zero_le_one.trans (TrGamma.growthProfile_one_le _ _)) _) (exp_pos _).le),mul_comm]
  let a := exp (-y)
  let b := (TrGamma.growthProfile 0 y)^N
  have ha' : 0<a := exp_pos _
  have hb : 1≤b := one_le_pow₀ (TrGamma.growthProfile_one_le _ _)
  have ht0 : 0<t-1 := by linarith
  have he : exp (-t*y)=a^t := by dsimp [a]; rw [← Real.exp_mul]; congr 1; ring
  rw [he,pow_mul]
  change a*b≤a^t+b^m
  by_cases hab : b≤a^(t-1)
  · have hh := mul_le_mul_of_nonneg_left hab ha'.le
    have heq : a*a^(t-1)=a^t := by
      calc
        a*a^(t-1) = a^(1:ℝ)*a^(t-1) := by rw [Real.rpow_one]
        _ = a^t := by rw [← Real.rpow_add ha',show 1+(t-1)=t by ring]
    rw [heq] at hh
    exact hh.trans (le_add_of_nonneg_right (pow_nonneg (zero_le_one.trans hb) _))
  · have hab' : a^(t-1)≤b := le_of_not_ge hab
    have hle := Real.rpow_le_rpow (Real.rpow_nonneg ha'.le _) hab' (inv_nonneg.mpr ht0.le)
    rw [← Real.rpow_mul ha'.le,mul_inv_cancel₀ ht0.ne',Real.rpow_one] at hle
    have hmul := mul_le_mul_of_nonneg_right hle (zero_le_one.trans hb)
    have hh : b^(t-1)⁻¹*b=b^((t-1)⁻¹+1) := by
      rw [← Real.rpow_add_one (zero_lt_one.trans_le hb).ne']
    rw [hh] at hmul
    have hx : (t-1)⁻¹+1≤(m:ℝ) := by
      have hEq : (t-1)⁻¹+1=t/(t-1) := by field_simp; ring
      rw [hEq]
      exact hm'.le
    have hbpow := Real.rpow_le_rpow_of_exponent_le hb hx
    rw [Real.rpow_natCast] at hbpow
    exact hmul.trans (hbpow.trans (le_add_of_nonneg_left (Real.rpow_nonneg ha'.le _)))


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniformly on every fixed scaled window with multiplicatively
comparable gaps, all regular score increments due to endpoint
movement are o_P(sqrt n). -/
theorem uniform_regular_score_shift {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1)
    (s : IIDSample P (distanceLaw p)) {S : Set V} (hS : IsCompact S) (hSD : S⊆GB2.domain)
    {B M : ℝ} (hB : 1≤B) (hM : 0≤M)
    (r : ℕ → ℝ) (hr : ∀ n,0≤r n)
    (hsmall : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)/r n) atTop (𝓝 0)) (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | ∃ (q : V) (u : ℝ) (i : Fin 4),
      q∈S ∧ |u|≤M/r n ∧ (∀ j : Fin n,0<s.obs j w ∧
        s.obs j w/B≤s.obs j w+u ∧ s.obs j w+u≤B*s.obs j w) ∧
      ε≤|(sqrt (n:ℝ))⁻¹*(∑ j : Fin n,
        (GB2.score (log (s.obs j w+u)) q i-GB2.score (log (s.obs j w)) q i))|}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  obtain ⟨C,hC,N,H⟩ := score_shift_majorant hS hSD hB
  let W (d : ℝ) := (TrGamma.growthProfile 0 (log d))^N*d⁻¹
  have hW : Integrable W (distanceLaw p) := inverse_growth_integrable hp ha N
  have hWm : Measurable W := by unfold W TrGamma.growthProfile; fun_prop
  let G (n : ℕ) (d : ℝ) := (C*M/(r n*sqrt (n:ℝ)))*W d
  have hG (n : ℕ) : Measurable (G n) := hWm.const_mul _
  have hGi (n : ℕ) : Integrable (G n) (distanceLaw p) := hW.const_mul _
  have hGn (n : ℕ) : ∀ᵐ d ∂distanceLaw p,0≤G n d := by
    have hE := ParetoClanFractionalScore.edge_law hp
    filter_upwards [hE.distance_pos] with d hd
    have hw : 0≤W d := mul_nonneg
      (pow_nonneg (zero_le_one.trans (TrGamma.growthProfile_one_le _ _)) _) (inv_nonneg.mpr hd.le)
    exact mul_nonneg (div_nonneg (mul_nonneg hC hM) (mul_nonneg (hr n) (sqrt_nonneg _))) hw
  have hmean : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,G n d ∂distanceLaw p)) atTop (𝓝 0) := by
    have hh := hsmall.const_mul (C*M*(∫ d,W d ∂distanceLaw p))
    rw [mul_zero] at hh
    apply hh.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hs := sqrt_pos.mpr hn'
    unfold G
    rw [integral_const_mul]
    by_cases hrr : r n=0
    · simp [hrr]
    · field_simp [hs.ne',hrr]
      rw [sq_sqrt hn'.le]
  have hL := SupportEdgeTruncation.nonnegativeRows_negligible s hG hGi hGn hmean
  have hbad := (tendstoInMeasure_iff_measureReal_norm.mp hL ε hε)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbad
    (Eventually.of_forall fun _ ↦ measureReal_nonneg) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measureReal_mono (μ:=P)
  rintro w ⟨q,u,i,hq,hu,hclear,hbig⟩
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hsumm : |∑ j : Fin n, (GB2.score (log (s.obs j w+u)) q i-
      GB2.score (log (s.obs j w)) q i)|≤
      ∑ j : Fin n,C*W (s.obs j w)*|u| := by
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    apply Finset.sum_le_sum
    intro j _
    simpa only [W, mul_assoc] using H i q hq _ u (hclear j).1 (hclear j).2.1 (hclear j).2.2
  have hnorm : |(sqrt (n:ℝ))⁻¹*(∑ j : Fin n,
      (GB2.score (log (s.obs j w+u)) q i-GB2.score (log (s.obs j w)) q i))|≤
      ∑ j : Fin n,G n (s.obs j w) := by
    rw [abs_mul,abs_of_pos (inv_pos.mpr hs)]
    calc
      _ ≤ (sqrt (n:ℝ))⁻¹*∑ j : Fin n,C*W (s.obs j w)*|u| :=
        mul_le_mul_of_nonneg_left hsumm (inv_nonneg.mpr hs.le)
      _ ≤ (sqrt (n:ℝ))⁻¹*∑ j : Fin n,C*W (s.obs j w)*(M/r n) := by
        apply mul_le_mul_of_nonneg_left _ (inv_nonneg.mpr hs.le)
        apply Finset.sum_le_sum
        intro j _
        exact mul_le_mul_of_nonneg_left hu (mul_nonneg hC (mul_nonneg
          (pow_nonneg (zero_le_one.trans (TrGamma.growthProfile_one_le _ _)) _)
          (inv_nonneg.mpr (hclear j).1.le)))
      _ = _ := by
        rw [Finset.mul_sum]
        apply Finset.sum_congr rfl
        intro j _
        unfold G
        ring
  change ε≤‖(∑ j ∈ Finset.range n,G n (s.obs j w))-0‖
  rw [sub_zero,← Fin.sum_univ_eq_sum_range]
  exact (hbig.trans hnorm).trans (le_abs_self _)


/-- Cross term of the physical log likelihood. The Jacobian cancels:
this is exactly the error incurred by adding the endpoint-only and
the regular-only log contrasts. -/
@[expose] noncomputable def mixedContrast {n : ℕ} (d : Fin n → ℝ) (p q : V) (u : ℝ) : ℝ :=
  ∑ j, (GB2.logDensity (log (d j+u)) q-GB2.logDensity (log (d j+u)) p -
    (GB2.logDensity (log (d j)) q-GB2.logDensity (log (d j)) p))

theorem mixedContrast_bound {n : ℕ} (d : Fin n → ℝ) (p q : V) (u : ℝ)
    {S : Set V} (hSD : S⊆GB2.domain) (hseg : ∀ t∈Icc (0:ℝ) 1,p+t•(q-p)∈S)
    {C : ℝ} (hC : 0≤C)
    (H : ∀ v∈S, ∀ i : Fin 4, |∑ j, (GB2.score (log (d j+u)) v i-
      GB2.score (log (d j)) v i)|≤C) :
    |mixedContrast d p q u|≤4*C*‖q-p‖ := by
  let F (t : ℝ) := mixedContrast d p (p+t•(q-p)) u
  let w := q-p
  let g (v : V) := ∑ j, (GB2.score (log (d j+u)) v-GB2.score (log (d j)) v)
  let G (t : ℝ) := ⟪g (p+t•w),w⟫
  have hD (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt F (G t) t := by
    have hv := hSD (hseg t ht)
    have hline : HasDerivAt (fun t : ℝ ↦ p+t•w) w t :=
      by simpa using ((hasDerivAt_id t).smul_const w).const_add p
    have he (y : ℝ) : HasDerivAt (fun t : ℝ ↦ GB2.logDensity y (p+t•w))
        ⟪GB2.score y (p+t•w),w⟫ t :=
      by simpa [Function.comp_def] using (GB2.hasFDerivAt_logDensity hv y).comp_hasDerivAt t hline
    have hh := HasDerivAt.fun_sum (u:=Finset.univ) (fun j (_ : j∈Finset.univ) ↦
      (((he (log (d j+u))).sub_const (GB2.logDensity (log (d j+u)) p)).sub ((he (log (d j))).sub_const (GB2.logDensity (log (d j)) p))))
    convert hh using 1
    · funext t
      rfl
    · unfold G g
      rw [sum_inner]
      simp only [inner_sub_left]
  have hb (t : ℝ) (ht : t∈Ico (0:ℝ) 1) : ‖G t‖≤4*C*‖w‖ := by
    unfold G
    rw [Real.norm_eq_abs]
    have he : ⟪g (p+t•w),w⟫=∑ i : Fin 4,(g (p+t•w) i)*w i := by
      simp [PiLp.inner_apply,Real.inner_apply,mul_comm]
    rw [he]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    calc
      _ ≤ ∑ i : Fin 4,C*‖w‖ := by
        apply Finset.sum_le_sum
        intro i _
        rw [abs_mul]
        apply mul_le_mul
        · have hh := H (p+t•w) (hseg t (Ico_subset_Icc_self ht)) i
          have hsum : g (p+t•w) i = ∑ j, (GB2.score (log (d j+u)) (p+t•w) i-
              GB2.score (log (d j)) (p+t•w) i) := by
            change (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i) (g (p+t•w)) = _
            unfold g
            rw [map_sum]
            simp
          rwa [hsum]
        · simpa [Real.norm_eq_abs] using PiLp.norm_apply_le w i
        · positivity
        · exact hC
      _ = _ := by simp; ring
  have hh := norm_image_sub_le_of_norm_deriv_le_segment_01'
    (f:=F) (f':=G) (C:=4*C*‖w‖) (fun t ht ↦ (hD t ht).hasDerivWithinAt) hb
  have h0 : F 0=0 := by simp [F,mixedContrast]
  have h1 : F 1=mixedContrast d p q u := by simp [F]
  rw [h0,h1,sub_zero,Real.norm_eq_abs] at hh
  exact hh


theorem uniform_mixedContrast {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1)
    (s : IIDSample P (distanceLaw p)) {S : Set V} (hS : IsCompact S) (hSD : S⊆GB2.domain)
    {B M R : ℝ} (hB : 1≤B) (hM : 0≤M) (hR : 0<R)
    (r : ℕ → ℝ) (hr : ∀ n,0≤r n)
    (hsmall : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)/r n) atTop (𝓝 0)) (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P.real {w | ∃ (q : V) (u : ℝ),
      (∀ t∈Icc (0:ℝ) 1,p+t•(q-p)∈S) ∧ ‖q-p‖≤R/sqrt (n:ℝ) ∧ |u|≤M/r n ∧
      (∀ j : Fin n,0<s.obs j w ∧ s.obs j w/B≤s.obs j w+u ∧ s.obs j w+u≤B*s.obs j w) ∧
      ε≤|mixedContrast (fun j : Fin n ↦ s.obs j w) p q u|}) atTop (𝓝 0) := by
  let δ := ε/(8*R)
  have hδ : 0<δ := by dsimp [δ]; positivity
  have h := uniform_regular_score_shift hp ha s hS hSD hB hM r hr hsmall δ hδ
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ measureReal_nonneg) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measureReal_mono (μ:=P)
  rintro w ⟨q,u,hseg,hq,hu,hgap,herr⟩
  by_contra hbad
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hbound (v : V) (hv : v∈S) (i : Fin 4) :
      |∑ j : Fin n,(GB2.score (log (s.obs j w+u)) v i-GB2.score (log (s.obs j w)) v i)|≤
      δ*sqrt (n:ℝ) := by
    have hh := lt_of_not_ge (fun hge ↦ hbad ⟨v,u,i,hv,hu,hgap,hge⟩)
    rw [abs_mul,abs_of_pos (inv_pos.mpr hs),inv_mul_eq_div,div_lt_iff₀ hs] at hh
    exact hh.le
  have H := mixedContrast_bound (fun j : Fin n ↦ s.obs j w) p q u hSD hseg
    (mul_nonneg hδ.le hs.le) hbound
  have H' := H.trans (mul_le_mul_of_nonneg_left hq (by positivity : 0≤4*(δ*sqrt (n:ℝ))))
  have he : 4*(δ*sqrt (n:ℝ))*(R/sqrt (n:ℝ))=ε/2 := by
    dsimp [δ]
    field_simp [hs.ne',hR.ne']
    <;> ring
  rw [he] at H'
  linarith

end Asymptotics.ParetoClanMixedUniform
