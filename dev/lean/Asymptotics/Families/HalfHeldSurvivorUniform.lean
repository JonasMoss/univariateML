module
public import Asymptotics.Families.HalfHeldCrossingRate
public import Asymptotics.Families.HalfNormalPoissonUnique
public import Asymptotics.Families.HalfPoissonFiniteLaw
public import Asymptotics.Families.HalfStudentNormalBulk
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfHeldSurvivorUniform
open HalfHeldGlobalConfine SgedHalfFaceExperiment
open SgedRegular (halfMoment secondMoment)
open SgedHalfHeldChart (gap total leftWidth rightWidth)
theorem survivor_quotient_lower {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    ∃ δ>0, δ≤1 ∧ ∃ C>0, ∀ᵐ x ∂halfLaw v b, ∀ w∈Ioo (0:ℝ) δ,
      -(C + C*(x/b)^v) ≤ survivor v b x w/w := by
  let T := total v (σ v b)
  let J := SgedHalfHeldChart.join (μ v b) v (σ v b)
  let R := rightWidth v (σ v b)
  have he := chart_zero hv hb
  have hJ0 : J 0=0 := congrArg (fun q : SgedKernel.Parameter ↦ q.2.1) he
  have hR0 : R 0=b := congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.2) he
  have hT0 : T 0=b := total_zero' hv hb
  have hJ := join_derivative hv hb
  have hR := right_derivative hv hb
  have hT := SgedHalfHeldChart.total_derivative (v:=v) (σ:=σ v b) hv
  have hj : Tendsto (fun w ↦ J w/w) (𝓝[>] (0:ℝ)) (𝓝 (jPrime v b)) := by
    simpa [J,hJ0,smul_eq_mul,div_eq_mul_inv,mul_comm] using hJ.tendsto_slope_zero_right
  have hn : Tendsto (fun w ↦ (log b-log (T w))/w) (𝓝[>] (0:ℝ))
      (𝓝 (- (-(T 0)*(secondMoment v-4*gap v)/(2*gap v))/T 0)) := by
    have hd := (hT.log (by change T 0≠0; rw [hT0]; exact hb.ne')).const_sub (log b)
    simpa [T,hT0,smul_eq_mul,div_eq_mul_inv,mul_comm] using hd.tendsto_slope_zero_right
  have hp : HasDerivAt (fun w ↦ (b/R w)^v)
      (v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2)) 0 := by
    have hd := (hasDerivAt_const (0:ℝ) b).div hR (by change R 0≠0; rw [hR0]; exact hb.ne')
    have hd' : HasDerivAt (fun w ↦ b/R w) (-b*rPrime v b/(R 0)^2) 0 := by
      convert hd using 1 <;> ring
    exact (hasDerivAt_rpow_const (p:=v) (Or.inl (by rw [hR0]; exact (div_pos hb hb).ne'))).comp 0 hd'
  have hk : Tendsto (fun w ↦ (1-(b/R w)^v)/w) (𝓝[>] (0:ℝ))
      (𝓝 (-(v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2)))) := by
    simpa [hR0,hb.ne',smul_eq_mul,div_eq_mul_inv,mul_comm] using (hp.const_sub 1).tendsto_slope_zero_right
  have hpc : Tendsto (fun w ↦ (b/R w)^v) (𝓝[>] (0:ℝ)) (𝓝 1) := by
    have hh : ContinuousWithinAt (fun w ↦ (b/R w)^v) (Ioi (0:ℝ)) 0 := hp.continuousAt.continuousWithinAt
    simpa [ContinuousWithinAt,hR0,hb.ne'] using hh
  let N := |-( -(T 0)*(secondMoment v-4*gap v)/(2*gap v))/T 0|+1
  let K := |-(v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2))|+1
  let D := jPrime v b+1
  have hjp : 0<jPrime v b := mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)
  have hnear : ∀ᶠ w in 𝓝[>] (0:ℝ), 0<J w/w ∧ J w/w<D ∧
      -N<(log b-log (T w))/w ∧ -K<(1-(b/R w)^v)/w ∧ (b/R w)^v<2 := by
    filter_upwards [hj.eventually (Ioo_mem_nhds hjp (show jPrime v b<D by dsimp [D]; linarith)),
      hn.eventually (Ioi_mem_nhds (show -N< -(-(T 0)*(secondMoment v-4*gap v)/(2*gap v))/T 0 by
        dsimp [N]; linarith [neg_abs_le (-( -(T 0)*(secondMoment v-4*gap v)/(2*gap v))/T 0)])),
      hk.eventually (Ioi_mem_nhds (show -K< -(v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2)) by
        dsimp [K]; linarith [neg_abs_le (-(v*(b/R 0)^(v-1)*(-b*rPrime v b/(R 0)^2)))])),
      hpc.eventually (Iio_mem_nhds (by norm_num : (1:ℝ)<2))] with w hw hn hk hp
    exact ⟨hw.1,hw.2,hn,hk,hp⟩
  obtain ⟨ε,hε,hε'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  let δ := min ε 1
  let C := N+K+2*D/b*max v 1
  have hN : 0<N := by dsimp [N]; positivity
  have hK : 0<K := by dsimp [K]; positivity
  have hD : 0<D := by dsimp [D]; positivity
  have hmax : 0≤max v 1 := le_trans zero_le_one (le_max_right _ _)
  have hterm : 0≤2*D/b*max v 1 := by positivity
  have hC : 0<C := by dsimp [C]; linarith
  refine ⟨δ,lt_min hε zero_lt_one,min_le_right _ _,C,hC,?_⟩
  filter_upwards [half_support (v:=v) (b:=b)] with x hx w hw
  have hw' : w∈Ioo (0:ℝ) 1 := ⟨hw.1,hw.2.trans_le (min_le_right _ _)⟩
  have hr : 0<R w := (chart_mem hv hb hw').2.2
  have hn := hε' ⟨hw.1,hw.2.trans_le (min_le_left _ _)⟩
  have hj0 : 0≤J w := (div_pos_iff.mp hn.1).elim (fun h ↦ h.1.le) (fun h ↦ by linarith [hw.1,h.2])
  have hTsum : T w=leftWidth v (σ v b) w+R w := by dsimp [T,R,leftWidth,rightWidth]; ring
  have hbulk := bulkGain_bound hv hb hj0 hx (n:=1) (by norm_num)
  simp only [bulkGain,Nat.cast_one,div_one,one_mul] at hbulk
  let Δ := (x/b)^v-(max (x-J w) 0/b)^v
  have hΔ : 0≤Δ/w := div_nonneg hbulk.1 hw.1.le
  have hΔ' : Δ/w≤D/b*max v 1*(x/b)^(v-1) := by
    calc
      _ ≤ (J w/b*max v 1*(x/b)^(v-1))/w := div_le_div_of_nonneg_right hbulk.2 hw.1.le
      _ = (J w/w)/b*max v 1*(x/b)^(v-1) := by ring
      _ ≤ _ := by gcongr; exact hn.2.1.le
  have hcoef : 0≤(b/R w)^v := rpow_nonneg (div_nonneg hb.le hr.le) _
  have hex : survivor v b x w/w=(log b-log (T w))/w+
      ((1-(b/R w)^v)/w)*(x/b)^v+(b/R w)^v*(Δ/w) := by
    unfold survivor HalfFaceHeldGeometry.survivorContrast
    change (log b-log (leftWidth v (σ v b) w+R w)+(x/b)^v-(max (x-J w) 0/R w)^v)/w=_
    rw [← hTsum,show max (x-J w) 0/R w=(b/R w)*(max (x-J w) 0/b) by field_simp [hb.ne',hr.ne']<;> ring,
      mul_rpow (div_nonneg hb.le hr.le) (div_nonneg (le_max_right _ _) hb.le)]
    unfold Δ
    ring
  rw [hex]
  have hpow : 0≤(x/b)^v := rpow_nonneg (div_nonneg hx.le hb.le) _
  have h1 := mul_le_mul_of_nonneg_right hn.2.2.2.1.le hpow
  have h2 := mul_nonneg hcoef hΔ
  have h3 := mul_le_mul_of_nonneg_right (show K≤C by dsimp [C]; linarith) hpow
  have h4 : N≤C := by dsimp [C]; linarith
  linarith only [hn.2.2.1.le,h1,h2,h3,h4]


theorem survivor_lower {v b : ℝ} (hv : 0<v) (hb : 0<b) {M : ℝ}
    (hM : -(jPrime v b*peak v b-1)<M) :
    ∃ δ>0, δ≤1 ∧ ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g (halfLaw v b) ∧
      (∀ᵐ x ∂halfLaw v b,∀ w∈Ioo (0:ℝ) δ,-(survivor v b x w/w)≤g x) ∧
      (∫ x,g x ∂halfLaw v b)<M := by
  let _ := half_probability hv hb
  obtain ⟨δ,hδ,hδ1,C,hC,hbound⟩ := survivor_quotient_lower hv hb
  let upper (x : ℝ) := C+C*(x/b)^v
  have hi : Integrable upper (halfLaw v b) :=
    ((integrable_const C).add ((HalfFaceGedBulk.power_integrable hv hb (k:=v) (by linarith)).const_mul C))
  have hm (w : ℝ) : Measurable (fun x ↦ -(survivor v b x w/w)) := by unfold survivor HalfFaceHeldGeometry.survivorContrast; fun_prop
  have hc (x : ℝ) : ContinuousOn (fun w ↦ -(survivor v b x w/w)) (Ioo (0:ℝ) δ) := by
    have hsub : Ioo (0:ℝ) δ⊆Ioo 0 1 := fun w hw ↦ ⟨hw.1,hw.2.trans_le hδ1⟩
    have hc := (chart_cont (v:=v) (b:=b) hv).mono (hsub.trans Ioo_subset_Icc_self)
    have hW := hc.snd.snd.fst.add hc.snd.snd.snd
    have hR : ContinuousOn (fun w ↦ (max (x-(chart v b w).2.1) 0/(chart v b w).2.2.2)^v) (Ioo (0:ℝ) δ) :=
      ((continuous_max.comp_continuousOn (((continuousOn_const (c:=x)).sub hc.snd.fst).prodMk (continuousOn_const (c:=(0:ℝ))))).div hc.snd.snd.snd
      (fun w hw ↦ (chart_mem hv hb (hsub hw)).2.2.ne')).rpow_const (fun _ _ ↦ Or.inr hv.le)
    apply ContinuousOn.neg
    exact (((continuousOn_const.sub (hW.log (fun w hw ↦ (SgedSubunit.width_pos (chart_mem hv hb (hsub hw))).ne'))).add continuousOn_const).sub hR).div continuousOn_id
      (fun w hw ↦ hw.1.ne')
  have hf : Measurable (fun x ↦ -survivorTangent v b x) := by unfold survivorTangent bulkLimit HalfFaceGedBulk.score; fun_prop
  obtain ⟨V,g,hV,h0,hgm,hgi,hgb,hgg⟩ := exists_integrable_neighborhood_envelope
    (z:=(0:ℝ)) (domain:=Ioo (0:ℝ) δ) (embed:=id)
    (L:=fun x w ↦ -(survivor v b x w/w)) (floor:=fun x ↦ -survivorTangent v b x) (upper:=upper)
    (fun w _ ↦ hm w) hc hf (survivorTangent_integrable hv hb).neg hi (hbound.mono fun x hx w hw ↦ by have h := hx w hw; dsimp [upper]; linarith) (by
      filter_upwards [half_support (v:=v) (b:=b)] with x hx ε hε
      have hnear := (survivor_quotient_tendsto hv hb hx).neg.eventually (Iio_mem_nhds (lt_add_of_pos_right _ hε))
      obtain ⟨W,hW,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hnear
      exact ⟨W,hW,fun t ht ↦ (hsub ⟨ht.2,ht.1.1⟩).le⟩)
    (by rw [integral_neg,survivorTangent_mean hv hb]; exact hM)
  obtain ⟨e,he,hsub⟩ := Metric.mem_nhds_iff.mp (hV.mem_nhds h0)
  refine ⟨min e δ,lt_min he hδ,(min_le_right _ _).trans hδ1,g,hgm,hgi,?_,hgg⟩
  filter_upwards [hgb] with x hx w hw
  apply hx w
  refine ⟨⟨hw.1,hw.2.trans_le (min_le_right _ _)⟩,hsub ?_⟩
  simpa [Metric.mem_ball,Real.dist_eq,abs_of_pos hw.1] using hw.2.trans_le (min_le_left e δ)

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform survivor linearization on every fixed local width window.
The integrable lower envelope is essential when the limit drift is
positive, in contrast to the one-sided localization argument. -/
theorem survivor_window {v b R ε : ℝ} (hv : 0<v) (hb : 0<b) (hR : 0<R) (he : 0<ε)
    (s : IIDSample P (halfLaw v b)) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ w∈Icc (0:ℝ) 1,(n:ℝ)*w≤R ∧
      ε < |(∑ i∈Finset.range n,survivor v b (s.obs i ω) w)-
        (jPrime v b*peak v b-1)*((n:ℝ)*w)|}) atTop (𝓝 0) := by
  let _ := half_probability hv hb
  let c := jPrime v b*peak v b-1
  let e := ε/(2*R)
  have he' : 0<e := by unfold e; positivity
  obtain ⟨δ,hδ,hδ1,g,hgm,hgi,hgb,hgg⟩ := survivor_upper hv hb (M:=c+e) (by change c<c+e; linarith)
  obtain ⟨δ',hδ',hδ'1,f,hfm,hfi,hfb,hff⟩ := survivor_lower hv hb (M:= -c+e) (by change -c< -c+e; linarith)
  have hG := HalfStudentNormalBulk.empirical_near s hgm hgi (e:=e) he'
  have hF := HalfStudentNormalBulk.empirical_near s hfm hfi (e:=e) he'
  have hobs : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω ∧
      (∀ w∈Ioo (0:ℝ) δ,survivor v b (s.obs i ω) w/w≤g (s.obs i ω)) ∧
      (∀ w∈Ioo (0:ℝ) δ',-(survivor v b (s.obs i ω) w/w)≤f (s.obs i ω)) := by
    apply ae_all_iff.mpr
    intro i
    have h := (half_support (v:=v) (b:=b)).and (hgb.and hfb)
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  let A (n : ℕ) := {ω | ¬|empiricalMean s g n ω-(∫ x,g x ∂halfLaw v b)|<e}
  let B (n : ℕ) := {ω | ¬|empiricalMean s f n ω-(∫ x,f x ∂halfLaw v b)|<e}
  let E := {ω | ¬∀ i,0<s.obs i ω ∧
      (∀ w∈Ioo (0:ℝ) δ,survivor v b (s.obs i ω) w/w≤g (s.obs i ω)) ∧
      (∀ w∈Ioo (0:ℝ) δ',-(survivor v b (s.obs i ω) w/w)≤f (s.obs i ω))}
  have hE : P E=0 := ae_iff.mp hobs
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using hG.add hF) (Eventually.of_forall fun _ ↦ bot_le)
  have hN : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hN.eventually (eventually_gt_atTop (R/min δ δ'))] with n hn hns
  have hsub : {ω | ∃ w∈Icc (0:ℝ) 1,(n:ℝ)*w≤R ∧
      ε < |(∑ i∈Finset.range n,survivor v b (s.obs i ω) w)-
        (jPrime v b*peak v b-1)*((n:ℝ)*w)|}⊆(A n∪B n)∪E := by
    intro ω hw
    by_contra! hbad
    simp only [mem_union,not_or,A,B,E,mem_setOf_eq,not_not] at hbad
    obtain ⟨w,hw',hwn,herr⟩ := hw
    by_cases h0 : w=0
    · subst w
      simp [survivor_zero hv hb (hbad.2 _).1.le] at herr
      exact not_lt_of_ge he.le herr
    have hw0 : 0<w := lt_of_le_of_ne hw'.1 (Ne.symm h0)
    have hwδ : w<min δ δ' := by
      by_contra! hh
      have hh' := mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg (α:=ℝ) n)
      have hh'' := (div_lt_iff₀ (lt_min hδ hδ')).mp hns
      nlinarith
    have hU := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ (hbad.2 i).2.1 w ⟨hw0,hwδ.trans_le (min_le_left _ _)⟩)
    have hL := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ (hbad.2 i).2.2 w ⟨hw0,hwδ.trans_le (min_le_right _ _)⟩)
    have hG' : empiricalMean s g n ω<c+2*e := by linarith [(abs_lt.mp hbad.1.1).2]
    have hF' : empiricalMean s f n ω< -c+2*e := by linarith [(abs_lt.mp hbad.1.2).2]
    have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hg : (∑ i∈Finset.range n,g (s.obs i ω))=(n:ℝ)*empiricalMean s g n ω := by
      unfold empiricalMean
      simp only [smul_eq_mul]
      field_simp [hn0.ne']
    have hf : (∑ i∈Finset.range n,f (s.obs i ω))=(n:ℝ)*empiricalMean s f n ω := by
      unfold empiricalMean
      simp only [smul_eq_mul]
      field_simp [hn0.ne']
    rw [← Finset.sum_div,hg] at hU
    rw [Finset.sum_neg_distrib,← Finset.sum_div,hf] at hL
    have hU' := (div_le_iff₀ hw0).mp hU
    have hL' : -(∑ i∈Finset.range n,survivor v b (s.obs i ω) w)≤(n:ℝ)*empiricalMean s f n ω*w := by
      rwa [← neg_div,div_le_iff₀ hw0] at hL
    have hu := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hG'.le hn0.le) hw0.le
    have hl := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hF'.le hn0.le) hw0.le
    have hq := mul_le_mul_of_nonneg_left hwn (show 0≤2*e by positivity)
    have heq : 2*e*R=ε := by unfold e; field_simp [hR.ne']
    rw [heq] at hq
    apply (not_lt_of_ge _ ) herr
    rw [abs_le]
    change -(ε)≤(∑ i∈Finset.range n,survivor v b (s.obs i ω) w)-c*((n:ℝ)*w) ∧ _
    constructor <;> nlinarith only [hU',hL',hu,hl,hq]
  calc
    _ ≤ P ((A n∪B n)∪E) := measure_mono hsub
    _ ≤ P (A n)+P (B n)+P E := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ = _ := by rw [hE,add_zero]
end Sample

#print axioms survivor_window
#print axioms survivor_lower
#print axioms survivor_quotient_lower
end Asymptotics.HalfHeldSurvivorUniform
end
