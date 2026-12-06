module

public import Asymptotics.Families.NIGScore
public import Asymptotics.Held.CoordinateGeneral
import all UnivariateML.Family.NIGCollapse
import all Asymptotics.Families.NIGScore
import Mathlib.Analysis.Calculus.FDeriv.CompCLM

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace
open UnivariateML.NIG2Escape UnivariateML.NIGExponent UnivariateML.NIGCollapse UnivariateML.NIGBessel

namespace Asymptotics.NIGDistinctEscape

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def logDensity (x : ℝ) (p : V) : ℝ := by
  classical
  exact if p∈regularDomain then reportedLog x p else 0

noncomputable def score (x : ℝ) (p : V) : V := by
  classical
  exact if p∈regularDomain then reportedScore x p else 0

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := by
  classical
  exact if p∈regularDomain then jointHessian (p,x) else 0

noncomputable def law (p : V) := LocalDensity.law logDensity p

theorem law_eq {p : V} (hp : p∈regularDomain) : law p=observationLaw (coords p) := by
  unfold law LocalDensity.law observationLaw
  congr 1
  funext x
  rw [logDensity,if_pos hp]
  change ENNReal.ofReal (exp (log (observationDensity (coords p) x)))=_
  rw [exp_log (observationDensity_pos hp x)]

theorem log_continuous_data (p : V) : Continuous (fun x ↦ logDensity x p) := by
  by_cases hp : p∈regularDomain
  · simpa only [logDensity,if_pos hp,jointLog,Function.comp_def,id_eq] using
      (jointLog_smooth.continuousOn.comp_continuous
        (continuous_const.prodMk continuous_id) (fun x ↦ (show (p,x)∈jointDomain from hp)))
  · simpa [logDensity,hp] using (continuous_const : Continuous (fun _ : ℝ ↦ (0:ℝ)))

theorem score_continuous_data (p : V) : Continuous (fun x ↦ score x p) := by
  by_cases hp : p∈regularDomain
  · have H := jointGradient_smooth.continuousOn.comp_continuous
        (continuous_const.prodMk continuous_id) (fun x ↦ (show (p,x)∈jointDomain from hp))
    exact H.congr (fun x ↦ by simpa only [score,if_pos hp,Function.comp_def,id_eq] using jointGradient_eq hp x)
  · simpa [score,hp] using (continuous_const : Continuous (fun _ : ℝ ↦ (0:V)))

theorem hessian_continuous_data (p : V) : Continuous (fun x ↦ hessian x p) := by
  by_cases hp : p∈regularDomain
  · simpa only [hessian,if_pos hp,Function.comp_def,id_eq] using
      (jointHessian_continuous.comp_continuous
        (continuous_const.prodMk continuous_id) (fun x ↦ (show (p,x)∈jointDomain from hp)))
  · simpa [hessian,hp] using (continuous_const : Continuous (fun _ : ℝ ↦ (0:V→L[ℝ] V)))

theorem hessian_continuous_param (x : ℝ) : ContinuousOn (hessian x) regularDomain := by
  have H := jointHessian_continuous.comp (s:=regularDomain) (continuous_id.prodMk continuous_const).continuousOn
    (fun p hp ↦ (show (p,x)∈jointDomain from hp))
  exact H.congr fun p hp ↦ by simp [hessian,hp]

theorem logDensity_deriv {p : V} (hp : p∈regularDomain) (x : ℝ) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p := by
  rw [score,if_pos hp]
  apply (reportedLog_deriv hp x).congr_of_eventuallyEq
  filter_upwards [regularDomain_open.mem_nhds hp] with q hq
  simp [logDensity,hq]

theorem score_deriv {p : V} (hp : p∈regularDomain) (x : ℝ) :
    HasFDerivAt (score x) (hessian x p) p := by
  rw [hessian,if_pos hp]
  apply (reportedScore_deriv hp x).congr_of_eventuallyEq
  filter_upwards [regularDomain_open.mem_nhds hp] with q hq
  simp [score,hq]

theorem profile_pow_integrable {p : V} (hp : p∈regularDomain) (n : ℕ) :
    Integrable (fun x ↦ (profile x)^n) (law p) := by
  rw [law_eq hp]
  letI := observationLaw_probability hp
  have h := observation_abs_pow_integrable hp n
  apply ((integrable_const ((2:ℝ)^n)).add (h.const_mul ((2:ℝ)^n))).mono'
  · exact (show Measurable (fun x : ℝ ↦ (profile x)^n) from by unfold profile; fun_prop).aestronglyMeasurable
  · exact ae_of_all _ fun x ↦ by
      unfold profile
      rw [Real.norm_of_nonneg (by positivity)]
      by_cases hx : |x|≤1
      · have hh : (1+|x|)^n≤2^n := pow_le_pow_left₀ (by positivity) (by linarith) n
        exact hh.trans (le_add_of_nonneg_right (by positivity))
      · have hh : (1+|x|)^n≤(2*|x|)^n := pow_le_pow_left₀ (by positivity) (by linarith) n
        rw [mul_pow] at hh
        exact hh.trans (le_add_of_nonneg_left (by positivity))

noncomputable def tailRate (p : V) := p 0-|p 1|
noncomputable def heightBound (p : V) :=
  (p 2/(π*(p 2)^2)+√(p 0*(p 2)^2/(2*π*(p 2)^3)))*
    exp (p 2*G p+tailRate p*|p 3|)

theorem tailRate_pos {p : V} (hp : p∈regularDomain) : 0<tailRate p := sub_pos.mpr hp.2

theorem density_upper_exp {p : V} (hp : p∈regularDomain) (x : ℝ) :
    observationDensity (coords p) x≤heightBound p*exp (-tailRate p*|x|) := by
  have ha := alpha_pos hp
  have hd := delta_pos hp
  have hc := tailRate_pos hp
  have hQ := Q_pos hp x
  have hbox := Q_bounds hp x
  let A := p 2/(π*(p 2)^2)+√(p 0*(p 2)^2/(2*π*(p 2)^3))
  have hA : 0<A := add_pos_of_pos_of_nonneg (by positivity) (sqrt_nonneg _)
  have hpref : prefactor (p 0) (p 2) (Q x p)≤A := by
    refine (prefactor_bounds ha hd hQ).2.2.trans (add_le_add ?_ (sqrt_le_sqrt ?_))
    · apply div_le_div_of_nonneg_left hd.le (by positivity)
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hd.le hbox.1 2) pi_pos.le
    · apply div_le_div_of_nonneg_left (by positivity) (by positivity)
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hd.le hbox.1 3) (by positivity)
  have hE : tailRate p*|Y x p|-p 2*G p≤exponent (p 0) (p 1) (p 2) (Y x p) := by
    unfold exponent tailRate
    have h1 := mul_le_mul_of_nonneg_left hbox.2.1 ha.le
    have h2 := le_abs_self (p 1*Y x p)
    rw [abs_mul] at h2
    change (p 0-|p 1|)*|Y x p|-p 2*G p≤p 0*Q x p-p 1*Y x p-p 2*G p
    linarith
  have hxy : |x|≤|Y x p|+|p 3| := by simpa [Y] using abs_add_le (x-p 3) (p 3)
  have he : exp (-exponent (p 0) (p 1) (p 2) (Y x p))≤
      exp (p 2*G p+tailRate p*|p 3|)*exp (-tailRate p*|x|) := by
    rw [← exp_add]
    apply exp_le_exp.mpr
    have h := mul_le_mul_of_nonneg_left hxy hc.le
    linarith
  change prefactor (p 0) (p 2) (Q x p)*exp (-exponent (p 0) (p 1) (p 2) (Y x p))≤_
  exact (mul_le_mul hpref he (exp_nonneg _) hA.le).trans_eq (by unfold heightBound; dsimp [A]; ring)

theorem heightBound_continuous : ContinuousOn heightBound regularDomain := by
  unfold heightBound
  have hc (i : Fin 4) : Continuous (fun p : V ↦ p i) := (pr i).continuous
  have hD : ContinuousOn (fun p : V ↦ p 2/(π*(p 2)^2)) regularDomain :=
    (hc 2).continuousOn.div (by fun_prop) (fun p hp ↦ by have := delta_pos hp; positivity)
  have hA : ContinuousOn (fun p : V ↦ √(p 0*(p 2)^2/(2*π*(p 2)^3))) regularDomain := by
    apply ContinuousOn.sqrt
    exact (by fun_prop : ContinuousOn (fun p : V ↦ p 0*(p 2)^2) regularDomain).div
      (by fun_prop) (fun p hp ↦ by have := delta_pos hp; positivity)
  have hG : Continuous G := by unfold G; fun_prop
  have hT : Continuous tailRate := by unfold tailRate; fun_prop
  exact (hD.add hA).mul ((continuous_exp.comp ((hc 2).mul hG |>.add (hT.mul (hc 3).abs))).continuousOn)

theorem uniform_density_exp {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S⊆regularDomain) :
    ∃ C c : ℝ, 0<C ∧ 0<c ∧ ∀ x p, p∈S →
      observationDensity (coords p) x≤C*exp (-c*|x|) := by
  have hc : Continuous tailRate := by unfold tailRate; fun_prop
  obtain ⟨p,hp,hmin⟩ := hS.exists_isMinOn hn hc.continuousOn
  obtain ⟨C,hC⟩ := hS.bddAbove_image (heightBound_continuous.mono hSD)
  refine ⟨max 1 C,tailRate p,lt_of_lt_of_le one_pos (le_max_left _ _),tailRate_pos (hSD hp),?_⟩
  intro x w hw
  refine (density_upper_exp (hSD hw) x).trans ?_
  have h := hmin hw
  exact mul_le_mul ((hC (mem_image_of_mem _ hw)).trans (le_max_right _ _))
    (exp_le_exp.mpr (by nlinarith only [mul_le_mul_of_nonneg_right h (abs_nonneg x)]))
    (exp_nonneg _) (zero_le_one.trans (le_max_left _ _))

noncomputable def reference (a : ℝ) : V := WithLp.toLp 2 ![a,0,1,0]

theorem reference_mem {a : ℝ} (ha : 0<a) : reference a∈regularDomain := by
  change 0<(1:ℝ) ∧ |(0:ℝ)|<a
  exact ⟨by norm_num,by simpa using ha⟩

theorem reference_lower {a : ℝ} (ha : 0<a) (x : ℝ) :
    exp (-a*|x|)/(π*(1+x^2))≤observationDensity (coords (reference a)) x := by
  let r := reference a
  have hr := reference_mem ha
  have hQ := Q_pos hr x
  have hB := Q_bounds hr x
  have hQ2 : (Q x r)^2=1+x^2 := by
    change (√((1:ℝ)^2+(x-0)^2))^2=_
    rw [sq_sqrt (by positivity)]
    ring
  have hQup : Q x r≤1+|x| := by
    simpa [Y,r,reference] using hB.2.2
  have hG : G r=a := by
    change √(a^2-(0:ℝ)^2)=a
    simp [sqrt_sq ha.le]
  have hpref : 1/(π*(Q x r)^2)≤prefactor a 1 (Q x r) := by
    unfold prefactor
    have hh := (scaled_small_bounds (show 0≤a*Q x r by positivity)).1
    simpa only [one_mul] using div_le_div_of_nonneg_right hh (by positivity : 0≤π*(Q x r)^2)
  have heq : Q x r=q 1 x := by simp [Q,Y,r,reference]
  have hE : exponent a 0 1 x≤a*|x| := by
    unfold exponent
    rw [← heq]
    change a*Q x r-0*x-1*G r≤_
    rw [hG]
    nlinarith [mul_le_mul_of_nonneg_left hQup ha.le]
  rw [← hQ2,div_eq_mul_inv,mul_comm]
  have he : observationDensity (coords r) x=prefactor a 1 (Q x r)*exp (-exponent a 0 1 x) := by
    rw [heq]
    change density a 0 1 (x-0)=_
    rw [sub_zero,density]
  rw [show observationDensity (coords (reference a)) x=observationDensity (coords r) x from rfl,he]
  rw [← one_div]
  exact mul_le_mul hpref (exp_le_exp.mpr (by linarith)) (exp_nonneg _) (by
    exact (by positivity : 0≤1/(π*(Q x r)^2)).trans hpref)

theorem ratio_bound {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S⊆regularDomain) :
    ∃ r∈regularDomain,∃ C>0,∀ x p, p∈S → LocalDensity.ratio logDensity r p x≤C := by
  obtain ⟨C,c,hC,hc,hbound⟩ := uniform_density_exp hS hn hSD
  let a := c/2
  have ha : 0<a := half_pos hc
  let r := reference a
  have hr := reference_mem ha
  refine ⟨r,hr,C*π*(1+2/a^2),by positivity,fun x p hp ↦ ?_⟩
  unfold LocalDensity.ratio
  rw [logDensity,if_pos (hSD hp),logDensity,if_pos hr]
  change exp (log (observationDensity (coords p) x)-log (observationDensity (coords r) x))≤_
  rw [exp_sub,exp_log (observationDensity_pos (hSD hp) x),exp_log (observationDensity_pos hr x)]
  have hl := reference_lower ha x
  have hL : 0<exp (-a*|x|)/(π*(1+x^2)) := by positivity
  have hU := hbound x p hp
  have hx : 0≤a*|x| := by positivity
  have hp2 := Real.pow_div_factorial_le_exp (a*|x|) hx 2
  norm_num at hp2
  have hx2 : x^2*exp (-a*|x|)≤2/a^2 := by
    rw [show -a*|x|= -(a*|x|) by ring,exp_neg]
    apply (mul_inv_le_iff₀ (exp_pos _)).mpr
    have h := mul_le_mul_of_nonneg_right hp2 (show 0≤2/a^2 by positivity)
    have he : (a*|x|)^2/2*(2/a^2)=x^2 := by
      rw [mul_pow,sq_abs]
      field_simp [ha.ne']
    rw [he] at h
    simpa [mul_comm] using h
  have hx0 : exp (-a*|x|)≤1 := exp_le_one_iff.mpr (by linarith)
  calc
    _ ≤ (C*exp (-c*|x|))/(exp (-a*|x|)/(π*(1+x^2))) :=
      (div_le_div_of_nonneg_right hU (observationDensity_pos hr x).le).trans
        (div_le_div_of_nonneg_left (by positivity) hL hl)
    _ = C*π*((1+x^2)*exp (-a*|x|)) := by
      rw [div_div_eq_mul_div]
      have he : -c*|x| = -a*|x|+(-a*|x|) := by dsimp [a]; ring
      rw [he,exp_add]
      field_simp [exp_ne_zero _]
    _ ≤ _ := by
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      rw [add_mul,one_mul]
      linarith

theorem regularDensity : LocalDensity.RegularDensity regularDomain logDensity score hessian := by
  refine ⟨regularDomain_open,fun p hp ↦ by rw [← show law p=LocalDensity.law logDensity p from rfl,law_eq hp]; exact observationLaw_probability hp,
    log_continuous_data,score_continuous_data,hessian_continuous_data,hessian_continuous_param,
    fun p hp x ↦ logDensity_deriv hp x,fun p hp x ↦ score_deriv hp x,?_,?_⟩
  · intro p hp v h
    apply reportedScore_independent hp v
    simpa only [score,if_pos hp] using h
  · intro p hp
    obtain ⟨ρ,hρ,hsub⟩ := Metric.isOpen_iff.mp regularDomain_open p hp
    let R := ρ/2
    have hR : 0<R := half_pos hρ
    let S := Metric.closedBall p R
    have hSD : S⊆regularDomain := (Metric.closedBall_subset_ball (half_lt_self hρ)).trans hsub
    have hn : S.Nonempty := ⟨p,Metric.mem_closedBall_self hR.le⟩
    obtain ⟨r,hr,C,hC,hRatio⟩ := ratio_bound (isCompact_closedBall p R) hn hSD
    obtain ⟨D,hD,N,hGrowth⟩ := score_hessian_growth (isCompact_closedBall p R) hn hSD
    let B := fun x ↦ D*(profile x)^N
    have hBi (q : V) (hq : q∈regularDomain) : Integrable B (law q) :=
      (profile_pow_integrable hq N).const_mul D
    have hB2i (q : V) (hq : q∈regularDomain) : Integrable (fun x ↦ B x^2) (law q) := by
      simpa [B,mul_pow,pow_mul] using (profile_pow_integrable hq (N*2)).const_mul (D^2)
    refine ⟨R,hR,hSD,r,hr,C,hC,B,hBi p hp,hB2i p hp,hBi r hr,hB2i r hr,fun x q hq ↦ ?_⟩
    exact ⟨hRatio x q hq,by simpa [score,hSD hq,B] using (hGrowth x q hq).1,
      by simpa [hessian,hSD hq,B] using (hGrowth x q hq).2⟩

noncomputable def information (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  LocalDensity.information logDensity score p

noncomputable def localLikelihood {p : V} (hp : p∈regularDomain) :
    LocalLikelihood (ν:=law p) (LocalDensity.interior regularDensity p hp) logDensity score hessian :=
  LocalDensity.localLikelihood regularDensity hp

theorem scoreMoments {p : V} (hp : p∈regularDomain) :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) :=
  LocalDensity.scoreMoments regularDensity hp

theorem mean_hessian {p : V} (hp : p∈regularDomain) :
    (∫ x,hessian x p ∂law p)= -op (information p) :=
  LocalDensity.mean_hessian regularDensity hp

theorem continuous_coords : Continuous coords :=
  (pr 0).continuous.prodMk ((pr 1).continuous.prodMk ((pr 2).continuous.prodMk (pr 3).continuous))

theorem continuous_report : Continuous report := by
  apply (PiLp.continuous_toLp (p:=2) (β:=fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact continuous_fst.comp continuous_snd
  · exact continuous_fst.comp (continuous_snd.comp continuous_snd)
  · exact continuous_snd.comp (continuous_snd.comp continuous_snd)

noncomputable def regularEmbed : V → TraceSpace := traceEmbed ∘ coords

theorem logDensity_continuousOn (x : ℝ) : ContinuousOn (logDensity x) regularDomain := by
  have hc := (log_continuousOn_param x).comp continuous_coords.continuousOn
    (fun p (hp : p∈regularDomain) ↦ hp)
  exact hc.congr fun p hp ↦ by simp [logDensity,hp,reportedLog,nigLog]

theorem regularBlockWald {p : V} (hp : p∈regularDomain) :
    BlockWaldCondition (law p) 4 regularEmbed regularDomain p logDensity := by
  have H := nig_blockWald hp
  rw [law_eq hp]
  refine ⟨fun q hq ↦ (log_continuous_data q).measurable,?_,?_⟩
  · simpa only [finLogLikelihood,logDensity,if_pos hp,reportedLog] using H.integrable_truth
  · intro z hz
    obtain ⟨U,g,hU,hzU,hgm,hgi,hb,hgap⟩ := H.separates z hz
    refine ⟨U,g,hU,hzU,hgm,hgi,?_,?_⟩
    · filter_upwards [hb] with x hx q hq
      have hh := hx (coords q) ⟨hq.1,hq.2⟩
      simpa only [finLogLikelihood,logDensity,if_pos hq.1,reportedLog] using hh
    · simpa only [finLogLikelihood,logDensity,if_pos hp,reportedLog] using hgap

theorem regularTrace_neighborhood {p : V} (hp : p∈regularDomain) (ε : ℝ) (he : 0<ε) :
    ∃ U : Set TraceSpace, IsOpen U ∧ regularEmbed p∈U ∧
      regularDomain ∩ regularEmbed ⁻¹' U⊆Metric.ball p ε := by
  have h := (Metric.continuousAt_iff.mp (continuous_report.continuousAt (x:=coords p))) ε he
  obtain ⟨η,hη,hmap⟩ := h
  obtain ⟨U,hU,hpU,hsub⟩ := truth_trace_neighborhood hp η hη
  refine ⟨U,hU,hpU,fun q hq ↦ ?_⟩
  have h := hmap (show dist (coords q) (coords p)<η from hsub ⟨hq.1,hq.2⟩)
  exact Metric.mem_ball.mpr (by simpa only [report_coords] using h)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent {p : V} (hp : p∈regularDomain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability s logDensity regularDomain m) :
    Consistent P m.estimate p :=
  (regularBlockWald hp).consistent (by decide) (fun ε he ↦ regularTrace_neighborhood hp ε he)
    hp logDensity_continuousOn s m hm

theorem excludes_away {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (ε : ℝ) (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) {q | q∈regularDomain ∧ ε≤dist q p} δ := by
  letI := regularDensity.normalized p hp
  obtain ⟨U,hU,hpU,hsub⟩ := regularTrace_neighborhood hp ε hε
  let A := Uᶜ
  have hA : IsCompact A := hU.isClosed_compl.isCompact
  have hne (z : A) : (z : TraceSpace) ≠ regularEmbed p := by
    intro h
    exact z.prop (h.symm ▸ hpU)
  have h (z : A) := (regularBlockWald hp).separates _ (hne z)
  choose V' g ho hz hm hi hb hg using h
  obtain ⟨F,hF⟩ := hA.elim_finite_subcover V' ho (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P:=P) F (fun i ↦ regularDomain ∩ regularEmbed ⁻¹' V' i)
    (fun i _ ↦ excludes_of_block_envelope_block_truth sample (by decide : 0<4)
      ((regularBlockWald hp).measurable p hp) (regularBlockWald hp).integrable_truth
      (hm i) (hi i) (hb i) (hg i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro q hq
  have hqA : regularEmbed q∈A := by
    intro h
    exact (not_lt_of_ge hq.2) (hsub ⟨hq.1,h⟩)
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hqA)
  obtain ⟨hif,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hif,hq.1,hiU⟩⟩

/-- Full all-free NIG theorem in the reported (alpha,beta,delta,mu) coordinates. -/
theorem mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity regularDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  letI := regularDensity.normalized p hp
  have hcons := consistent hp sample m hmax
  have h := scoreMoments hp
  exact ⟨hcons,((localLikelihood hp).efficient (sample:=sample) m h.posDef
    (mean_hessian hp) h.measurable_score h.square_integrable h.centered h.variance
    hcons hmax.tendsto_failure_isMaxOn).2⟩

/-- Every fixed-coordinate slice of the full fit domain inherits uniform
exclusion and the projected information theorem. -/
theorem held_mle_limit {k : ℕ} {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.point (Held.includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth e p)).domain m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  letI := regularDensity.normalized p hp
  apply Held.coordinate_mle_limit_confined (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) (K:=regularDomain) ?_ ?_ e m hm
  · refine ⟨1,one_pos,fun _ ↦ Set.univ,by simp,?_⟩
    intro n w hw q hq
    exact (hq.2 hq.1).elim
  · intro ε hε
    exact excludes_away hp sample ε hε

/-- Free alpha and delta, with beta and mu held. -/
def alphaDelta : Fin 2 ↪ Fin 4 :=
  ⟨![0,2],by decide⟩

/-- Free alpha, beta, delta, with mu held. -/
def alphaBetaDelta : Fin 3 ↪ Fin 4 :=
  ⟨![0,1,2],by decide⟩

theorem beta_mu_held_mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates alphaDelta) p
        (Held.freeTruth alphaDelta p) z))
      (Held.point (Held.includeCoordinates alphaDelta) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth alphaDelta p)).domain m) :
    Consistent P m.estimate (Held.freeTruth alphaDelta p) ∧
      Efficient P m.estimate (Held.freeTruth alphaDelta p)
        ((information p).submatrix alphaDelta alphaDelta) :=
  held_mle_limit hp sample alphaDelta m hm

theorem mu_held_mle_limit {p : V} (hp : p∈regularDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 3)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Held.chart (Held.includeCoordinates alphaBetaDelta) p
        (Held.freeTruth alphaBetaDelta p) z))
      (Held.point (Held.includeCoordinates alphaBetaDelta) (LocalDensity.interior regularDensity p hp)
        (Held.freeTruth alphaBetaDelta p)).domain m) :
    Consistent P m.estimate (Held.freeTruth alphaBetaDelta p) ∧
      Efficient P m.estimate (Held.freeTruth alphaBetaDelta p)
        ((information p).submatrix alphaBetaDelta alphaBetaDelta) :=
  held_mle_limit hp sample alphaBetaDelta m hm

end Asymptotics.NIGDistinctEscape
