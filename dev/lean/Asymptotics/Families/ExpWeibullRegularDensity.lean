module

public import Asymptotics.Families.ExpWeibullScoreRank
public import Asymptotics.Families.ExpWeibullLocalEnvelope
public import Asymptotics.Families.ExpWeibullReference

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ExpWeibull

local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem vectorDomain_open : IsOpen vectorDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)))

theorem continuous_score (p : V) : Continuous (fun y ↦ score y p) := by
  unfold score zDir A B z R logcdfZ
  fun_prop (disch := first | intro y; exact (cdfZ_pos _).ne' | intro y; exact (R_den_pos _).ne')

private theorem rankOne_continuous {X : Type*} [TopologicalSpace X]
    {f g : X → V} (hf : Continuous f) (hg : Continuous g) :
    Continuous (fun x ↦ InnerProductSpace.rankOne ℝ (f x) (g x)) :=
  ((InnerProductSpace.rankOne ℝ).continuous.comp hf).clm_apply hg

private theorem rankOne_continuousAt {X : Type*} [TopologicalSpace X] {x : X}
    {f g : X → V} (hf : ContinuousAt f x) (hg : ContinuousAt g x) :
    ContinuousAt (fun t ↦ InnerProductSpace.rankOne ℝ (f t) (g t)) x :=
  ((InnerProductSpace.rankOne ℝ).continuous.continuousAt.comp hf).clm_apply hg

theorem continuous_hessian (p : V) : Continuous (fun y ↦ hessian y p) := by
  have hz : Continuous (fun y ↦ z y p) := by unfold z; fun_prop
  have hd : Continuous (fun y ↦ zDir y p) := by unfold zDir; fun_prop
  have h (y : ℝ) : 1+exp (z y p)≠0 := by positivity
  have ha : Continuous (fun y ↦ A (p 2) (z y p)) := by unfold A R; fun_prop (disch := intro y; exact (R_den_pos _).ne')
  have haa : Continuous (fun y ↦ AA (p 2) (z y p)) := by unfold AA R; fun_prop (disch := intro y; exact (R_den_pos _).ne')
  have hab : Continuous (fun y ↦ AB (p 2) (z y p)) := by unfold AB R; fun_prop (disch := intro y; exact (R_den_pos _).ne')
  have hbb : Continuous (fun y ↦ BB (p 2) (z y p)) := by unfold BB; fun_prop (disch := intro y; exact (R_den_pos _).ne')
  unfold hessian
  exact (((continuous_const.add (haa.smul (rankOne_continuous hd hd))).add
    (hab.smul ((rankOne_continuous hd continuous_const).add (rankOne_continuous continuous_const hd)))).add
    (hbb.smul continuous_const)).add (ha.smul continuous_const)

theorem continuousOn_hessian (y : ℝ) : ContinuousOn (hessian y) vectorDomain := by
  intro p hp
  apply ContinuousAt.continuousWithinAt
  have h0 := hp.1.ne'
  have h1 := hp.2.1.ne'
  have h2 := hp.2.2.ne'
  have hz : ContinuousAt (z y) p := (z_deriv y hp).continuousAt
  have hd : ContinuousAt (zDir y) p := (zDir_deriv y hp).continuousAt
  have h : 1+exp (z y p)≠0 := by positivity
  have ha : ContinuousAt (fun q ↦ A (q 2) (z y q)) p := (A_deriv y hp).continuousAt
  have haa : ContinuousAt (fun q ↦ AA (q 2) (z y q)) p := by unfold AA R; fun_prop (disch := first | assumption | exact (R_den_pos _).ne')
  have hab : ContinuousAt (fun q ↦ AB (q 2) (z y q)) p := by unfold AB R; fun_prop (disch := first | assumption | exact (R_den_pos _).ne')
  have hbb : ContinuousAt (fun q ↦ BB (q 2) (z y q)) p := by unfold BB; fun_prop (disch := assumption)
  have hzH : ContinuousAt zHess p := by unfold zHess; fun_prop (disch := first | assumption | positivity | exact pow_ne_zero _ h1)
  have hbase : ContinuousAt (fun q : V ↦ -(q 0)⁻¹^2 • InnerProductSpace.rankOne ℝ (e 0) (e 0) -
      (q 2)⁻¹^2 • InnerProductSpace.rankOne ℝ (e 2) (e 2)) p := by fun_prop (disch := assumption)
  unfold hessian
  exact (((hbase.add (haa.smul (rankOne_continuousAt hd hd))).add
    (hab.smul ((rankOne_continuousAt hd continuousAt_const).add (rankOne_continuousAt continuousAt_const hd)))).add
    (hbb.smul continuousAt_const)).add (ha.smul hzH)

theorem regularDensity : LocalDensity.RegularDensity vectorDomain L score hessian := by
  refine ⟨vectorDomain_open,?_,fun p ↦ logChartDensity_continuous _,
    continuous_score,continuous_hessian,continuousOn_hessian,fun p hp y ↦ L_deriv y hp,
    fun p hp y ↦ score_deriv y hp,fun p hp v ↦ score_independent hp v,?_⟩
  · intro p hp
    exact logChartLaw_probability hp.1 hp.2.2
  · intro p hp
    obtain ⟨a,b,ρ,ha,hb,hρ,hbox⟩ := ball_box hp
    obtain ⟨r,hr,C,hC,hRatio⟩ := box_ratio_bound ha hb
    obtain ⟨D,hD,hBound⟩ := box_score_hessian_bound ha hb
    let B := fun y ↦ 40*(D*tailMoment D 1 y)^7
    have hBi (q : V) (hq : q∈vectorDomain) : Integrable B (LocalDensity.law L q) := by
      have H := (tailMoment_integrable hq (7*D) 7).const_mul (40*D^7)
      convert H using 1
      funext y
      unfold B tailMoment
      rw [pow_one,mul_pow,mul_pow,← exp_nat_mul]
      norm_num
      rw [show (7:ℝ)*(D*max y 0)=7*D*max y 0 by ring]
      ring
    have hB2i (q : V) (hq : q∈vectorDomain) :
        Integrable (fun y ↦ B y^2) (LocalDensity.law L q) := by
      have H := (tailMoment_integrable hq (14*D) 14).const_mul (40^2*D^14)
      convert H using 1
      funext y
      unfold B tailMoment
      rw [pow_one,mul_pow,← pow_mul,mul_pow,mul_pow,← exp_nat_mul]
      norm_num
      rw [show (14:ℝ)*(D*max y 0)=14*D*max y 0 by ring]
      ring
    exact ⟨ρ,hρ,hbox.trans (box_domain ha),r,hr,C,hC,B,hBi p hp,hB2i p hp,hBi r hr,hB2i r hr,
      fun y w hw ↦ ⟨hRatio y w (hbox hw),(hBound w (hbox hw) y).1,(hBound w (hbox hw) y).2⟩⟩

@[expose] noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  LocalDensity.information L score p

noncomputable def localLikelihood {p : V} (hp : p∈vectorDomain) :
    LocalLikelihood (ν:=LocalDensity.law L p) (LocalDensity.interior regularDensity p hp)
      L score hessian := LocalDensity.localLikelihood regularDensity hp

theorem scoreMoments {p : V} (hp : p∈vectorDomain) :
    ScoreMoments (LocalDensity.law L p) (fun y ↦ score y p) (information p) :=
  LocalDensity.scoreMoments regularDensity hp

theorem mean_hessian {p : V} (hp : p∈vectorDomain) :
    (∫ y,hessian y p ∂LocalDensity.law L p) = -Matrix.toEuclideanCLM (𝕜:=ℝ) (information p) :=
  LocalDensity.mean_hessian regularDensity hp

end Asymptotics.ExpWeibull
end
