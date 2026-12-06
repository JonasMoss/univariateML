module

public import Asymptotics.Families.BinomialAllFreeCells
public import Asymptotics.Families.BinomialPoissonAtoms
public import Asymptotics.Families.GrowingSizeCone
import all Asymptotics.Face.NBinomUnconditional
import all UnivariateML.Family.BinomialSize
public import Asymptotics.Special.Binet
import Mathlib.Tactic
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped unitInterval NNReal ENNReal

namespace Asymptotics.BinomialPoissonRecovery
noncomputable section

def triple (μ : Measure ℕ) : ℝ × ℝ × ℝ :=
  (μ.real {0},μ.real {1},μ.real {2})

def recover (x : ℝ × ℝ × ℝ) : ℝ × ℝ :=
  let t := 1-2*x.1*x.2.2/x.2.1^2
  let r := x.2.1/x.1
  (r/(1+t*r),t)

/-- Three masses recover both the mean and inverse size, without a
bounded-size restriction. -/
theorem recover_binomial {N : ℕ} (hN : 0<N) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    recover (triple (binomial N p)) = ((N:ℝ)*(p:ℝ),(N:ℝ)⁻¹) := by
  let q := triple (binomial N p)
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  have hq0 : q.1=(1-(p:ℝ))^N := by simp [q,triple,binomial_real_singleton]
  have hq1 : q.2.1=(N:ℝ)*(p:ℝ)*(1-(p:ℝ))^(N-1) := by
    simp [q,triple,binomial_real_singleton]
  have hp0 : 0<(p:ℝ) := hp.1
  have hp1 : 0<1-(p:ℝ) := sub_pos.mpr hp.2
  have h0 : 0<q.1 := by rw [hq0]; positivity
  have h1 : 0<q.2.1 := by rw [hq1]; positivity
  have hr := BinomialCells.binomial_mass_relation N hN p
  change 2*(N:ℝ)*q.1*q.2.2=((N:ℝ)-1)*q.2.1^2 at hr
  have ht : 1-2*q.1*q.2.2/q.2.1^2=(N:ℝ)⁻¹ := by
    field_simp
    linear_combination -hr
  have hpow : (1-(p:ℝ))^N=(1-(p:ℝ))^(N-1)*(1-(p:ℝ)) := by
    conv_lhs => rw [show N=N-1+1 by omega,pow_succ]
  have hratio : q.2.1/q.1=(N:ℝ)*(p:ℝ)/(1-(p:ℝ)) := by
    rw [hq1,hq0,hpow]
    field_simp [hp1.ne', (pow_pos hp1 (N-1)).ne']
  change (q.2.1/q.1/(1+(1-2*q.1*q.2.2/q.2.1^2)*(q.2.1/q.1)),
    1-2*q.1*q.2.2/q.2.1^2)=_
  rw [ht,hratio]
  congr 1
  have hden : 1+(N:ℝ)⁻¹*((N:ℝ)*(p:ℝ)/(1-(p:ℝ)))≠0 := by positivity
  field_simp
  ring

theorem recover_poisson (r : ℝ≥0) (hr : 0<r) :
    recover (triple (poissonMeasure r)) = ((r:ℝ),0) := by
  have hr' : 0<(r:ℝ) := hr
  unfold recover triple
  simp only [poissonMeasure_real_singleton]
  norm_num
  field_simp [exp_ne_zero,hr'.ne'] <;> norm_num <;> ring

theorem continuousAt_recover_poisson (r : ℝ≥0) (hr : 0<r) :
    ContinuousAt recover (triple (poissonMeasure r)) := by
  have h0 : 0<(triple (poissonMeasure r)).1 := by
    simp [triple,poissonMeasure_real_singleton,exp_pos]
  have h1 : 0<(triple (poissonMeasure r)).2.1 := by
    have hr' : 0<(r:ℝ) := hr
    simp [triple,poissonMeasure_real_singleton,hr',exp_pos]
  have hden : 1+(1-2*(triple (poissonMeasure r)).1*(triple (poissonMeasure r)).2.2/
      (triple (poissonMeasure r)).2.1^2)*((triple (poissonMeasure r)).2.1/
      (triple (poissonMeasure r)).1) ≠ 0 := by
    have h := congrArg Prod.snd (recover_poisson r hr)
    change 1-2*(triple (poissonMeasure r)).1*(triple (poissonMeasure r)).2.2/
      (triple (poissonMeasure r)).2.1^2=0 at h
    rw [h,zero_mul,add_zero]
    exact one_ne_zero
  unfold recover
  fun_prop (disch := first | exact h0.ne' | exact h1.ne' | positivity | exact hden)

theorem poisson_path_recovery {r : ℝ≥0} (hr : 0<r) {N : ℕ→ℕ} {p : ℕ→I}
    (hN : ∀ᶠ n in atTop,0<N n) (hp : ∀ᶠ n in atTop,(p n:ℝ)∈Ioo 0 1)
    (hm : Tendsto (fun n ↦ triple (binomial (N n) (p n))) atTop
      (𝓝 (triple (poissonMeasure r)))) :
    Tendsto (fun n ↦ ((N n:ℝ)*(p n:ℝ),(N n:ℝ)⁻¹)) atTop (𝓝 ((r:ℝ),0)) := by
  have h := (continuousAt_recover_poisson r hr).tendsto.comp hm
  rw [recover_poisson r hr] at h
  apply h.congr'
  filter_upwards [hN,hp] with n hn hpn
  exact recover_binomial hn (p n) hpn

/-- The full closed mean/inverse-size domain; endpoints of the success
probability are retained. -/
def domain : Set (ℝ×ℝ) := {z | 0≤z.1 ∧ (z.2=0 ∨
  ∃ N : ℕ, 0<N ∧ z.2=(N:ℝ)⁻¹ ∧ z.1≤N)}

def size (z : ℝ×ℝ) : ℕ := ⌊z.2⁻¹⌋₊

def prob (z : ℝ×ℝ) : I :=
  ⟨max 0 (min 1 (z.1*z.2)), le_max_left _ _,max_le (by norm_num) (min_le_left _ _)⟩

def fitLaw (z : ℝ×ℝ) : Measure ℕ :=
  if z.2=0 then poissonMeasure z.1.toNNReal else binomial (size z) (prob z)

instance (z : ℝ×ℝ) : IsProbabilityMeasure (fitLaw z) := by
  unfold fitLaw
  split <;> infer_instance

def mass (k : ℕ) (z : ℝ×ℝ) : ℝ := (fitLaw z).real {k}

theorem covers {N : ℕ} (hN : 0<N) (p : I) :
    ((N:ℝ)*(p:ℝ),(N:ℝ)⁻¹) ∈ domain ∧
    fitLaw ((N:ℝ)*(p:ℝ),(N:ℝ)⁻¹)=binomial N p := by
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  refine ⟨⟨mul_nonneg hN0.le p.property.1,Or.inr ⟨N,hN,rfl,?_⟩⟩,?_⟩
  · nlinarith [mul_le_mul_of_nonneg_left p.property.2 hN0.le]
  · unfold fitLaw size
    simp only
    rw [ite_eq_right (inv_ne_zero hN0.ne'),inv_inv,Nat.floor_natCast]
    congr 1
    apply Subtype.ext
    change max 0 (min 1 ((N:ℝ)*(p:ℝ)*(N:ℝ)⁻¹))=(p:ℝ)
    rw [show (N:ℝ)*(p:ℝ)*(N:ℝ)⁻¹=(p:ℝ) by field_simp,
      min_eq_right p.property.2,max_eq_right p.property.1]

theorem fitLaw_face (r : ℝ≥0) : fitLaw (r,0)=poissonMeasure r := by
  simp [fitLaw]

theorem normalized (z : ℝ×ℝ) : HasSum (fun k ↦ mass k z) 1 := by
  have h := DiscreteCommon.hasSum_integral_mass (fun k ↦ mass k z)
    (ν:=fitLaw z) (fun _ ↦ rfl) (f:=fun _ ↦ (1:ℝ)) (integrable_const 1)
  simpa using h

theorem recover_eq {z : ℝ×ℝ} (hz : z∈domain)
    (h0 : 0<mass 0 z) (h1 : 0<mass 1 z) :
    recover (triple (fitLaw z))=z := by
  rcases hz.2 with he | ⟨N,hN,hN',hm⟩
  · have heq : z=((z.1.toNNReal:ℝ),0) := Prod.ext (Real.coe_toNNReal _ hz.1).symm he
    have hpos : 0<z.1.toNNReal := by
      by_contra! hh
      have hzero : z.1.toNNReal=0 := le_antisymm hh bot_le
      rw [mass,heq,fitLaw_face,hzero,poissonMeasure_real_singleton] at h1
      norm_num at h1
    rw [heq,fitLaw_face,recover_poisson _ hpos]
  · have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
    have hq : (prob z:ℝ)=z.1*z.2 := by
      change max 0 (min 1 (z.1*z.2)) = z.1*z.2
      rw [max_eq_right (le_min (by norm_num) (mul_nonneg hz.1 (by rw [hN']; positivity))),
        min_eq_right]
      rw [hN']
      exact (mul_inv_le_iff₀ hN0).mpr (by simpa using hm)
    have heq : z=((N:ℝ)*(prob z:ℝ),(N:ℝ)⁻¹) := by
      apply Prod.ext
      · rw [hq,hN']
        field_simp
      · exact hN'
    have hl : fitLaw z=binomial N (prob z) := by
      unfold fitLaw size
      rw [ite_eq_right (hN' ▸ inv_ne_zero hN0.ne'),hN',inv_inv,Nat.floor_natCast]
    have hp : (prob z:ℝ)∈Ioo 0 1 := by
      refine ⟨?_,?_⟩
      · by_contra! hh
        have he : (prob z:ℝ)=0 := le_antisymm hh (prob z).property.1
        rw [mass,hl,binomial_real_singleton,he] at h1
        norm_num at h1
      · by_contra! hh
        have he : (prob z:ℝ)=1 := le_antisymm (prob z).property.2 hh
        rw [mass,hl,binomial_real_singleton,he] at h0
        simp [zero_pow hN.ne'] at h0
    rw [hl,recover_binomial hN _ hp]
    exact heq.symm

theorem truth_positive (r : ℝ≥0) (hr : 0<r) (k : ℕ) :
    0<mass k (r,0) := by
  rw [mass,fitLaw_face,poissonMeasure_real_singleton]
  have h : 0<(r:ℝ) := hr
  positivity

theorem truth_integrable (r : ℝ≥0) (hr : 0<r) :
    Integrable (fun k ↦ log (mass k (r,0))) (poissonMeasure r) := by
  have h : 0<(r:ℝ) := hr
  have hi := Face.NBinom.truth_log_integrable h
  rw [show Real.toNNReal (r:ℝ)=r by simp] at hi
  refine hi.congr (ae_of_all _ fun k ↦ ?_)
  change Face.NBinom.logDensity k (Face.NBinom.truth (r:ℝ)) = log (mass k (r,0))
  rw [mass,fitLaw_face,poissonMeasure_real_singleton]
  rw [Face.NBinom.truth_log_eq]
  rw [log_div (by positivity) (by positivity),log_mul (by positivity) (by positivity),
    log_exp, log_pow]
  ring

theorem mass_separation (r : ℝ≥0) (hr : 0<r) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ z∈domain, ε≤dist z ((r:ℝ),0) →
      ∃ j∈Finset.range 3,δ≤|mass j z-mass j (r,0)| := by
  obtain ⟨d,hd,hnear⟩ := Metric.continuousAt_iff.mp (continuousAt_recover_poisson r hr) ε hε
  let δ := min d (min (mass 0 (r,0)/2) (mass 1 (r,0)/2))
  have hδ : 0<δ := lt_min hd (lt_min (half_pos (truth_positive r hr 0)) (half_pos (truth_positive r hr 1)))
  refine ⟨δ,hδ,?_⟩
  intro z hz hdist
  by_contra! hn
  have h0 := hn 0 (by simp)
  have h1 := hn 1 (by simp)
  have h2 := hn 2 (by simp)
  have hpos0 : 0<mass 0 z := by
    have hh : δ≤mass 0 (r,0)/2 := (min_le_right _ _).trans (min_le_left _ _)
    linarith [(abs_lt.mp h0).1,truth_positive r hr 0]
  have hpos1 : 0<mass 1 z := by
    have hh : δ≤mass 1 (r,0)/2 := (min_le_right _ _).trans (min_le_right _ _)
    linarith [(abs_lt.mp h1).1,truth_positive r hr 1]
  have hh : dist (triple (fitLaw z)) (triple (poissonMeasure r))<d := by
    rw [← fitLaw_face r]
    simp only [triple,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨h0.trans_le (min_le_left _ _),h1.trans_le (min_le_left _ _),h2.trans_le (min_le_left _ _)⟩
  have h := hnear hh
  rw [recover_eq hz hpos0 hpos1,recover_poisson r hr] at h
  exact hdist.not_gt h

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : DiscreteGrowingSizeFace.ProductMaximizes s mass domain m) :
    Consistent P m.estimate (r,0) :=
  DiscreteGrowingSizeFace.product_consistent_of_mass_recovery
    (show ((r:ℝ),0)∈domain from ⟨r.property,Or.inl rfl⟩)
    (truth_positive r hr) (fun k ↦ by rw [mass,fitLaw_face])
    (truth_integrable r hr) (fun z _ ↦ ⟨fun _ ↦ measureReal_nonneg,normalized z⟩)
    (Finset.range 3) (fun _ he ↦ mass_separation r hr he) s m hm

/-- Smooth extension at a fixed count, valid on every supported integer-size
cell. It is not used as a total real-valued log likelihood at zero masses. -/
def extLog (k : ℕ) (m t : ℝ) : ℝ :=
  (k:ℝ)*log m-log (k.factorial:ℝ)+
    (∑ j∈Finset.range k,log (1-(j:ℝ)*t))-
    (1-(k:ℝ)*t)*m*Binet.logQuot (-m*t)

theorem extLog_face (k : ℕ) (m : ℝ) :
    extLog k m 0=(k:ℝ)*log m-log (k.factorial:ℝ)-m := by
  simp [extLog,Binet.logQuot_zero]

theorem extLog_finite {N k : ℕ} (hN : 0<N) (hk : k≤N) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    extLog k ((N:ℝ)*(p:ℝ)) (N:ℝ)⁻¹=log ((binomial N p).real {k}) := by
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  have hp0 : 0<(p:ℝ) := hp.1
  have hp1 : 0<1-(p:ℝ) := sub_pos.mpr hp.2
  have hC : 0<(N.choose k:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hk)
  rw [binomial_real_singleton,log_mul (mul_pos hC (pow_pos hp0 _)).ne' (pow_pos hp1 _).ne',
    log_mul hC.ne' (pow_pos hp0 _).ne',log_pow,log_pow,
    UnivariateML.BinomialSize.log_choose_scaled hN hk]
  unfold extLog
  rw [log_mul hN0.ne' hp0.ne',
    show -((N:ℝ)*(p:ℝ))*(N:ℝ)⁻¹=-(p:ℝ) by field_simp,
    Binet.logQuot_formula (neg_ne_zero.mpr hp0.ne'),
    Nat.cast_sub hk]
  rw [show 1+ -(p:ℝ)=1-(p:ℝ) by ring]
  field_simp
  ring

private theorem sum_cast_range (k : ℕ) :
    (∑ j∈Finset.range k,(j:ℝ))=(k:ℝ)*((k:ℝ)-1)/2 := by
  induction k with
  | zero => simp
  | succ k ih =>
    rw [Finset.sum_range_succ,ih,Nat.cast_succ]
    ring

theorem transverse_derivative (k : ℕ) (m : ℝ) :
    HasDerivAt (extLog k m) (-(((k:ℝ)-m)^2-k)/2) 0 := by
  have hj (j : ℕ) : HasDerivAt (fun t : ℝ ↦ log (1-(j:ℝ)*t)) (-(j:ℝ)) 0 := by
    simpa using (((hasDerivAt_id (0:ℝ)).const_mul (j:ℝ)).const_sub 1).log
      (by norm_num : 1-(j:ℝ)*0≠0)
  have hs := HasDerivAt.fun_sum (u:=Finset.range k) (fun j _ ↦ hj j)
  have hq : HasDerivAt (fun t : ℝ ↦ Binet.logQuot (-m*t)) (m/2) 0 := by
    have h0 : HasDerivAt Binet.logQuot (-1/2) (-m*id (0:ℝ)) := by simpa using Binet.logQuot_first
    have h := h0.comp 0 ((hasDerivAt_id (0:ℝ)).const_mul (-m))
    convert h using 1
    · funext t; simp [Function.comp_def,neg_mul]
    · ring
  have hM := (((hasDerivAt_id (0:ℝ)).const_mul (k:ℝ)).const_sub 1).mul_const m
  have h := (hs.const_add ((k:ℝ)*log m-log (k.factorial:ℝ))).sub (hM.mul hq)
  convert h using 1
  · rfl
  · simp only [id_eq,zero_mul,mul_zero,sub_zero,Binet.logQuot_zero,one_mul,Finset.sum_neg_distrib]
    rw [sum_cast_range]
    ring

end
end Asymptotics.BinomialPoissonRecovery
end
