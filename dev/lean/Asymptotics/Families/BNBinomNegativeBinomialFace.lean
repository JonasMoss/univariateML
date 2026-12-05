module

public import Asymptotics.Families.BNBinomOrdered
public import Asymptotics.Families.NbinomRegular
public import Asymptotics.Families.GammaRatioSeam
import all UnivariateML.Family.Base8bBNBinom
import all Asymptotics.Families.NbinomHeldProb
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Negative-binomial seam of the beta-negative-binomial family

Use (r,q,t) with q=beta/alpha, t=1/alpha. The ordered all-free chart
has r*t≤q; held r is not subject to this ordering.
-/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace Matrix

namespace Asymptotics.BNBinomNegativeBinomialFace

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "U" => EuclideanSpace ℝ (Fin 2)
open UnivariateML.Base8bBNBinom

def domain : Set V := {p | 0<p 0 ∧ 0<p 1 ∧ 0≤p 2}
def orderedDomain : Set V := domain∩{p | p 0*p 2≤p 1}
def truth (r q : ℝ) : V := !₂[r,q,0]
def nbParam (p : V) : U := !₂[p 0,(1+p 1)⁻¹]
def physical (p : V) : ℝ×ℝ×ℝ := (p 0,(p 2)⁻¹,p 1/p 2)

def mass (p : V) (k : ℕ) : ℝ :=
  if p 2=0 then NbinomRegular.mass (nbParam p) k
  else gammaMass k (p 0) (p 2)⁻¹ (p 1/p 2)

theorem truth_mem {r q : ℝ} (hr : 0<r) (hq : 0<q) : truth r q∈domain :=
  ⟨hr,hq,le_rfl⟩

theorem truth_ordered {r q : ℝ} (hr : 0<r) (hq : 0<q) : truth r q∈orderedDomain :=
  ⟨truth_mem hr hq,by change r*0≤q; linarith⟩

theorem nb_mem {p : V} (hp : p∈domain) : nbParam p∈NbinomRegular.domain := by
  have h : 1<1+p 1 := by linarith [hp.2.1]
  exact ⟨hp.1,inv_pos.mpr (zero_lt_one.trans h),inv_lt_one_of_one_lt₀ h⟩

theorem mass_pos {p : V} (hp : p∈domain) (k : ℕ) : 0<mass p k := by
  by_cases h : p 2=0
  · simp only [mass,h,if_pos]
    exact NbinomRegular.mass_pos _ _
  · rw [mass,if_neg h]
    have hr := hp.1
    have ha : 0<(p 2)⁻¹ := inv_pos.mpr (lt_of_le_of_ne hp.2.2 (Ne.symm h))
    have hb : 0<p 1/p 2 := div_pos hp.2.1 (lt_of_le_of_ne hp.2.2 (Ne.symm h))
    unfold gammaMass
    exact mul_pos (div_pos (mul_pos (Real.Gamma_pos_of_pos (by positivity)) (Real.Gamma_pos_of_pos (by positivity)))
      (mul_pos (Real.Gamma_pos_of_pos ha) (Real.Gamma_pos_of_pos (by positivity))))
      (Finset.prod_pos fun j _ ↦ by positivity)

theorem mass_normalized {p : V} (hp : p∈domain) : HasSum (mass p) 1 := by
  by_cases h : p 2=0
  · rw [show mass p=NbinomRegular.mass (nbParam p) from funext fun k ↦ by simp [mass,h]]
    exact NbinomRegular.mass_normalized (nb_mem hp)
  · rw [show mass p=fun k ↦ gammaMass k (p 0) (p 2)⁻¹ (p 1/p 2) from funext fun k ↦ by simp [mass,h]]
    exact UnivariateML.D8BNBinomMixture.count_mass_normalized hp.1
      (inv_pos.mpr (lt_of_le_of_ne hp.2.2 (Ne.symm h)))
      (div_pos hp.2.1 (lt_of_le_of_ne hp.2.2 (Ne.symm h)))

def logDensity (k : ℕ) (p : V) : ℝ := Real.log (mass p k)

theorem exp_logDensity {p : V} (hp : p∈domain) (k : ℕ) : Real.exp (logDensity k p)=mass p k :=
  Real.exp_log (mass_pos hp k)

theorem face_logDensity {p : V} (ht : p 2=0) (k : ℕ) :
    logDensity k p=NbinomRegular.logDensity k (nbParam p) := by
  simp [logDensity,mass,ht,NbinomRegular.mass]

def step (p : V) (k : ℕ) : ℝ :=
  (p 0+k)*(p 1+p 2*k)/(1+p 1+p 2*(p 0+k))

theorem step_eq {p : V} (hp : p∈domain) (k : ℕ) :
    ((k:ℝ)+1)*mass p (k+1)/mass p k=step p k := by
  by_cases h : p 2=0
  · simp only [mass,h,if_pos]
    have hnb := nb_mem hp
    have h0 : 0<1-(nbParam p) 1 := sub_pos.mpr hnb.2.2
    have he : NbinomRegular.logDensity (k+1) (nbParam p) -
        NbinomRegular.logDensity k (nbParam p) =
        Real.log (p 0+k)+Real.log (1-(nbParam p) 1)-Real.log ((k:ℝ)+1) := by
      unfold NbinomRegular.logDensity NbinomHeldProb.logMass
      rw [Finset.sum_range_succ,Nat.factorial_succ,Nat.cast_mul,Real.log_mul (by positivity) (by positivity)]
      push_cast
      change _ = Real.log (p 0+k)+Real.log (1-(nbParam p) 1)-Real.log ((k:ℝ)+1)
      rw [show (nbParam p) 0=p 0 from rfl,add_comm (p 0) (k:ℝ)]
      ring
    unfold NbinomRegular.mass
    rw [mul_div_assoc,← Real.exp_sub,he,Real.exp_sub,Real.exp_add,
      Real.exp_log (by linarith [hp.1,Nat.cast_nonneg (α:=ℝ) k]),Real.exp_log h0,Real.exp_log (by positivity)]
    unfold step
    rw [h]
    change ((k:ℝ)+1)*((p 0+k)*(1-(1+p 1)⁻¹)/((k:ℝ)+1))=_
    have hq : 0<1+p 1 := by linarith [hp.2.1]
    field_simp [hq.ne']
    ring
  · have ht : 0<p 2 := lt_of_le_of_ne hp.2.2 (Ne.symm h)
    have he : mass p (k+1)=mass p k*
        ((p 0+k)*(p 1/p 2+k)/(((p 2)⁻¹+p 0+p 1/p 2+k)*((k:ℝ)+1))) := by
      simp only [mass,if_neg h,gammaMass,Finset.prod_range_succ]
      ring
    rw [he]
    have hd : 0<1+p 1+p 2*(p 0+k) := by have := hp.1; have := hp.2.1; positivity
    have hden : 0<(p 2)⁻¹+p 0+p 1/p 2+k := by have := hp.1; have := hp.2.1; positivity
    unfold step
    field_simp [(mass_pos hp k).ne',ht.ne',hd.ne',hden.ne']
    <;> ring

/-- Compactification of the rational recurrence: the NB face is T=0. -/
def den (p : V) : ℝ := 1+p 1+p 2*p 0
def X (p : V) : ℝ := p 0*p 1/den p
def W (p : V) : ℝ := (p 1+p 2*p 0)/den p
def T (p : V) : ℝ := p 2/den p

theorem den_pos {p : V} (hp : p∈domain) : 0<den p := by
  unfold den
  linarith [hp.2.1,mul_nonneg hp.2.2 hp.1.le]

theorem W_pos {p : V} (hp : p∈domain) : 0<W p := by
  unfold W
  exact div_pos (add_pos_of_pos_of_nonneg hp.2.1 (mul_nonneg hp.2.2 hp.1.le)) (den_pos hp)

theorem W_lt_one {p : V} (hp : p∈domain) : W p<1 := by
  unfold W
  rw [div_lt_one (den_pos hp)]
  unfold den
  linarith

theorem step_compact {p : V} (hp : p∈domain) (k : ℕ) :
    step p k=(X p+W p*(k:ℝ)+T p*(k:ℝ)^2)/(1+T p*k) := by
  have hd := den_pos hp
  have hT : 0≤T p := div_nonneg hp.2.2 hd.le
  have hD : 0<1+p 1+p 2*(p 0+k) := by have := hp.1; have := hp.2.1; have := hp.2.2; positivity
  unfold step X W T
  have he : 1+p 1+p 2*(p 0+k)=den p+p 2*k := by unfold den; ring
  rw [he] at hD ⊢
  field_simp [hd.ne',hD.ne']
  ring

def stepVector (p : V) : ℝ×ℝ×ℝ := (step p 0,step p 1,step p 2)
def recoverT (s : ℝ×ℝ×ℝ) : ℝ := (s.2.2-2*s.2.1+s.1)/(2*(1+s.2.1-s.2.2))
def recoverW (s : ℝ×ℝ×ℝ) : ℝ := s.2.1-s.1+recoverT s*(s.2.1-1)

theorem step_denom_pos {p : V} (hp : p∈domain) : 0<1+step p 1-step p 2 := by
  have hd := den_pos hp
  have hT : 0≤T p := div_nonneg hp.2.2 hd.le
  have hX : 0<X p := div_pos (mul_pos hp.1 hp.2.1) hd
  have hw := W_lt_one hp
  rw [step_compact hp,step_compact hp]
  norm_num
  have h1 : 0<1+T p := by linarith
  have h2 : 0<1+T p*2 := by linarith
  have he : 1+(X p+W p+T p)/(1+T p)-(X p+W p*2+T p*4)/(1+T p*2)=
      (1-W p+T p*X p)/((1+T p)*(1+T p*2)) := by
    field_simp [h1.ne',h2.ne']
    ring
  have hpos := div_pos (add_pos_of_pos_of_nonneg (sub_pos.mpr hw) (mul_nonneg hT hX.le)) (mul_pos h1 h2)
  linarith

theorem step_zero {p : V} (hp : p∈domain) : step p 0=X p := by
  rw [step_compact hp]
  norm_num

theorem recoverT_eq {p : V} (hp : p∈domain) : recoverT (stepVector p)=T p := by
  have hT : 0≤T p := div_nonneg hp.2.2 (den_pos hp).le
  have h1 : step p 1*(1+T p)=X p+W p+T p := by
    rw [step_compact hp]
    norm_num
    field_simp
  have h2 : step p 2*(1+T p*2)=X p+W p*2+T p*4 := by
    rw [step_compact hp]
    norm_num
    field_simp
  unfold recoverT stepVector
  dsimp only
  rw [step_zero hp]
  apply (div_eq_iff (mul_ne_zero (by norm_num) (step_denom_pos hp).ne')).mpr
  nlinarith only [h1,h2]

theorem recoverW_eq {p : V} (hp : p∈domain) : recoverW (stepVector p)=W p := by
  have hT : 0≤T p := div_nonneg hp.2.2 (den_pos hp).le
  have h1 : step p 1*(1+T p)=X p+W p+T p := by
    rw [step_compact hp]
    norm_num
    field_simp
  unfold recoverW
  rw [recoverT_eq hp]
  dsimp [stepVector]
  rw [step_zero hp]
  nlinarith only [h1]

def recoverOrdered (s : ℝ×ℝ×ℝ) : V :=
  let w := recoverW s
  let t := recoverT s
  let D := Real.sqrt (w^2-4*s.1*t)
  !₂[2*s.1/(w+D),(w+D)/(2*(1-w)),t/(1-w)]

def recoverHeld (r : ℝ) (s : ℝ×ℝ×ℝ) : V :=
  let w := recoverW s
  let t := recoverT s
  !₂[r,(w-r*t)/(1-w),t/(1-w)]

theorem root_eq {p : V} (hp : p∈orderedDomain) :
    Real.sqrt ((W p)^2-4*X p*T p)=(p 1-p 2*p 0)/den p := by
  have hd := den_pos hp.1
  have he : (W p)^2-4*X p*T p=((p 1-p 2*p 0)/den p)^2 := by
    unfold W X T
    field_simp [hd.ne']
    ring
  rw [he,Real.sqrt_sq]
  exact div_nonneg (sub_nonneg.mpr (by simpa [mul_comm] using hp.2)) hd.le

theorem recoverOrdered_eq {p : V} (hp : p∈orderedDomain) : recoverOrdered (stepVector p)=p := by
  have hd := den_pos hp.1
  have hq := hp.1.2.1
  have hw := W_lt_one hp.1
  unfold recoverOrdered
  dsimp only
  rw [recoverW_eq hp.1,recoverT_eq hp.1]
  change (!₂[2*step p 0/(W p+Real.sqrt ((W p)^2-4*step p 0*T p)),
    (W p+Real.sqrt ((W p)^2-4*step p 0*T p))/(2*(1-W p)),T p/(1-W p)]:V)=p
  rw [step_zero hp.1,root_eq hp]
  have he : 1-W p=1/den p := by unfold W; field_simp [hd.ne']; unfold den; ring
  have hs : W p+(p 1-p 2*p 0)/den p=2*p 1/den p := by unfold W; ring
  rw [he,hs]
  ext i
  fin_cases i
  · change 2*X p/(2*p 1/den p)=p 0
    unfold X
    field_simp [hq.ne',hd.ne']
  · change (2*p 1/den p)/(2*(1/den p))=p 1
    field_simp [hd.ne']
  · change T p/(1/den p)=p 2
    unfold T; field_simp [hd.ne']

theorem recoverHeld_eq {p : V} (hp : p∈domain) : recoverHeld (p 0) (stepVector p)=p := by
  unfold recoverHeld
  dsimp only
  rw [recoverW_eq hp,recoverT_eq hp]
  have hd := den_pos hp
  have he : 1-W p=1/den p := by unfold W; field_simp [hd.ne']; unfold den; ring
  rw [he]
  ext i
  fin_cases i
  · rfl
  · change (W p-p 0*T p)/(1/den p)=p 1
    unfold W T
    field_simp [hd.ne']
    ring
  · change T p/(1/den p)=p 2
    unfold T
    field_simp [hd.ne']

theorem recoverT_continuousAt {p : V} (hp : p∈domain) : ContinuousAt recoverT (stepVector p) := by
  unfold recoverT
  have h : 2*(1+(stepVector p).2.1-(stepVector p).2.2)≠0 :=
    mul_ne_zero (by norm_num) (step_denom_pos hp).ne'
  fun_prop (disch := exact h)

theorem recoverW_continuousAt {p : V} (hp : p∈domain) : ContinuousAt recoverW (stepVector p) := by
  unfold recoverW
  have h := recoverT_continuousAt hp
  fun_prop

theorem recoverOrdered_continuousAt {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    ContinuousAt recoverOrdered (stepVector (truth r q)) := by
  let p := truth r q
  have hp := truth_mem hr hq
  have hO := truth_ordered hr hq
  have hw := recoverW_continuousAt hp
  have ht := recoverT_continuousAt hp
  have hden : 1-recoverW (stepVector p)≠0 := by
    rw [recoverW_eq hp]
    exact (sub_pos.mpr (W_lt_one hp)).ne'
  have hd : recoverW (stepVector p)+Real.sqrt ((recoverW (stepVector p))^2-
      4*(stepVector p).1*recoverT (stepVector p))≠0 := by
    rw [recoverW_eq hp,recoverT_eq hp]
    change W p+Real.sqrt ((W p)^2-4*step p 0*T p)≠0
    rw [step_zero hp,root_eq hO]
    apply (add_pos_of_pos_of_nonneg (W_pos hp) _).ne'
    exact div_nonneg (sub_nonneg.mpr (by simpa [mul_comm] using hO.2)) (den_pos hp).le
  unfold recoverOrdered
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact ((continuous_fst.continuousAt).const_mul 2).div
      (hw.add (((hw.pow 2).sub ((continuous_fst.continuousAt.const_mul 4).mul ht)).sqrt)) hd
  · exact (hw.add (((hw.pow 2).sub ((continuous_fst.continuousAt.const_mul 4).mul ht)).sqrt)).div
      ((hw.const_sub 1).const_mul 2) (mul_ne_zero (by norm_num) hden)
  · exact ht.div (hw.const_sub 1) hden

theorem recoverHeld_continuousAt {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    ContinuousAt (recoverHeld r) (stepVector (truth r q)) := by
  have hp := truth_mem hr hq
  have hw := recoverW_continuousAt hp
  have ht := recoverT_continuousAt hp
  have hden : 1-recoverW (stepVector (truth r q))≠0 := by
    rw [recoverW_eq hp]
    exact (sub_pos.mpr (W_lt_one hp)).ne'
  unfold recoverHeld
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact continuousAt_const
  · exact (hw.sub (ht.const_mul r)).div (hw.const_sub 1) hden
  · exact ht.div (hw.const_sub 1) hden

def cells (p : V) : ℝ×ℝ×ℝ×ℝ := (mass p 0,mass p 1,mass p 2,mass p 3)
def stepsFromCells (s : ℝ×ℝ×ℝ×ℝ) : ℝ×ℝ×ℝ :=
  (s.2.1/s.1,2*s.2.2.1/s.2.1,3*s.2.2.2/s.2.2.1)

theorem stepsFromCells_eq {p : V} (hp : p∈domain) :
    stepsFromCells (cells p)=stepVector p := by
  unfold stepsFromCells cells stepVector
  simp only
  have h0 := step_eq hp 0
  have h1 := step_eq hp 1
  have h2 := step_eq hp 2
  norm_num at h0 h1 h2
  exact Prod.ext h0 (Prod.ext h1 h2)

theorem stepsFromCells_continuousAt {p : V} (hp : p∈domain) :
    ContinuousAt stepsFromCells (cells p) := by
  unfold stepsFromCells
  have h0 : (cells p).1≠0 := (mass_pos hp 0).ne'
  have h1 : (cells p).2.1≠0 := (mass_pos hp 1).ne'
  have h2 : (cells p).2.2.1≠0 := (mass_pos hp 2).ne'
  fun_prop (disch := first | exact h0 | exact h1 | exact h2)

def law (p : V) : Measure ℕ := NbinomRegular.law (nbParam p)

theorem truth_singleton {r q : ℝ} (hr : 0<r) (hq : 0<q) (k : ℕ) :
    (law (truth r q)).real {k}=mass (truth r q) k := by
  unfold law
  rw [NbinomRegular.singleton (nb_mem (truth_mem hr hq))]
  simp [mass,truth]

theorem truth_integrable {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    Integrable (fun k ↦ logDensity k (truth r q)) (law (truth r q)) := by
  simp_rw [face_logDensity (p:=truth r q) (by rfl)]
  exact NbinomRegular.integrable_logDensity (nb_mem (truth_mem hr hq))

instance (p : V) : IsProbabilityMeasure (law p) := by unfold law; infer_instance

theorem mass_separation {p : V} (hp : p∈domain) {D : Set V} (ht : p∈D)
    (hD : D⊆domain) {R : ℝ×ℝ×ℝ→V} (hR : ContinuousAt R (stepVector p))
    (hinv : ∀ q∈D,R (stepVector q)=q) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ q∈D, ε≤dist q p → ∃ j∈Finset.range 4, δ≤|mass q j-mass p j| := by
  have hR' : ContinuousAt R (stepsFromCells (cells p)) := by rw [stepsFromCells_eq hp]; exact hR
  have h := hR'.comp (stepsFromCells_continuousAt hp)
  obtain ⟨δ,hδ,hh⟩ := Metric.continuousAt_iff.mp h ε hε
  refine ⟨δ,hδ,fun q hq hdist ↦ ?_⟩
  by_contra! hn
  have hq' := hD hq
  have hs : dist (cells q) (cells p)<δ := by
    simp only [cells,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨hn 0 (by decide),hn 1 (by decide),hn 2 (by decide),hn 3 (by decide)⟩
  have hlt := hh hs
  change dist (R (stepsFromCells (cells q))) (R (stepsFromCells (cells p)))<ε at hlt
  rw [stepsFromCells_eq hp,stepsFromCells_eq hq',hinv p ht,hinv q hq] at hlt
  exact (not_lt_of_ge hdist) hlt

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem excludes_away {r q : ℝ} (hr : 0<r) (hq : 0<q) {D : Set V}
    (hD : D⊆domain) (ht : truth r q∈D)
    {R : ℝ×ℝ×ℝ→V} (hR : ContinuousAt R (stepVector (truth r q)))
    (hinv : ∀ p∈D,R (stepVector p)=p)
    (s : IIDSample P (law (truth r q))) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logDensity (truth r q)) {p | p∈D ∧ ε≤dist p (truth r q)} δ := by
  obtain ⟨e,he,h⟩ := mass_separation (truth_mem hr hq) ht hD hR hinv hε
  apply DiscreteCommon.excludes_of_count_law s
    (fun p hp ↦ by rw [show DiscreteCommon.mass logDensity p = mass p from funext (exp_logDensity hp)]; exact mass_normalized hp)
    (truth_mem hr hq) (truth_integrable hr hq)
    (fun k ↦ by rw [DiscreteCommon.mass,exp_logDensity (truth_mem hr hq),truth_singleton hr hq])
    (Finset.range 4) he
  intro p hp
  obtain ⟨j,hj,hj'⟩ := h p hp.1 hp.2
  exact ⟨hD hp.1,j,hj,by simpa only [DiscreteCommon.mass,exp_logDensity (hD hp.1),exp_logDensity (truth_mem hr hq)] using hj'⟩

theorem consistent {r q : ℝ} (hr : 0<r) (hq : 0<q) {D : Set V}
    (hD : D⊆domain) (ht : truth r q∈D)
    {R : ℝ×ℝ×ℝ→V} (hR : ContinuousAt R (stepVector (truth r q)))
    (hinv : ∀ p∈D,R (stepVector p)=p)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    Consistent P m.estimate (truth r q) := by
  apply consistent_of_positive_excludes m (domain:=D) (K:=D) (truth:=truth r q)
    (C:=meanGap s logDensity (truth r q)) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw p hp
    exact False.elim (hp.2 hp.1)
  · exact fun _ hε ↦ excludes_away hr hq hD ht hR hinv s hε
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 ht) (by positivity))⟩

theorem consistent_ordered {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity orderedDomain m) :
    Consistent P m.estimate (truth r q) :=
  consistent hr hq inter_subset_left (truth_ordered hr hq) (recoverOrdered_continuousAt hr hq)
    (fun p hp ↦ recoverOrdered_eq hp) s m hm

def heldDomain (r : ℝ) : Set V := domain∩{p | p 0=r}

theorem consistent_held {r q : ℝ} (hr : 0<r) (hq : 0<q)
    (s : IIDSample P (law (truth r q))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity (heldDomain r) m) :
    Consistent P m.estimate (truth r q) := by
  apply consistent hr hq inter_subset_left ⟨truth_mem hr hq,rfl⟩
    (recoverHeld_continuousAt hr hq) _ s m hm
  intro p hp
  rw [← show p 0=r from hp.2]
  exact recoverHeld_eq hp.1

end
end Asymptotics.BNBinomNegativeBinomialFace
end
