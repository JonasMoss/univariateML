module

public import Asymptotics.Families.CMBGrowingFace
public import Asymptotics.Families.BNBinomSeamDensity
public import Asymptotics.Families.BetaBinomialAtoms
import all Asymptotics.Families.BNBinomSeamDensity
import all Asymptotics.Families.BNBinomNegativeBinomialFace
import all Asymptotics.Families.GrowingSizeTopology
import all Asymptotics.Families.GrowingSizeCone
import all Asymptotics.Families.BetaBinomialAtoms
import all UnivariateML.Family.Base8bBBinom
import all UnivariateML.Family.Discrete4BBinom
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace
namespace Asymptotics.BBinomGrowingFace
noncomputable section
open DiscreteGrowingSizeFace
open UnivariateML.Base8bBBinom
local notation "V" => EuclideanSpace ℝ (Fin 2)

def domain : Set V := {p | 0<p 0 ∧ p∈latticeDomain}
def truth (q : ℝ) : V := !₂[q,0]
def nb (a : ℝ) (p : V) := BNBinomNegativeBinomialFace.truth a (p 0)⁻¹
def size (p : V) := CMBGrowingFace.size p
def beta (p : V) := p 0*(size p:ℝ)
def mass (a : ℝ) (k : ℕ) (p : V) : ℝ :=
  if p 1=0 then BNBinomNegativeBinomialFace.mass (nb a p) k else UnivariateML.Discrete4BBinom.mass (size p) k a (beta p)

def law (a q : ℝ) : Measure ℕ := BNBinomNegativeBinomialFace.law (BNBinomNegativeBinomialFace.truth a q⁻¹)

instance (a q : ℝ) : IsProbabilityMeasure (law a q) := by unfold law; infer_instance

theorem truth_mem {q : ℝ} (hq : 0<q) : truth q∈domain := ⟨hq,Or.inl rfl⟩

theorem finite_mass {p : V} {N : ℕ} (hN : 0<N) (ht : p 1=(N:ℝ)⁻¹) (a : ℝ) (k : ℕ) :
    mass a k p=UnivariateML.Discrete4BBinom.mass N k a (p 0*(N:ℝ)) := by
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  have ht0 : p 1≠0 := ht ▸ (inv_pos.mpr hN0).ne'
  unfold mass beta size
  rw [if_neg ht0,CMBGrowingFace.size_eq ht]

theorem cell_zero_beyond {N k : ℕ} (hk : N<k) (a b : ℝ) : UnivariateML.Discrete4BBinom.mass N k a b=0 := by
  simp [UnivariateML.Discrete4BBinom.mass,Nat.choose_eq_zero_of_lt hk]

theorem mass_nonneg {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) (k : ℕ) :
    0≤mass a k p := by
  rcases hp.2 with ht|⟨N,hN,ht⟩
  · rw [mass,if_pos ht]
    exact (BNBinomNegativeBinomialFace.mass_pos (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hp.1)) k).le
  · rw [finite_mass hN ht]
    have hb : 0<p 0*(N:ℝ) := mul_pos hp.1 (by exact_mod_cast hN)
    by_cases hk : k≤N
    · exact (UnivariateML.Discrete4BBinom.mass_pos hk ha hb).le
    · rw [cell_zero_beyond (lt_of_not_ge hk)]

theorem normalized {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) : HasSum (fun k ↦ mass a k p) 1 := by
  rcases hp.2 with ht|⟨N,hN,ht⟩
  · simp only [mass,ht,if_pos]
    exact BNBinomNegativeBinomialFace.mass_normalized (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hp.1))
  · simp_rw [finite_mass hN ht a]
    have hb : 0<p 0*(N:ℝ) := mul_pos hp.1 (by exact_mod_cast hN)
    rw [← BetaBinomialAtoms.mass_sum N ha hb]
    apply hasSum_sum_of_ne_finset_zero
    intro k hk
    exact cell_zero_beyond (by simpa [Finset.mem_range] using hk) _ _

theorem truth_mass (a q : ℝ) (k : ℕ) : mass a k (truth q)=BNBinomNegativeBinomialFace.mass (BNBinomNegativeBinomialFace.truth a q⁻¹) k := by
  rw [mass,if_pos (by rfl : truth q 1=0)]
  rfl

theorem truth_positive {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    0<mass a k (truth q) := by
  rw [truth_mass]
  exact BNBinomNegativeBinomialFace.mass_pos (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hq)) k

theorem truth_singleton {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    (law a q).real {k}=mass a k (truth q) := by
  rw [truth_mass]
  exact BNBinomNegativeBinomialFace.truth_singleton ha (inv_pos.mpr hq) k

theorem truth_integrable {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    Integrable (fun k ↦ log (mass a k (truth q))) (law a q) := by
  simp_rw [truth_mass]
  exact BNBinomNegativeBinomialFace.truth_integrable ha (inv_pos.mpr hq)

theorem cell_step {N k : ℕ} (hk : k<N) {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ((k:ℝ)+1)*UnivariateML.Discrete4BBinom.mass N (k+1) a b/UnivariateML.Discrete4BBinom.mass N k a b =
      (a+(k:ℝ))*((N:ℝ)-k)/(b+(N:ℝ)-(k+1:ℕ)) := by
  have hchoose := congrArg (fun j : ℕ ↦ (j:ℝ)) (Nat.choose_succ_right_eq N k)
  simp only [Nat.cast_mul,Nat.cast_succ,Nat.cast_sub hk.le] at hchoose
  have hC : (N.choose k:ℝ)≠0 := (Nat.cast_pos.mpr (Nat.choose_pos hk.le)).ne'
  have hR : UnivariateML.Discrete4BBinom.rising (N-k) b=UnivariateML.Discrete4BBinom.rising (N-(k+1)) b*(b+((N-(k+1):ℕ):ℝ)) := by
    conv_lhs => rw [show N-k=N-(k+1)+1 by omega,UnivariateML.Discrete4BBinom.rising,Finset.prod_range_succ]
    rfl
  have hNk : (N-(k+1):ℕ)≤N := Nat.sub_le _ _
  have hD : b+(N:ℝ)-(k+1:ℕ)≠0 := by
    rw [show (b+(N:ℝ)-(↑(k+1):ℝ))=b+((N-(k+1):ℕ):ℝ) by rw [Nat.cast_sub (by omega)]; ring]
    positivity
  unfold UnivariateML.Discrete4BBinom.mass
  rw [show UnivariateML.Discrete4BBinom.rising (k+1) a=UnivariateML.Discrete4BBinom.rising k a*(a+(k:ℝ)) by exact Finset.prod_range_succ _ _,hR]
  have hR1 := (UnivariateML.Discrete4BBinom.rising_pos k ha).ne'
  have hR2 := (UnivariateML.Discrete4BBinom.rising_pos (N-(k+1)) hb).ne'
  have hR3 := (UnivariateML.Discrete4BBinom.rising_pos N (add_pos ha hb)).ne'
  have hD' : b+((N-(k+1):ℕ):ℝ)≠0 := by positivity
  rw [Nat.cast_sub (by omega : k+1≤N)] at hD' ⊢
  field_simp [hC,hR1,hR2,hR3,hD,hD']
  have H := congrArg (fun x : ℝ ↦ x*(b+(N:ℝ)-(↑(k+1):ℝ))) hchoose
  convert H using 1 <;> ring

theorem finite_step {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain)
    {N k : ℕ} (hN : 0<N) (ht : p 1=(N:ℝ)⁻¹) (hk : k<N) :
    ((k:ℝ)+1)*mass a (k+1) p/mass a k p =
       (a+(k:ℝ))*(1-p 1*(k:ℝ))/(1+p 0-p 1*((k:ℝ)+1)) := by
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  have hb : 0<p 0*(N:ℝ) := mul_pos hp.1 hN0
  rw [finite_mass hN ht,finite_mass hN ht,cell_step hk ha hb,ht,Nat.cast_succ]
  have hD : p 0*(N:ℝ)+(N:ℝ)-((k:ℝ)+1)≠0 := by
    have h : (k:ℝ)+1≤N := by exact_mod_cast Nat.succ_le_of_lt hk
    linarith
  have hD' : 1+p 0-(N:ℝ)⁻¹*((k:ℝ)+1)≠0 := by
    have h : (k:ℝ)+1≤N := by exact_mod_cast Nat.succ_le_of_lt hk
    have hh := mul_le_mul_of_nonneg_left h (inv_pos.mpr hN0).le
    rw [inv_mul_cancel₀ hN0.ne'] at hh
    linarith [hp.1]
  field_simp [hN0.ne',hD,hD']
  <;> ring

theorem face_step {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) (ht : p 1=0) (k : ℕ) :
    ((k:ℝ)+1)*mass a (k+1) p/mass a k p=(a+(k:ℝ))/(1+p 0) := by
  simp only [mass,ht,if_pos]
  have h := BNBinomNegativeBinomialFace.step_eq (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hp.1)) k
  change _=(a+(k:ℝ))*((p 0)⁻¹+0*k)/(1+(p 0)⁻¹+0*(a+k)) at h
  unfold nb
  rw [h]
  simp only [zero_mul,add_zero]
  field_simp [hp.1.ne',show 1+p 0≠0 by linarith [hp.1],show 1+(p 0)⁻¹≠0 by have := inv_pos.mpr hp.1; linarith]
  ring_nf
  calc
    _ = (1+p 0)*(1+p 0)⁻¹ := by ring
    _ = 1 := mul_inv_cancel₀ (show 1+p 0≠0 by linarith [hp.1])

theorem mass_zero_pos {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) :
    0<mass a 0 p := by
  rcases hp.2 with h|⟨N,hN,h⟩
  · rw [mass,if_pos h]
    exact BNBinomNegativeBinomialFace.mass_pos (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hp.1)) _
  · rw [finite_mass hN h]
    exact UnivariateML.Discrete4BBinom.mass_pos (Nat.zero_le _) ha (mul_pos hp.1 (by exact_mod_cast hN))

theorem mass_one_pos {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) :
    0<mass a 1 p := by
  rcases hp.2 with h|⟨N,hN,h⟩
  · rw [mass,if_pos h]
    exact BNBinomNegativeBinomialFace.mass_pos (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hp.1)) _
  · rw [finite_mass hN h]
    exact UnivariateML.Discrete4BBinom.mass_pos hN ha (mul_pos hp.1 (by exact_mod_cast hN))

def cellTriple (a : ℝ) (p : V) : ℝ×ℝ×ℝ :=
  (mass a 0 p,mass a 1 p,mass a 2 p)
def firstRatio (a : ℝ) (w : ℝ×ℝ×ℝ) := a*w.1/w.2.1
def secondRatio (a : ℝ) (w : ℝ×ℝ×ℝ) := 2*w.2.2/(w.2.1*(a+1))
def recover (a : ℝ) (w : ℝ×ℝ×ℝ) : V :=
  let u := firstRatio a w
  let v := secondRatio a w
  let t := (1-v*u)/(1-v)
  !₂[u-1+t,t]

theorem firstRatio_eq {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) :
    firstRatio a (cellTriple a p)=1+p 0-p 1 := by
  have h0 := mass_zero_pos ha hp
  have h1 := mass_one_pos ha hp
  have he : mass a 1 p/mass a 0 p=a/(1+p 0-p 1) := by
    rcases hp.2 with h|⟨N,hN,h⟩
    · simpa [h] using face_step ha hp h 0
    · simpa using finite_step ha hp hN h hN
  have hd : 1+p 0-p 1≠0 := by
    intro hz
    rw [hz,div_zero] at he
    exact (div_pos h1 h0).ne' he
  have he' := (div_eq_div_iff h0.ne' hd).mp he
  unfold firstRatio cellTriple
  exact (div_eq_iff h1.ne').mpr (by linarith [he'])

theorem secondRatio_relation {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain) :
    secondRatio a (cellTriple a p)*(1+p 0-2*p 1)=1-p 1 := by
  have h1 := mass_one_pos ha hp
  have hA : 0<a+1 := by linarith
  rcases hp.2 with ht|⟨N,hN,ht⟩
  · have he := face_step ha hp ht 1
    norm_num at he
    rw [ht,mul_zero,sub_zero]
    unfold secondRatio cellTriple
    have hd : 1+p 0≠0 := by linarith [hp.1]
    field_simp [h1.ne',hA.ne',hd] at he ⊢
    nlinarith only [he]
  · by_cases hN1 : N=1
    · subst N
      have h2 : mass a 2 p=0 := by rw [finite_mass hN ht,cell_zero_beyond (by norm_num)]
      unfold secondRatio cellTriple
      simp [h2,ht]
    · have hN2 : 1<N := lt_of_le_of_ne hN (Ne.symm hN1)
      have he := finite_step (k:=1) ha hp hN ht hN2
      norm_num at he
      have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
      have h2 : (2:ℝ)≤N := by exact_mod_cast hN2
      have hmul := mul_le_mul_of_nonneg_left h2 (inv_pos.mpr hN0).le
      rw [inv_mul_cancel₀ hN0.ne'] at hmul
      have hd : 1+p 0-2*p 1≠0 := by rw [ht,mul_comm 2]; linarith [hp.1]
      unfold secondRatio cellTriple
      field_simp [h1.ne',hA.ne',show 1+p 0-p 1*2≠0 by rwa [mul_comm]] at he ⊢
      nlinarith only [he]

theorem recover_eq {a : ℝ} (ha : 0<a) {p : V} (hp : p∈domain)
    (hv : secondRatio a (cellTriple a p)≠1) : recover a (cellTriple a p)=p := by
  let u := firstRatio a (cellTriple a p)
  let v := secondRatio a (cellTriple a p)
  have hu : u=1+p 0-p 1 := firstRatio_eq ha hp
  have hv' : v≠1 := hv
  have he : v*(1+p 0-2*p 1)=1-p 1 := secondRatio_relation ha hp
  have ht : (1-v*u)/(1-v)=p 1 := by
    apply (div_eq_iff (sub_ne_zero.mpr (Ne.symm hv'))).mpr
    rw [hu]
    nlinarith only [he]
  unfold recover
  change !₂[u-1+(1-v*u)/(1-v),(1-v*u)/(1-v)]=p
  rw [ht,hu]
  ext i
  fin_cases i <;> change _ = p _ <;> simp <;> ring

theorem truth_second {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    secondRatio a (cellTriple a (truth q))=(1+q)⁻¹ := by
  have h := secondRatio_relation ha (truth_mem hq)
  change secondRatio a (cellTriple a (truth q))*(1+q-2*0)=1-0 at h
  simp only [mul_zero,sub_zero] at h
  rw [← one_div]
  exact (eq_div_iff (show 1+q≠0 by linarith)).mpr h

theorem truth_second_lt {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    secondRatio a (cellTriple a (truth q))<1 := by
  rw [truth_second ha hq]
  exact inv_lt_one_of_one_lt₀ (by linarith)

theorem recover_continuousAt {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    ContinuousAt (recover a) (cellTriple a (truth q)) := by
  have h1 := (mass_one_pos ha (truth_mem hq)).ne'
  have hv := (truth_second_lt ha hq).ne
  have ha1 : a+1≠0 := by linarith
  unfold recover
  have hu : ContinuousAt (firstRatio a) (cellTriple a (truth q)) := by
    unfold firstRatio
    fun_prop (disch := exact h1)
  have hvc : ContinuousAt (secondRatio a) (cellTriple a (truth q)) := by
    unfold secondRatio
    fun_prop (disch := exact mul_ne_zero h1 ha1)
  have ht : ContinuousAt (fun w ↦ (1-secondRatio a w*firstRatio a w)/(1-secondRatio a w)) (cellTriple a (truth q)) :=
    (continuousAt_const.sub (hvc.mul hu)).div (continuousAt_const.sub hvc) (sub_ne_zero.mpr (Ne.symm hv))
  change ContinuousAt (fun w ↦ !₂[firstRatio a w-1+(1-secondRatio a w*firstRatio a w)/(1-secondRatio a w),
    (1-secondRatio a w*firstRatio a w)/(1-secondRatio a w)]) (cellTriple a (truth q))
  fun_prop (disch := exact sub_ne_zero.mpr (Ne.symm hv))

theorem mass_separation {a q : ℝ} (ha : 0<a) (hq : 0<q) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ p∈domain, ε≤dist p (truth q) →
      ∃ j∈Finset.range 3,δ≤|mass a j p-mass a j (truth q)| := by
  have h1 := (mass_one_pos ha (truth_mem hq)).ne'
  have ha1 : a+1≠0 := by linarith
  have hvc : ContinuousAt (secondRatio a) (cellTriple a (truth q)) := by
    unfold secondRatio
    fun_prop (disch := exact mul_ne_zero h1 ha1)
  obtain ⟨d,hd,hnear⟩ := Metric.continuousAt_iff.mp (recover_continuousAt ha hq) ε hε
  have htr := truth_second_lt ha hq
  obtain ⟨d',hd',hv⟩ := Metric.mem_nhds_iff.mp (hvc.eventually (Iio_mem_nhds htr))
  refine ⟨min d d',lt_min hd hd',?_⟩
  intro p hp hdist
  by_contra! hn
  have he : dist (cellTriple a p) (cellTriple a (truth q))<min d d' := by
    simp only [cellTriple,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨hn 0 (by simp),hn 1 (by simp),hn 2 (by simp)⟩
  have hvg : secondRatio a (cellTriple a p)<1 := hv (Metric.mem_ball.mpr (he.trans_le (min_le_right _ _)))
  have hg := hnear (he.trans_le (min_le_left _ _))
  rw [recover_eq ha hp hvg.ne,recover_eq ha (truth_mem hq) htr.ne] at hg
  exact hdist.not_gt hg

theorem consistent {a q : ℝ} (ha : 0<a) (hq : 0<q)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (law a q)) (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s (mass a) domain m) :
    Consistent P m.estimate (truth q) :=
  product_consistent_of_mass_recovery (truth_mem hq) (truth_positive ha hq) (truth_singleton ha hq)
    (truth_integrable ha hq) (fun p hp ↦ ⟨mass_nonneg ha hp,normalized ha hp⟩)
    (Finset.range 3) (fun _ hε ↦ mass_separation ha hq hε) s m hm

end
end Asymptotics.BBinomGrowingFace
end
