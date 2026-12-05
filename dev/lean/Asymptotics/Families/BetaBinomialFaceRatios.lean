module

public import Asymptotics.Families.BetaBinomialHeld
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Equivariance.LocationScale
import all UnivariateML.Family.Base8bBBinom
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
import Mathlib.Data.Nat.Choose.Sum
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.BetaBinomialFaceRatios
noncomputable section

/-- In the closure chart t=1/(a+b), x=a/(a+b) the first two
adjusted adjacent ratios stay finite at the binomial face. -/
def ratio0 (N x t : ℝ) := x/(1-x+(N-1)*t)
def ratio1 (N x t : ℝ) := (x+t)/(1-x+(N-2)*t)

def recover (N r s : ℝ) : ℝ × ℝ :=
  let t := (s-r)/(1+N*r-(N-2)*s+r*s)
  (r*(1+(N-1)*t)/(1+r),t)

theorem recover_eq {N x t : ℝ} (hN : 2≤N) (hx : 0<x) (hx1 : x<1) (ht : 0≤t) :
    recover N (ratio0 N x t) (ratio1 N x t)=(x,t) := by
  have hx0 : 0<1-x := sub_pos.mpr hx1
  have hN1 : 0≤N-1 := by linarith
  have hN2 : 0≤N-2 := by linarith
  let d := 1-x+(N-1)*t
  let e := 1-x+(N-2)*t
  have hd : 0<d := by dsimp [d]; positivity
  have he : 0<e := by dsimp [e]; positivity
  let r := ratio0 N x t
  let s := ratio1 N x t
  have hr : r*d=x := by change (x/d)*d=x; field_simp [hd.ne']
  have hs : s*e=x+t := by change ((x+t)/e)*e=x+t; field_simp [he.ne']
  have hden : 1+N*r-(N-2)*s+r*s=(1+(N-1)*t)/(d*e) := by
    dsimp [r,s,ratio0,ratio1]
    change 1+N*(x/d)-(N-2)*((x+t)/e)+(x/d)*((x+t)/e)=(1+(N-1)*t)/(d*e)
    field_simp
    dsimp [d,e]
    ring
  have hden0 : 1+N*r-(N-2)*s+r*s≠0 := hden ▸ (by positivity : 0<(1+(N-1)*t)/(d*e)).ne'
  have hpos : 0<1+(N-1)*t := by positivity
  have hT : (s-r)/(1+N*r-(N-2)*s+r*s)=t := by
    rw [hden]
    dsimp [r,s,ratio0,ratio1]
    change ((x+t)/e-x/d)/((1+(N-1)*t)/(d*e))=t
    field_simp [hd.ne',he.ne',hpos.ne']
    dsimp [d,e]
    ring
  have hR : 0<r := div_pos hx hd
  change (r*(1+(N-1)*((s-r)/(1+N*r-(N-2)*s+r*s)))/(1+r),
    (s-r)/(1+N*r-(N-2)*s+r*s))=_
  rw [hT]
  congr 1
  apply (div_eq_iff (by positivity : 1+r≠0)).mpr
  dsimp [d] at hr
  nlinarith only [hr]

theorem held_adjusted_ratios {N : ℕ} (hN : 2≤N) {p : BetaBinomialHeld.Parameter}
    (hp : p∈BetaBinomialHeld.domain) :
    BetaBinomialHeld.adjusted N p (BetaBinomialHeld.oneCell N hN)/
      BetaBinomialHeld.adjusted N p (BetaBinomialHeld.zeroCell N) =
        ratio0 N (p 0/(p 0+p 1)) ((p 0+p 1)⁻¹) ∧
    BetaBinomialHeld.adjusted N p (BetaBinomialHeld.twoCell N hN)/
      BetaBinomialHeld.adjusted N p (BetaBinomialHeld.oneCell N hN) =
        ratio1 N (p 0/(p 0+p 1)) ((p 0+p 1)⁻¹) := by
  rw [(BetaBinomialHeld.ratios hN hp).1,(BetaBinomialHeld.ratios hN hp).2]
  have hsum : 0<p 0+p 1 := add_pos hp.1 hp.2
  have hN' : (2:ℝ)≤N := by exact_mod_cast hN
  have h0 : 0<p 0 := hp.1
  have h1 : 0<p 1 := hp.2
  constructor <;> simp only [ratio0,ratio1] <;> field_simp <;> ring

/-- The growing-size adjusted adjacent ratio.  Both size and beta-shape
inverse coordinates occur with opposite signs in the first-order slope. -/
def growingRatio (m u k j : ℝ) :=
  m*(1-j*k)*(1+j*u)/(1-m*k+m*u*(1-(j+1)*k))

theorem growingRatio_eq {m a N : ℝ} (hm : 0<m) (ha : 0<a) (hN : 0<N)
    (j : ℝ) (hd : a*(N/m-1)+N-j-1≠0) :
    growingRatio m a⁻¹ N⁻¹ j =
      (N-j)*(a+j)/(a*(N/m-1)+N-j-1) := by
  unfold growingRatio
  have h : 1-m*N⁻¹+m*a⁻¹*(1-(j+1)*N⁻¹) =
      m*(a*(N/m-1)+N-j-1)/(a*N) := by field_simp; ring
  rw [h]
  field_simp

theorem negativeBinomial_ratio (m u j : ℝ) :
    growingRatio m u 0 j=m*(1+j*u)/(1+m*u) := by simp [growingRatio]

theorem poisson_ratio (m j : ℝ) : growingRatio m 0 0 j=m := by simp [growingRatio]

/-! Whole-domain recovery in the held-size chart. -/

def domain : Set (ℝ×ℝ) := {p | 0<p.1 ∧ p.1<1 ∧ 0≤p.2}
def shape (p : ℝ×ℝ) : BetaBinomialHeld.Parameter :=
  WithLp.toLp 2 ![p.1/p.2,(1-p.1)/p.2]

theorem shape_mem {p : ℝ×ℝ} (hp : p∈domain) (ht : 0<p.2) :
    shape p∈BetaBinomialHeld.domain :=
  ⟨div_pos hp.1 ht,div_pos (sub_pos.mpr hp.2.1) ht⟩

def mass (N : ℕ) (p : ℝ×ℝ) (k : Fin (N+1)) : ℝ :=
  if p.2=0 then (N.choose k.val:ℝ)*p.1^k.val*(1-p.1)^(N-k.val)
  else BetaBinomialHeld.mass N (shape p) k

theorem mass_pos {N : ℕ} {p : ℝ×ℝ} (hp : p∈domain) (k : Fin (N+1)) :
    0<mass N p k := by
  unfold mass
  split
  · exact mul_pos (mul_pos (Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt)))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2.1) _)
  · exact BetaBinomialHeld.mass_pos (shape_mem hp (lt_of_le_of_ne hp.2.2 (Ne.symm ‹p.2≠0›))) k

theorem normalized {N : ℕ} {p : ℝ×ℝ} (hp : p∈domain) :
    ∑ k : Fin (N+1), mass N p k=1 := by
  by_cases ht : p.2=0
  · simp only [mass,ht,ite_true]
    rw [Fin.sum_univ_eq_sum_range (fun k ↦ (N.choose k:ℝ)*p.1^k*(1-p.1)^(N-k)) (N+1)]
    have h := add_pow p.1 (1-p.1) N
    rw [show p.1+(1-p.1)=1 by ring,one_pow] at h
    calc
      _ = ∑ k ∈ Finset.range (N+1), p.1^k*(1-p.1)^(N-k)*(N.choose k:ℝ) := by
        apply Finset.sum_congr rfl
        intro k hk
        ring
      _=1 := h.symm
  · simp only [mass,ht,ite_false]
    exact BetaBinomialHeld.normalized (shape_mem hp (lt_of_le_of_ne hp.2.2 (Ne.symm ht)))

def adjusted (N : ℕ) (p : ℝ×ℝ) (k : Fin (N+1)) : ℝ :=
  mass N p k/(N.choose k.val:ℝ)

theorem adjusted_pos {N : ℕ} {p : ℝ×ℝ} (hp : p∈domain) (k : Fin (N+1)) :
    0<adjusted N p k :=
  div_pos (mass_pos hp k) (Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt)))

open BetaBinomialHeld (zeroCell oneCell twoCell)

theorem adjusted_ratios {N : ℕ} (hN : 2≤N) {p : ℝ×ℝ} (hp : p∈domain) :
    adjusted N p (oneCell N hN)/adjusted N p (zeroCell N)=ratio0 N p.1 p.2 ∧
    adjusted N p (twoCell N hN)/adjusted N p (oneCell N hN)=ratio1 N p.1 p.2 := by
  by_cases ht : p.2=0
  · have hpos : 0<p.1 := hp.1
    have hq : 0<1-p.1 := sub_pos.mpr hp.2.1
    have he (k : Fin (N+1)) : adjusted N p k=p.1^k.val*(1-p.1)^(N-k.val) := by
      unfold adjusted mass
      rw [ite_eq_left ht]
      field_simp [show (N.choose k.val:ℝ)≠0 from (Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt))).ne']
    rw [he,he,he]
    change p.1^1*(1-p.1)^(N-1)/(p.1^0*(1-p.1)^(N-0))=ratio0 N p.1 p.2 ∧
      p.1^2*(1-p.1)^(N-2)/(p.1^1*(1-p.1)^(N-1))=ratio1 N p.1 p.2
    have hpow1 : (1-p.1)^(N-1)=(1-p.1)^(N-2)*(1-p.1) := by rw [← pow_succ]; congr; omega
    have hpow0 : (1-p.1)^N=(1-p.1)^(N-1)*(1-p.1) := by rw [← pow_succ]; congr; omega
    simp only [ratio0,ratio1,ht,mul_zero,add_zero,pow_one,pow_zero,one_mul,Nat.sub_zero]
    rw [hpow0,hpow1]
    constructor <;> field_simp [hq.ne',hpos.ne', (pow_pos hq (N-2)).ne'] <;> ring
  · have ht' := lt_of_le_of_ne hp.2.2 (Ne.symm ht)
    have hs := shape_mem hp ht'
    have he : shape p 0+shape p 1=p.2⁻¹ := by
      change p.1/p.2+(1-p.1)/p.2=p.2⁻¹
      field_simp
      ring
    have hx : shape p 0/(shape p 0+shape p 1)=p.1 := by
      rw [he]
      change (p.1/p.2)/p.2⁻¹=p.1
      field_simp
    have hh := held_adjusted_ratios hN hs
    rw [hx,he,inv_inv] at hh
    simpa only [adjusted,mass,ht,ite_false,BetaBinomialHeld.adjusted] using hh

def cellRecover (N : ℕ) (w : ℝ×ℝ×ℝ) : ℝ×ℝ :=
  recover N (w.2.1/w.1) (w.2.2/w.2.1)
def cellTriple (N : ℕ) (hN : 2≤N) (p : ℝ×ℝ) : ℝ×ℝ×ℝ :=
  (adjusted N p (zeroCell N),adjusted N p (oneCell N hN),adjusted N p (twoCell N hN))

theorem cell_recover {N : ℕ} (hN : 2≤N) {p : ℝ×ℝ} (hp : p∈domain) :
    cellRecover N (cellTriple N hN p)=p := by
  unfold cellRecover cellTriple
  rw [(adjusted_ratios hN hp).1,(adjusted_ratios hN hp).2]
  exact recover_eq (by exact_mod_cast hN) hp.1 hp.2.1 hp.2.2

theorem cell_continuousAt {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1) :
    ContinuousAt (cellRecover N) (cellTriple N hN (x,0)) := by
  have hp : (x,0)∈domain := ⟨hx,hx1,le_rfl⟩
  have h0 := (adjusted_pos hp (zeroCell N)).ne'
  have h1 := (adjusted_pos hp (oneCell N hN)).ne'
  have hr := adjusted_ratios hN hp
  let w := cellTriple N hN (x,0)
  have he : w.2.1/w.1=x/(1-x) ∧ w.2.2/w.2.1=x/(1-x) := by
    unfold w cellTriple
    simpa [ratio0,ratio1] using hr
  have hR : 0<x/(1-x) := div_pos hx (sub_pos.mpr hx1)
  have hden : 1+(N:ℝ)*(w.2.1/w.1)-((N:ℝ)-2)*(w.2.2/w.2.1)+
      (w.2.1/w.1)*(w.2.2/w.2.1)≠0 := by rw [he.1,he.2]; nlinarith
  have hsum : 1+w.2.1/w.1≠0 := by rw [he.1]; positivity
  change ContinuousAt (cellRecover N) w
  unfold cellRecover recover
  fun_prop (disch := first | exact h0 | exact h1 | exact hden | exact hsum)

theorem mass_separation {N : ℕ} (hN : 2≤N) {x ε : ℝ} (hx : 0<x) (hx1 : x<1) (hε : 0<ε) :
    ∃ δ>0, ∀ p∈domain, ε≤dist p (x,0) →
      ∃ k : Fin (N+1), δ≤|mass N p k-mass N (x,0) k| := by
  obtain ⟨d,hd,hnear⟩ := Metric.continuousAt_iff.mp (cell_continuousAt hN hx hx1) ε hε
  refine ⟨d,hd,?_⟩
  intro p hp hdist
  by_contra! hn
  have h (k : Fin (N+1)) : |adjusted N p k-adjusted N (x,0) k|<d := by
    have hc : (1:ℝ)≤N.choose k.val := by exact_mod_cast (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt))
    unfold adjusted
    rw [← sub_div,abs_div,abs_of_nonneg (by linarith : 0≤(N.choose k.val:ℝ))]
    apply (div_lt_iff₀ (by linarith : 0<(N.choose k.val:ℝ))).mpr
    exact (hn k).trans_le (by nlinarith)
  have he : dist (cellTriple N hN p) (cellTriple N hN (x,0))<d := by
    simp only [cellTriple,Prod.dist_eq,Real.dist_eq,max_lt_iff]
    exact ⟨h _,h _,h _⟩
  have hh := hnear he
  rw [cell_recover hN hp,cell_recover hN (show (x,0)∈domain from ⟨hx,hx1,le_rfl⟩)] at hh
  exact hdist.not_gt hh

def logDensity (N : ℕ) (k : Fin (N+1)) (p : ℝ×ℝ) : ℝ := log (mass N p k)
def law (N : ℕ) (p : ℝ×ℝ) : Measure (Fin (N+1)) :=
  Measure.sum (fun k : Fin (N+1) ↦ ENNReal.ofReal (mass N p k) • Measure.dirac k)

theorem probability {N : ℕ} {p : ℝ×ℝ} (hp : p∈domain) : IsProbabilityMeasure (law N p) := by
  have h := hasSum_fintype (mass N p)
  rw [normalized hp] at h
  exact h.isProbabilityMeasure_sum_dirac (fun k ↦ (mass_pos hp k).le)

theorem integral_eq_sum {N : ℕ} {p : ℝ×ℝ} (hp : p∈domain) (f : Fin (N+1)→ℝ) :
    (∫ k,f k ∂law N p)=∑ k,mass N p k*f k := by
  unfold law
  rw [integral_sum_dirac_eq_tsum (fun _ ↦ ENNReal.ofReal_ne_top)]
  · rw [tsum_fintype]
    simp only [ENNReal.toReal_ofReal (mass_pos hp _).le,smul_eq_mul]
  · exact (hasSum_fintype _).summable

theorem consistent_restricted {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (law N (x,0))) (m : EstimatorSequence Ω (ℝ×ℝ))
    {D : Set (ℝ×ℝ)} (hD : D⊆domain) (hpt : (x,0)∈D)
    (hm : MaximizesInProbability s (logDensity N) D m) :
    Consistent P m.estimate (x,0) := by
  have hp : (x,0)∈domain := ⟨hx,hx1,le_rfl⟩
  letI := probability (N:=N) hp
  have hmass (q : ℝ×ℝ) (hq : q∈domain) (k : Fin (N+1)) :
      FiniteCommon.mass (logDensity N) q k=mass N q k := exp_log (mass_pos hq k)
  have hn (q : ℝ×ℝ) (hq : q∈domain) :
      ∑ k,FiniteCommon.mass (logDensity N) q k=1 := by simp_rw [hmass q hq]; exact normalized hq
  have hI : (∑ k, FiniteCommon.mass (logDensity N) (x,0) k * logDensity N k (x,0))=
      ∫ k, logDensity N k (x,0) ∂law N (x,0) := by rw [integral_eq_sum hp]; simp_rw [hmass _ hp]
  have hF (k : Fin (N+1)) :
      (∫ j, (if j=k then (1:ℝ) else 0) ∂law N (x,0))=FiniteCommon.mass (logDensity N) (x,0) k := by
    rw [integral_eq_sum hp,hmass _ hp]
    simp
  have hfit : Tendsto (fun n ↦ P {ω | ¬(m.estimate n ω∈domain ∧
      meanGap s (logDensity N) (x,0) n ω (m.estimate n ω)≤0)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hh
    apply hw
    refine ⟨hD hh.1,?_⟩
    have h := mul_le_mul_of_nonneg_left (hh.2 hpt) (by positivity : 0≤(n:ℝ)⁻¹)
    unfold meanGap empiricalMean sampleLogLikelihood at *
    simp only [smul_eq_mul]
    linarith
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨d,hd,hsep⟩ := mass_separation hN hx hx1 hε
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P:=P) (Finset.univ : Finset (Fin (N+1)))
    (fun j ↦ {q | q∈domain ∧ d≤|mass N q j-mass N (x,0) j|})
    (fun j _ ↦ by
      obtain ⟨δ,hδ,h⟩ := FiniteCommon.excludes_mass s hn hp (BetaBinomialHeld.finite_integrable _)
        hI hF j hd
      exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,by simpa only [hmass _ hq.1,hmass _ hp] using hq.2⟩) le_rfl⟩)
  obtain ⟨G,hG,hgood⟩ := hE
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hG.add hfit) (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t:=(G n)ᶜ ∪ {ω | ¬(m.estimate n ω∈domain ∧
    meanGap s (logDensity N) (x,0) n ω (m.estimate n ω)≤0)}) ?_).trans (measure_union_le _ _)
  intro ω hω
  by_contra hh
  simp only [mem_union,mem_compl_iff,mem_ofPred_eq,not_or,not_not] at hh
  have hgoodfit : m.estimate n ω∈domain ∧ meanGap s (logDensity N) (x,0) n ω (m.estimate n ω)≤0 := by
    exact hh.2
  obtain ⟨j,hj⟩ := hsep _ hgoodfit.1 hω
  have h := hgood n ω hh.1 (m.estimate n ω)
    (mem_iUnion.mpr ⟨j,mem_iUnion.mpr ⟨Finset.mem_univ _,hgoodfit.1,hj⟩⟩)
  linarith [hgoodfit.2]

theorem consistent {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (law N (x,0))) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s (logDensity N) domain m) :
    Consistent P m.estimate (x,0) :=
  consistent_restricted hN hx hx1 s m Subset.rfl ⟨hx,hx1,le_rfl⟩ hm

end
end Asymptotics.BetaBinomialFaceRatios

namespace Asymptotics.BetaBinomialFaceRatios.Smooth
open Set Real Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix InnerProductSpace
open scoped InnerProductSpace Matrix
noncomputable section

abbrev Parameter := EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 2)

def rising (n : ℕ) (x t : ℝ) : ℝ := ∏ j ∈ Finset.range n, (x+j*t)

theorem rising_zero (n : ℕ) (x : ℝ) : rising n x 0=x^n := by
  simp [rising]

theorem rising_scale (n : ℕ) (x t : ℝ) (ht : t≠0) :
    rising n x t=t^n*BetaBinomialHeld.rising n (x/t) := by
  unfold rising BetaBinomialHeld.rising
  have h : (∏ _j∈Finset.range n,t)=t^n := by simp
  rw [← h,← Finset.prod_mul_distrib]
  apply Finset.prod_congr rfl
  intro j hj
  field_simp

def domain (N : ℕ) : Set Parameter :=
  {p | ∀ j∈Finset.range N, 0<p 0+j*p 1 ∧ 0<1-p 0+j*p 1 ∧ 0<1+j*p 1}

theorem domain_open (N : ℕ) : IsOpen (domain N) := by
  unfold domain
  rw [show {p : Parameter | ∀ j∈Finset.range N,
    0<p 0+j*p 1 ∧ 0<1-p 0+j*p 1 ∧ 0<1+j*p 1} =
    ⋂ j∈Finset.range N, {p : Parameter | 0<p 0+j*p 1 ∧ 0<1-p 0+j*p 1 ∧ 0<1+j*p 1} by ext; simp]
  apply isOpen_biInter_finset
  intro j hj
  exact (isOpen_lt continuous_const (show Continuous (fun p : Parameter ↦ p 0+(j:ℝ)*p 1) by fun_prop)).inter
    ((isOpen_lt continuous_const (show Continuous (fun p : Parameter ↦ 1-p 0+(j:ℝ)*p 1) by fun_prop)).inter
      (isOpen_lt continuous_const (show Continuous (fun p : Parameter ↦ 1+(j:ℝ)*p 1) by fun_prop)))

def mass (N : ℕ) (p : Parameter) (k : Fin (N+1)) : ℝ :=
  (N.choose k.val:ℝ)*(rising k.val (p 0) (p 1)*rising (N-k.val) (1-p 0) (p 1))/rising N 1 (p 1)

theorem rising_pos (n : ℕ) {x t : ℝ} (hp : ∀j∈Finset.range n,0<x+j*t) :
    0<rising n x t := Finset.prod_pos hp

theorem mass_pos {N : ℕ} {p : Parameter} (hp : p∈domain N) (k : Fin (N+1)) :
    0<mass N p k := by
  apply div_pos
  · apply mul_pos (Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt)))
    apply mul_pos <;> apply rising_pos <;> intro j hj
    · exact (hp j (Finset.mem_range.mpr (by have := k.isLt; have := Finset.mem_range.mp hj; omega))).1
    · exact (hp j (Finset.mem_range.mpr (by have := Finset.mem_range.mp hj; omega))).2.1
  · exact rising_pos _ fun j hj ↦ (hp j hj).2.2

theorem normalized {N : ℕ} {p : Parameter} (hp : p∈domain N) :
    ∑ k : Fin (N+1),mass N p k=1 := by
  by_cases ht : p 1=0
  · simp only [mass,ht,rising_zero,one_pow,div_one]
    rw [Fin.sum_univ_eq_sum_range (fun k ↦ (N.choose k:ℝ)*(p 0^k*(1-p 0)^(N-k))) (N+1)]
    have h := add_pow (p 0) (1-p 0) N
    rw [show p 0+(1-p 0)=1 by ring,one_pow] at h
    calc
      _ = ∑ k∈Finset.range (N+1),p 0^k*(1-p 0)^(N-k)*(N.choose k:ℝ) := by
        apply Finset.sum_congr rfl
        intro k hk
        ring
      _ = 1 := h.symm
  · have he (k : Fin (N+1)) :
      mass N p k= (N.choose k.val:ℝ)*(BetaBinomialHeld.rising k.val (p 0/p 1)*
        BetaBinomialHeld.rising (N-k.val) ((1-p 0)/p 1))/BetaBinomialHeld.rising N (1/p 1) := by
      unfold mass
      simp_rw [rising_scale _ _ _ ht]
      have he : (N.choose k.val:ℝ)*(p 1^k.val*BetaBinomialHeld.rising k.val (p 0/p 1)*
          (p 1^(N-k.val)*BetaBinomialHeld.rising (N-k.val) ((1-p 0)/p 1))) =
          (p 1^k.val*p 1^(N-k.val))*((N.choose k.val:ℝ)*(BetaBinomialHeld.rising k.val (p 0/p 1)*
            BetaBinomialHeld.rising (N-k.val) ((1-p 0)/p 1))) := by ring
      rw [he,← pow_add,Nat.add_sub_of_le (Nat.lt_succ_iff.mp k.isLt)]
      exact mul_div_mul_left _ _ (pow_ne_zero _ ht)
    simp_rw [he]
    have hsum := UnivariateML.Base8bBBinom.rising_convolution N (p 0/p 1) ((1-p 0)/p 1)
    rw [Finset.Nat.sum_antidiagonal_eq_sum_range_succ
      (fun i j ↦ (N.choose i:ℝ)*(UnivariateML.Base8bBBinom.rising i (p 0/p 1)*
        UnivariateML.Base8bBBinom.rising j ((1-p 0)/p 1)))] at hsum
    change (∑ k∈Finset.range (N+1), (N.choose k:ℝ)*
      (BetaBinomialHeld.rising k (p 0/p 1)*BetaBinomialHeld.rising (N-k) ((1-p 0)/p 1))) =
      BetaBinomialHeld.rising N (p 0/p 1+(1-p 0)/p 1) at hsum
    rw [show p 0/p 1+(1-p 0)/p 1=1/p 1 by ring] at hsum
    rw [← Finset.sum_div,Fin.sum_univ_eq_sum_range
      (fun k ↦ (N.choose k:ℝ)*(BetaBinomialHeld.rising k (p 0/p 1)*
        BetaBinomialHeld.rising (N-k) ((1-p 0)/p 1))) (N+1),hsum]
    have hden : BetaBinomialHeld.rising N (1/p 1)≠0 := by
      have h := rising_pos N (x:=1) (t:=p 1) fun j hj ↦ (hp j hj).2.2
      rw [rising_scale _ _ _ ht] at h
      exact (mul_ne_zero_iff.mp h.ne').2
    exact div_self hden

def law (N : ℕ) (p : Parameter) : Measure (Fin (N+1)) :=
  Measure.sum (fun k : Fin (N+1) ↦ ENNReal.ofReal (mass N p k) • Measure.dirac k)

theorem law_probability {N : ℕ} {p : Parameter} (hp : p∈domain N) : IsProbabilityMeasure (law N p) := by
  have h := hasSum_fintype (mass N p)
  rw [normalized hp] at h
  exact h.isProbabilityMeasure_sum_dirac (fun k ↦ (mass_pos hp k).le)

theorem singleton {N : ℕ} {p : Parameter} (hp : p∈domain N) (k : Fin (N+1)) :
    (law N p).real {k}=mass N p k := by
  rw [law,measureReal_def,Measure.sum_smul_dirac_singleton,ENNReal.toReal_ofReal (mass_pos hp k).le]

def logDensity (N : ℕ) (k : Fin (N+1)) (p : Parameter) : ℝ := Real.log (mass N p k)

theorem mass_analytic {N : ℕ} {p : Parameter} (hp : p∈domain N) (k : Fin (N+1)) :
    AnalyticAt ℝ (fun q ↦ mass N q k) p := by
  have h (n : ℕ) (f : Parameter→ℝ) (hf : AnalyticAt ℝ f p) :
      AnalyticAt ℝ (fun q ↦ rising n (f q) (q 1)) p := by
    induction n with
    | zero => simpa [rising] using analyticAt_const
    | succ n ih =>
      simp only [rising,Finset.prod_range_succ]
      exact ih.mul (hf.add (analyticAt_const.mul ((pr 1).analyticAt p)))
  have h0 : AnalyticAt ℝ (fun q : Parameter ↦ q 0) p := (pr 0).analyticAt p
  have h1 : AnalyticAt ℝ (fun q : Parameter ↦ 1-q 0) p := analyticAt_const.sub h0
  unfold mass
  exact (analyticAt_const.mul ((h _ _ h0).mul (h _ _ h1))).div (h _ _ analyticAt_const)
    (rising_pos N (fun j hj ↦ (hp j hj).2.2)).ne'

def interior {N : ℕ} (p : Parameter) (hp : p∈domain N) : InteriorPoint Parameter :=
  ⟨domain N,domain_open N,p,hp⟩
theorem logDensity_analytic {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (k : Fin (N+1)) :
    AnalyticAt ℝ (logDensity N k) p :=
  (analyticAt_log (mass_pos hp k)).comp (f := fun q : Parameter ↦ mass N q k) (x := p) (mass_analytic hp k)

noncomputable def score (N : ℕ) (k : Fin (N+1)) (p : Parameter) : Parameter :=
  gradient (logDensity N k) p
noncomputable def hessian (N : ℕ) (k : Fin (N+1)) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  fderiv ℝ (score N k) p

theorem logDensity_deriv {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (k : Fin (N+1)) :
    HasFDerivAt (logDensity N k) (innerSL ℝ (score N k p)) p := by
  have h := (logDensity_analytic hp k).differentiableAt.hasFDerivAt
  convert h using 1
  ext v
  change toDual ℝ Parameter ((toDual ℝ Parameter).symm (fderiv ℝ (logDensity N k) p)) v = _
  rw [LinearIsometryEquiv.apply_symm_apply]

theorem score_analytic {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (k : Fin (N+1)) :
    AnalyticAt ℝ (score N k) p :=
  ((toDual ℝ Parameter).symm.toContinuousLinearEquiv.analyticAt _).comp (logDensity_analytic hp k).fderiv

theorem score_deriv {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (k : Fin (N+1)) :
    HasFDerivAt (score N k) (hessian N k p) p :=
  (score_analytic hp k).differentiableAt.hasFDerivAt

theorem hessian_continuousOn {N : ℕ} (k : Fin (N+1)) : ContinuousOn (hessian N k) (domain N) :=
  fun _ hp ↦ (score_analytic hp k).fderiv.continuousAt.continuousWithinAt

theorem finite_integrable {N : ℕ} {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E] {ν : Measure (Fin (N+1))}
    [IsFiniteMeasure ν] (f : Fin (N+1) → E) : Integrable f ν := by
  apply (integrable_const (∑ k, ‖f k‖)).mono'
  · exact Measurable.of_discrete.aestronglyMeasurable
  · exact ae_of_all _ fun k ↦ Finset.single_le_sum (fun j _ ↦ norm_nonneg (f j)) (Finset.mem_univ k)

theorem localLikelihood_exists {N : ℕ} {p : Parameter} (hp : p ∈ domain N) :
    Nonempty (LocalLikelihood (ν := law N p) (interior p hp) (logDensity N) (score N) (hessian N)) := by
  letI := law_probability (N := N) hp
  obtain ⟨R,hR,hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp ((domain_open N).mem_nhds hp)
  have hbound (k : Fin (N+1)) : ∃ C : ℝ, ∀ q ∈ Metric.closedBall p R, ‖hessian N k q‖ ≤ C := by
    obtain ⟨C,hC⟩ := (isCompact_closedBall p R).bddAbove_image ((hessian_continuousOn k).mono hsub).norm
    exact ⟨C,fun q hq ↦ hC ⟨q,hq,rfl⟩⟩
  choose C hC using hbound
  exact ⟨⟨R,hR,hsub,fun k q hq ↦ logDensity_deriv (hsub hq) k,
    fun k q hq ↦ score_deriv (hsub hq) k,fun k ↦ (hessian_continuousOn k).mono hsub,
    fun _ _ ↦ Measurable.of_discrete,C,finite_integrable C,fun k q hq ↦ hC k q hq⟩⟩


theorem integral_eq_sum {N : ℕ} {p : Parameter} (hp : p ∈ domain N)
    {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E]
    (f : Fin (N+1) → E) :
    (∫ k, f k ∂law N p) = ∑ k, mass N p k • f k := by
  unfold law
  rw [integral_sum_dirac_eq_tsum (fun _ ↦ ENNReal.ofReal_ne_top)]
  · rw [tsum_fintype]
    simp only [ENNReal.toReal_ofReal (mass_pos hp _).le]
  · exact (hasSum_fintype _).summable

theorem mass_deriv {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (k : Fin (N+1)) :
    HasFDerivAt (fun q ↦ mass N q k) (mass N p k • innerSL ℝ (score N k p)) p := by
  have he : (fun q ↦ Real.exp (logDensity N k q)) =ᶠ[𝓝 p] fun q ↦ mass N q k := by
    filter_upwards [(domain_open N).mem_nhds hp] with q hq
    exact Real.exp_log (mass_pos hq k)
  have h := (logDensity_deriv hp k).exp
  unfold logDensity at h
  rw [Real.exp_log (mass_pos hp k)] at h
  exact h.congr_of_eventuallyEq he.symm

theorem score_center {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (v : Parameter) :
    (∫ k, ⟪score N k p,v⟫_ℝ ∂law N p) = 0 := by
  have h := HasFDerivAt.fun_sum (u := Finset.univ) fun k (_ : k ∈ (Finset.univ : Finset (Fin (N+1)))) ↦
    mass_deriv hp k
  have he : (fun q ↦ ∑ k : Fin (N+1), mass N q k) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) :=
    (show ∀ᶠ q in 𝓝 p, q ∈ domain N from (domain_open N).mem_nhds hp).mono fun q hq ↦ normalized hq
  have hz := (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)
  have hv := congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f v) hz
  rw [integral_eq_sum hp]
  simpa [ContinuousLinearMap.sum_apply,smul_apply] using hv

theorem score_coord_center {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (i : Fin 2) :
    (∫ k, score N k p i ∂law N p) = 0 := by
  let v : Parameter := EuclideanSpace.single i 1
  have h := score_center (N := N) hp v
  have he (k : Fin (N+1)) : ⟪score N k p,v⟫_ℝ = score N k p i := by
    simp [v,EuclideanSpace.inner_single_right]
  simpa only [he] using h

theorem score_sum_zero {N : ℕ} {p : Parameter} (hp : p ∈ domain N) :
    (∑ k : Fin (N+1), mass N p k • score N k p) = 0 := by
  ext i
  have h := score_coord_center (N := N) hp i
  rw [integral_eq_sum hp] at h
  change pr i (∑ k : Fin (N+1), mass N p k • score N k p) = 0
  rw [map_sum]
  exact h

theorem weighted_score_deriv {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (k : Fin (N+1)) :
    HasFDerivAt (fun q ↦ mass N q k • score N k q)
       (mass N p k • hessian N k p +
          (mass N p k • innerSL ℝ (score N k p)).smulRight (score N k p)) p := by
  have h := (mass_deriv hp k).smul (score_deriv hp k)
  exact h

theorem weighted_sum_deriv_zero {N : ℕ} {p : Parameter} (hp : p ∈ domain N) :
    (∑ k : Fin (N+1), (mass N p k • hessian N k p +
          (mass N p k • innerSL ℝ (score N k p)).smulRight (score N k p))) = 0 := by
  have h := HasFDerivAt.fun_sum (u := Finset.univ) fun k (_ : k ∈ (Finset.univ : Finset (Fin (N+1)))) ↦
    weighted_score_deriv hp k
  have he : (fun q ↦ ∑ k : Fin (N+1), mass N q k • score N k q) =ᶠ[𝓝 p] fun _ ↦ (0:Parameter) :=
    (show ∀ᶠ q in 𝓝 p, q ∈ domain N from (domain_open N).mem_nhds hp).mono fun q hq ↦ score_sum_zero hq
  exact (h.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

noncomputable def information (N : ℕ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun k ↦ score N k p i,fun k ↦ score N k p j;law N p]

theorem score_memLp {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (i : Fin 2) :
    MemLp (fun k ↦ score N k p i) 2 (law N p) := by
  letI := law_probability (N := N) hp
  exact (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
    (finite_integrable _)

theorem score_projection_memLp {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (v : Parameter) :
    MemLp (fun k ↦ ⟪score N k p,v⟫_ℝ) 2 (law N p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

theorem score_variance {N : ℕ} {p : Parameter} (hp : p ∈ domain N) (v : Parameter) :
    Var[fun k ↦ ⟪score N k p,v⟫_ℝ;law N p] = ⟪op (information N p) v,v⟫_ℝ := by
  letI := law_probability (N := N) hp
  have h := score_memLp (N := N) hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information N p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i)) (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring




def adjusted (N : ℕ) (p : Parameter) (k : Fin (N+1)) :=
  mass N p k/(N.choose k.val:ℝ)

theorem adjusted_eq {N : ℕ} {p : Parameter} (k : Fin (N+1)) :
    adjusted N p k = rising k.val (p 0) (p 1)*rising (N-k.val) (1-p 0) (p 1)/rising N 1 (p 1) := by
  unfold adjusted mass
  field_simp [show (N.choose k.val:ℝ)≠0 from (Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt))).ne']

theorem adjusted_pos {N : ℕ} {p : Parameter} (hp : p∈domain N) (k : Fin (N+1)) :
    0<adjusted N p k :=
  div_pos (mass_pos hp k) (Nat.cast_pos.mpr (Nat.choose_pos (Nat.lt_succ_iff.mp k.isLt)))

open BetaBinomialHeld (zeroCell oneCell twoCell)

theorem ratios {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p∈domain N) :
    adjusted N p (oneCell N hN)/adjusted N p (zeroCell N)=
      ratio0 N (p 0) (p 1) ∧
    adjusted N p (twoCell N hN)/adjusted N p (oneCell N hN)=
      ratio1 N (p 0) (p 1) := by
  have hR (n : ℕ) (hn : n≤N) : 0<rising n (1-p 0) (p 1) :=
    rising_pos _ fun j hj ↦ (hp j (Finset.mem_range.mpr ((Finset.mem_range.mp hj).trans_le hn))).2.1
  have hD : 0<rising N 1 (p 1) := rising_pos _ fun j hj ↦ (hp j hj).2.2
  have h0 : 0<p 0 := by simpa using (hp 0 (Finset.mem_range.mpr (by omega))).1
  have h1 : 0<1-p 0+((N:ℝ)-1)*p 1 := by
    have h := (hp (N-1) (Finset.mem_range.mpr (by omega))).2.1
    rw [Nat.cast_sub (by omega : 1≤N)] at h
    simpa using h
  have h2 : 0<1-p 0+((N:ℝ)-2)*p 1 := by
    have h := (hp (N-2) (Finset.mem_range.mpr (by omega))).2.1
    rw [Nat.cast_sub hN] at h
    simpa using h
  have hR1 : rising N (1-p 0) (p 1) =
      rising (N-1) (1-p 0) (p 1)*(1-p 0+((N:ℝ)-1)*p 1) := by
    conv_lhs => rw [show N=N-1+1 by omega]
    simp only [rising,Finset.prod_range_succ,Nat.cast_sub (by omega : 1≤N),Nat.cast_one]
  have hR2 : rising (N-1) (1-p 0) (p 1)=
      rising (N-2) (1-p 0) (p 1)*(1-p 0+((N:ℝ)-2)*p 1) := by
    conv_lhs => rw [show N-1=N-2+1 by omega]
    simp only [rising,Finset.prod_range_succ,Nat.cast_sub hN,Nat.cast_ofNat]
  simp only [adjusted_eq]
  change (rising 1 (p 0) (p 1)*rising (N-1) (1-p 0) (p 1)/rising N 1 (p 1))/
    (rising 0 (p 0) (p 1)*rising N (1-p 0) (p 1)/rising N 1 (p 1))= _ ∧
    (rising 2 (p 0) (p 1)*rising (N-2) (1-p 0) (p 1)/rising N 1 (p 1))/
    (rising 1 (p 0) (p 1)*rising (N-1) (1-p 0) (p 1)/rising N 1 (p 1))=_
  have e0 : rising 0 (p 0) (p 1)=1 := by simp [rising]
  have e1 : rising 1 (p 0) (p 1)=p 0 := by simp [rising]
  have e2 : rising 2 (p 0) (p 1)=p 0*(p 0+p 1) := by simp [rising,Finset.prod_range_succ]
  rw [e0,e1,e2,hR1]
  constructor
  · unfold ratio0
    field_simp [(hR (N-1) (by omega)).ne',h1.ne',hD.ne']
  · rw [hR2]
    unfold ratio1
    field_simp [(hR (N-2) (by omega)).ne',h2.ne',h0.ne',hD.ne']

theorem line_deriv (p v : Parameter) : HasDerivAt (fun t : ℝ ↦ p+t • v) v 0 := by
  simpa using (((hasDerivAt_id (0:ℝ)).smul_const v).const_add p)

theorem ratio_score_deriv_zero {N : ℕ} {p : Parameter} (hp : p ∈ domain N)
    {v : Parameter} {c : ℝ} (h : ∀ k : Fin (N+1), ⟪score N k p,v⟫_ℝ = c)
    (i j : Fin (N+1)) :
    deriv (fun t : ℝ ↦ adjusted N (p+t • v) i / adjusted N (p+t • v) j) 0 = 0 := by
  have hi : (N.choose i.val:ℝ) ≠ 0 := by exact_mod_cast (Nat.choose_pos (Nat.lt_succ_iff.mp i.isLt)).ne'
  have hj : (N.choose j.val:ℝ) ≠ 0 := by exact_mod_cast (Nat.choose_pos (Nat.lt_succ_iff.mp j.isLt)).ne'
  have hline : p+(0:ℝ) • v=p := by simp
  have hdi := ((mass_deriv hp i).comp_hasDerivAt_of_eq 0 (line_deriv p v) hline.symm).div_const (N.choose i.val:ℝ)
  have hdj := ((mass_deriv hp j).comp_hasDerivAt_of_eq 0 (line_deriv p v) hline.symm).div_const (N.choose j.val:ℝ)
  have hden : mass N (p+(0:ℝ) • v) j/(N.choose j.val:ℝ) ≠ 0 := by
    rw [hline]
    exact (adjusted_pos hp j).ne'
  have h' := hdi.div hdj hden
  have hd : HasDerivAt (fun t : ℝ ↦ adjusted N (p+t • v) i / adjusted N (p+t • v) j) _ 0 := h'
  rw [hd.deriv]
  simp only [Function.comp_apply,hline,smul_apply,h i,h j,smul_eq_mul]
  field_simp [hi,hj,(mass_pos hp j).ne']
  change mass N p i * (N.choose j.val:ℝ) * (⟪score N i p,v⟫_ℝ - ⟪score N j p,v⟫_ℝ) = _
  rw [h i,h j]
  ring


theorem score_projection_constant {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p∈domain N)
    (ht : p 1=0) {v : Parameter} {c : ℝ}
    (h : ∀ k : Fin (N+1), ⟪score N k p,v⟫_ℝ=c) : v=0 := by
  have hp0 : 0<p 0 := by simpa using (hp 0 (Finset.mem_range.mpr (by omega))).1
  have hp1 : 0<1-p 0 := by simpa using (hp 0 (Finset.mem_range.mpr (by omega))).2.1
  have hnear : ∀ᶠ t : ℝ in 𝓝 0, p+t • v ∈ domain N := by
    exact (line_deriv p v).continuousAt (by simpa using (domain_open N).mem_nhds hp)
  have hR1 : (fun t : ℝ ↦ adjusted N (p+t • v) (oneCell N hN)/adjusted N (p+t • v) (zeroCell N)) =ᶠ[𝓝 0]
    fun t ↦ (p 0+t*v 0)/(1-(p 0+t*v 0)+((N:ℝ)-1)*(t*v 1)) := by
      filter_upwards [hnear] with t hq
      simpa [ratio0,PiLp.add_apply,PiLp.smul_apply,ht] using (ratios hN hq).1
  have hR2 : (fun t : ℝ ↦ adjusted N (p+t • v) (twoCell N hN)/adjusted N (p+t • v) (oneCell N hN)) =ᶠ[𝓝 0]
    fun t ↦ (p 0+t*v 0+t*v 1)/(1-(p 0+t*v 0)+((N:ℝ)-2)*(t*v 1)) := by
      filter_upwards [hnear] with t hq
      simpa [ratio1,PiLp.add_apply,PiLp.smul_apply,ht] using (ratios hN hq).2
  have h1 := ratio_score_deriv_zero hp h (oneCell N hN) (zeroCell N)
  have h2 := ratio_score_deriv_zero hp h (twoCell N hN) (oneCell N hN)
  rw [hR1.deriv_eq] at h1
  rw [hR2.deriv_eq] at h2
  have hd0 := ((hasDerivAt_id (0:ℝ)).mul_const (v 0)).const_add (p 0)
  have hd1 := (hasDerivAt_id (0:ℝ)).mul_const (v 1)
  have hr1 := hd0.div ((hd0.const_sub 1).add (hd1.const_mul ((N:ℝ)-1))) (by simpa using hp1.ne')
  have hr2 := (hd0.add hd1).div ((hd0.const_sub 1).add (hd1.const_mul ((N:ℝ)-2))) (by simpa using hp1.ne')
  have H1 : HasDerivAt (fun t : ℝ ↦ (p 0+t*v 0)/(1-(p 0+t*v 0)+((N:ℝ)-1)*(t*v 1))) _ 0 := hr1
  have H2 : HasDerivAt (fun t : ℝ ↦ (p 0+t*v 0+t*v 1)/(1-(p 0+t*v 0)+((N:ℝ)-2)*(t*v 1))) _ 0 := hr2
  rw [H1.deriv] at h1
  rw [H2.deriv] at h2
  simp only [Pi.add_apply,id_eq,zero_mul,add_zero,one_mul,mul_zero] at h1 h2
  have h1' := (div_eq_zero_iff.mp h1).resolve_right (pow_ne_zero _ hp1.ne')
  have h2' := (div_eq_zero_iff.mp h2).resolve_right (pow_ne_zero _ hp1.ne')
  have hz : v 1=0 := by nlinarith only [h1',h2']
  have hz0 : v 0=0 := by rw [hz] at h1'; nlinarith
  ext i
  fin_cases i <;> assumption


theorem information_posDef {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain N) (ht : p 1=0) :
    (information N p).PosDef := by
  letI := law_probability (N := N) hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun k ↦ ⟪score N k p,v⟫_ℝ;law N p] by
    rw [score_variance hp v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : Fin (N+1)) : ⟪score N k p,v⟫_ℝ = ∫ x, ⟪score N x p,v⟫_ℝ ∂law N p := by
    apply he
    intro hz
    have hh := singleton hp k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (mass_pos hp k).ne' hh.symm
  exact hx (congrArg WithLp.ofLp (score_projection_constant hN hp ht h))

theorem scoreMoments {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain N) (ht : p 1=0) :
    ScoreMoments (law N p) (fun k ↦ score N k p) (information N p) := by
  letI := law_probability (N := N) hp
  exact ⟨information_posDef hN hp ht,Measurable.of_discrete,score_projection_memLp hp,score_center hp,score_variance hp⟩

theorem mean_hessian {N : ℕ} {p : Parameter} (hp : p ∈ domain N) :
    (∫ k, hessian N k p ∂law N p) = -op (information N p) := by
  letI := law_probability (N := N) hp
  rw [integral_eq_sum hp]
  apply ContinuousLinearMap.ext
  intro v
  ext i
  have h := congrArg (fun f : Parameter →L[ℝ] Parameter ↦ pr i (f v)) (weighted_sum_deriv_zero (N := N) hp)
  simp only [ContinuousLinearMap.sum_apply,map_sum,add_apply,map_add,smul_apply,map_smul,
    ContinuousLinearMap.smulRight_apply,ContinuousLinearMap.zero_apply,map_zero,smul_eq_mul] at h
  have hc (i j : Fin 2) : information N p i j = ∑ k : Fin (N+1),
      mass N p k*(score N k p i*score N k p j) := by
    unfold information
    rw [covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
      score_coord_center hp i,score_coord_center hp j,zero_mul,sub_zero,integral_eq_sum hp]
    rfl
  have hsum (j : Fin 2) :
      (∑ k : Fin (N+1), mass N p k*(score N k p i*score N k p j)*v j) =
      information N p i j*v j := by rw [← Finset.sum_mul,hc]
  have H (j : Fin (N+1)) :
      mass N p j*⟪score N j p,v⟫_ℝ*score N j p i =
      mass N p j*(score N j p i*score N j p 0)*v 0+
      mass N p j*(score N j p i*score N j p 1)*v 1 := by
    simp [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two]
    ring
  change (∑ k : Fin (N+1), (mass N p k*(hessian N k p v) i +
      mass N p k*⟪score N k p,v⟫_ℝ*score N k p i)) = 0 at h
  simp_rw [H,Finset.sum_add_distrib] at h
  rw [hsum 0,hsum 1] at h
  change pr i ((∑ k : Fin (N+1), mass N p k • hessian N k p) v) = _
  rw [ContinuousLinearMap.sum_apply,map_sum]
  simp only [smul_apply,map_smul,smul_eq_mul]
  rw [show ((-op (information N p)) v) i = -((op (information N p)) v) i by rfl,
    show ((op (information N p)) v) i = ((information N p)*ᵥv.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]
  linarith



open Face FaceHessianCommon

def pair (p : Parameter) : ℝ×ℝ := (p 0,p 1)
def unpair (p : ℝ×ℝ) : Parameter := WithLp.toLp 2 ![p.1,p.2]

theorem pair_unpair (p : ℝ×ℝ) : pair (unpair p)=p := rfl
theorem unpair_pair (p : Parameter) : unpair (pair p)=p := by
  ext i
  fin_cases i <;> rfl

theorem pair_measurable : Measurable pair := by unfold pair; fun_prop

def unpairCLM : (ℝ×ℝ) →L[ℝ] Parameter :=
  ({ toFun := unpair
     map_add' := by intro x y; ext i; fin_cases i <;> rfl
     map_smul' := by intro c x; ext i; fin_cases i <;> rfl } :
      (ℝ×ℝ) →ₗ[ℝ] Parameter).toContinuousLinearMap

theorem unpairCLM_apply (p : ℝ×ℝ) : unpairCLM p=unpair p := rfl

def alternative : Set Parameter := {p | pair p∈BetaBinomialFaceRatios.domain}
def null : Set Parameter := alternative ∩ coordinateNull 1

theorem alternative_convex : Convex ℝ alternative := by
  intro x hx y hy a b ha hb hab
  change 0<x 0 ∧ x 0<1 ∧ 0≤x 1 at hx
  change 0<y 0 ∧ y 0<1 ∧ 0≤y 1 at hy
  change 0<a*x 0+b*y 0 ∧ a*x 0+b*y 0<1 ∧ 0≤a*x 1+b*y 1
  refine ⟨?_,?_,add_nonneg (mul_nonneg ha hx.2.2) (mul_nonneg hb hy.2.2)⟩
  · rcases ha.eq_or_lt with h | h
    · have hb' : 0<b := by linarith
      exact add_pos_of_nonneg_of_pos (mul_nonneg ha hx.1.le) (mul_pos hb' hy.1)
    · exact add_pos_of_pos_of_nonneg (mul_pos h hx.1) (mul_nonneg hb hy.1.le)
  · rcases ha.eq_or_lt with h | h
    · have hb' : 0<b := by linarith
      nlinarith [mul_pos hb' (sub_pos.mpr hy.2.1), mul_nonneg ha (sub_nonneg.mpr hx.2.1.le)]
    · nlinarith [mul_pos h (sub_pos.mpr hx.2.1),mul_nonneg hb (sub_nonneg.mpr hy.2.1.le)]

theorem null_convex : Convex ℝ null := alternative_convex.inter (coordinateNull_convex 1)

theorem alternative_sub (N : ℕ) : alternative⊆domain N := by
  intro p hp j hj
  have h0 : 0<p 0 := hp.1
  have h1 : 0<1-p 0 := sub_pos.mpr hp.2.1
  have ht : 0≤p 1 := hp.2.2
  exact ⟨by positivity,by positivity,by positivity⟩

theorem mass_eq_pair {N : ℕ} {p : Parameter} (hp : p∈alternative) (k : Fin (N+1)) :
    mass N p k = BetaBinomialFaceRatios.mass N (pair p) k := by
  by_cases ht : p 1=0
  · unfold mass BetaBinomialFaceRatios.mass
    change _ = if p 1=0 then _ else _
    simp [ht,rising_zero,pair]
    ring
  · unfold mass BetaBinomialFaceRatios.mass BetaBinomialFaceRatios.shape BetaBinomialHeld.mass
    change _ = if p 1=0 then _ else
      (N.choose k.val:ℝ)*(BetaBinomialHeld.rising k.val (p 0/p 1)*
        BetaBinomialHeld.rising (N-k.val) ((1-p 0)/p 1))/BetaBinomialHeld.rising N (p 0/p 1+(1-p 0)/p 1)
    rw [ite_eq_right ht,show p 0/p 1+(1-p 0)/p 1=1/p 1 by ring]
    simp_rw [rising_scale _ _ _ ht]
    have he : (N.choose k.val:ℝ)*(p 1^k.val*BetaBinomialHeld.rising k.val (p 0/p 1)*
          (p 1^(N-k.val)*BetaBinomialHeld.rising (N-k.val) ((1-p 0)/p 1))) =
          (p 1^k.val*p 1^(N-k.val))*((N.choose k.val:ℝ)*(BetaBinomialHeld.rising k.val (p 0/p 1)*
            BetaBinomialHeld.rising (N-k.val) ((1-p 0)/p 1))) := by ring
    rw [he,← pow_add,Nat.add_sub_of_le (Nat.lt_succ_iff.mp k.isLt)]
    exact mul_div_mul_left _ _ (pow_ne_zero _ ht)

theorem law_eq_pair {N : ℕ} {p : Parameter} (hp : p∈alternative) :
    law N p=BetaBinomialFaceRatios.law N (pair p) := by
  unfold law BetaBinomialFaceRatios.law
  simp_rw [mass_eq_pair hp]

def truth (x : ℝ) : Parameter := unpair (x,0)

theorem truth_alt {x : ℝ} (hx : 0<x) (hx1 : x<1) : truth x∈alternative :=
  ⟨hx,hx1,le_rfl⟩
theorem truth_null {x : ℝ} (hx : 0<x) (hx1 : x<1) : truth x∈null :=
  ⟨truth_alt hx hx1,rfl⟩

theorem local_nuisance_eventually {x : ℝ} (hx : 0<x) (hx1 : x<1) (h : Parameter) :
    ∀ᶠ n in atTop, 0<localMap (truth x) n h 0 ∧ localMap (truth x) n h 0<1 := by
  have hi := tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hh : Tendsto (fun n : ℕ ↦ x+(sqrt (n:ℝ))⁻¹*h 0) atTop (𝓝 x) := by
    simpa using tendsto_const_nhds.add (hi.mul_const (h 0))
  filter_upwards [hh.eventually (Ioo_mem_nhds hx hx1),eventually_gt_atTop (0:ℕ)] with n hn hn0
  have he : truth x 0=x := rfl
  simpa only [localMap_apply,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul,scale_eq hn0,he] using hn

theorem alt_tangent {x : ℝ} (hx : 0<x) (hx1 : x<1) :
    tangent alternative (truth x)={h | 0≤⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ} := by
  apply Subset.antisymm
  · rw [← coordinateDomain_tangent (p:=truth x) 1 rfl]
    apply closure_mono
    exact iUnion_mono fun _ ↦ fun _ h ↦ h.2.2
  · intro h hh
    have hh1 : 0≤h 1 := by simpa only [mem_ofPred_eq,EuclideanSpace.basisFun_inner] using hh
    obtain ⟨n,hn⟩ := (local_nuisance_eventually hx hx1 h).exists
    refine subset_closure (mem_iUnion.mpr ⟨n,?_⟩)
    change 0<localMap (truth x) n h 0 ∧ localMap (truth x) n h 0<1 ∧
      0≤localMap (truth x) n h 1
    exact ⟨hn.1,hn.2,by
      change 0≤0+(scale n)⁻¹*h 1
      exact add_nonneg (by norm_num) (mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh1)⟩

theorem null_tangent {x : ℝ} (hx : 0<x) (hx1 : x<1) :
    tangent null (truth x)={h | ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0} := by
  apply Subset.antisymm
  · rw [← coordinateNull_tangent (p:=truth x) 1 rfl]
    apply closure_mono
    exact iUnion_mono fun _ ↦ fun _ h ↦ h.2
  · intro h hh
    have hh1 : h 1=0 := by simpa only [mem_ofPred_eq,EuclideanSpace.basisFun_inner] using hh
    obtain ⟨n,hn⟩ := (local_nuisance_eventually hx hx1 h).exists
    refine subset_closure (mem_iUnion.mpr ⟨n,?_⟩)
    change (0<localMap (truth x) n h 0 ∧ localMap (truth x) n h 0<1 ∧
      0≤localMap (truth x) n h 1) ∧ localMap (truth x) n h 1=0
    have he : localMap (truth x) n h 1=0 := by
      change 0+(scale n)⁻¹*h 1=0
      simp [hh1]
    exact ⟨⟨hn.1,hn.2,by rw [he]⟩,he⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent_restricted {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1)
    (s : IIDSample P (law N (truth x))) {D : Set Parameter} (hD : D⊆alternative) (hpt : truth x∈D)
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability s (logDensity N) D m) :
    Consistent P m.estimate (truth x) := by
  let s' : IIDSample P (BetaBinomialFaceRatios.law N (x,0)) :=
    ⟨s.obs,s.independent,fun i ↦ law_eq_pair (truth_alt hx hx1) ▸ s.law i⟩
  let m' : EstimatorSequence Ω (ℝ×ℝ) :=
    ⟨fun n w ↦ pair (m.estimate n w),fun n ↦ pair_measurable.comp (m.measurable_estimate n)⟩
  have hL (n : ℕ) (w : Ω) (p : Parameter) (hp : p∈D) :
      sampleLogLikelihood s (logDensity N) n w p =
      sampleLogLikelihood s' (BetaBinomialFaceRatios.logDensity N) n w (pair p) := by
    unfold sampleLogLikelihood
    apply Finset.sum_congr rfl
    intro i hi
    unfold logDensity BetaBinomialFaceRatios.logDensity
    rw [mass_eq_pair (hD hp)]
  have hm' : MaximizesInProbability s' (BetaBinomialFaceRatios.logDensity N) (pair '' D) m' := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw hh
    apply hw
    refine ⟨⟨_,hh.1,rfl⟩,?_⟩
    rintro y ⟨q,hq,rfl⟩
    have he := hh.2 hq
    change sampleLogLikelihood s (logDensity N) n w q ≤ sampleLogLikelihood s (logDensity N) n w (m.estimate n w) at he
    rw [hL n w q hq,hL n w _ hh.1] at he
    exact he
  have hp' : pair '' D⊆BetaBinomialFaceRatios.domain := by
    rintro q ⟨p,hp,rfl⟩
    exact hD hp
  have hc := BetaBinomialFaceRatios.consistent_restricted hN hx hx1 s' m' hp'
    (show (x,0)∈pair '' D from ⟨truth x,hpt,rfl⟩) hm'
  have ht := Equivariance.consistent_affine unpairCLM 0 hc
  simpa only [zero_add,unpairCLM_apply,m',unpair_pair,truth] using ht

theorem logDensity_measurable (N : ℕ) : Measurable (fun z : Fin (N+1)×Parameter ↦ logDensity N z.1 z.2) := by
  apply measurable_from_prod_countable_right
  intro k
  change Measurable (fun q : Parameter ↦ logDensity N k q)
  unfold logDensity mass rising
  apply Measurable.log
  apply Measurable.div
  · apply Measurable.const_mul
    apply Measurable.mul <;> apply Finset.measurable_fun_prod <;> intro j hj <;> fun_prop
  · apply Finset.measurable_fun_prod
    intro j hj
    fun_prop

theorem sample_measurable {N : ℕ} {ν : Measure (Fin (N+1))} (s : IIDSample P ν)
    {f : Ω→Parameter} (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun w ↦ sampleLogLikelihood s (logDensity N) n w (f w)) P := by
  have h (i : ℕ) : AEMeasurable (fun w ↦ logDensity N (s.obs i w) (f w)) P := by
    have hm : AEMeasurable (fun w ↦ (s.obs i w,f w)) P := (s.law i).aemeasurable.prodMk hf
    change AEMeasurable ((fun z : Fin (N+1)×Parameter ↦ logDensity N z.1 z.2) ∘
      (fun w ↦ (s.obs i w,f w))) P
    exact (logDensity_measurable N).comp_aemeasurable hm
  change AEMeasurable (fun w ↦ ∑ i∈Finset.range n, logDensity N (s.obs i w) (f w)) P
  exact Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦ h i)


theorem mle_limit_restricted {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1)
    (s : IIDSample P (law N (truth x))) {D : Set Parameter} (hD : D⊆alternative)
    (hd : Convex ℝ D) (hpt : truth x∈D)
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability s (logDensity N) D m) :
    let p := truth x
    let I := matrixInformation (information_posDef hN (alternative_sub N (truth_alt hx hx1)) rfl)
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ hpt) I
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information N p) : Parameter→Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information N p)⁻¹) := by
  have hp := alternative_sub N (truth_alt hx hx1)
  obtain ⟨H⟩ := localLikelihood_exists (N:=N) hp
  have S := scoreMoments hN hp rfl
  have he := joint_expansions H (mean_hessian hp) (matrixInformation S.posDef) s (D:=D)
  have hc := consistent_restricted hN hx hx1 s hD hpt m hm
  exact ⟨hc,(Face.local_mle_limit hd hpt (matrixInformation S.posDef) (score_clt S s)
    he.1 he.2 m hm hc (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s aemeasurable_const n))).1⟩

theorem mle_limit {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1)
    (s : IIDSample P (law N (truth x))) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s (logDensity N) alternative m) :
    let p := truth x
    let I := matrixInformation (information_posDef hN (alternative_sub N (truth_alt hx hx1)) rfl)
    let b := argmax (C:=tangent alternative p) isClosed_closure
      (zero_mem_tangent _ _ (truth_alt hx hx1)) I
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information N p) : Parameter→Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information N p)⁻¹) :=
  mle_limit_restricted hN hx hx1 s Subset.rfl alternative_convex (truth_alt hx hx1) m hm

theorem profile_lr {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1)
    (s : IIDSample P (law N (truth x))) (m f : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s (logDensity N) alternative m)
    (hf : MaximizesInProbability s (logDensity N) null f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (logDensity N) n w (m.estimate n w)-
        sampleLogLikelihood s (logDensity N) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have hp := alternative_sub N (truth_alt hx hx1)
  obtain ⟨H⟩ := localLikelihood_exists (N:=N) hp
  have S := scoreMoments hN hp rfl
  have hv : EuclideanSpace.basisFun (Fin 2) ℝ 1 ≠ 0 :=
    (EuclideanSpace.basisFun (Fin 2) ℝ).toBasis.ne_zero 1
  exact profiled_lr H S (mean_hessian hp) s alternative_convex null_convex
    (truth_alt hx hx1) (truth_null hx hx1) hv (alt_tangent hx hx1) (null_tangent hx hx1)
    m f hm hf (boundedInProbability_of_limit (mle_limit hN hx hx1 s m hm).2)
    (boundedInProbability_of_limit (mle_limit_restricted hN hx hx1 s inter_subset_left null_convex
      (truth_null hx hx1) f hf).2)
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s (f.measurable_estimate n).aemeasurable n))


end
end Asymptotics.BetaBinomialFaceRatios.Smooth
end
