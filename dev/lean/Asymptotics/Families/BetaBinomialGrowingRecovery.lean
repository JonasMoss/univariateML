module

public import Asymptotics.Families.BetaBinomialCells2
import all UnivariateML.Family.Discrete4BBinom
public import Asymptotics.Face.NBinomUnconditional
public import Asymptotics.Families.GrowingSizeCone
import all Asymptotics.Face.NBinom
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FunProp

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.BetaBinomialGrowingRecovery
noncomputable section

/-- Successive mass ratios, multiplied by the cell index: the usual
binomial combinatorial denominator has already been removed. -/
def ratio (N a b j : ℝ) := (N-j)*(a+j)/(b+N-j-1)

def recover (z : ℝ×ℝ×ℝ×ℝ) : ℝ×ℝ×ℝ :=
  let r := z.1
  let s := (z.2.2.1-2*z.2.1+r)/(2*(z.2.2.1-z.2.1-1))
  let d := z.2.1-r-s*(z.2.1-1)
  (r/(1-d+s),(d+r*z.2.2.2)/r,z.2.2.2)

theorem ratio_eq_mass {N j : ℕ} (hj : j<N) {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ((j:ℝ)+1)*(UnivariateML.Discrete4BBinom.mass N (j+1) a b/UnivariateML.Discrete4BBinom.mass N j a b) =
      ratio N a b j := by
  rw [BetaBinomialAtoms.adjacent_mass_ratio hj ha hb,ratio]
  have h : 0<(j:ℝ)+1 := by positivity
  field_simp

/-- Three successive ratios and inverse size recover the mean and inverse
lower beta shape. The only exceptional denominator is the slope-one
case, which cannot occur near either positive-mean target face. -/
theorem recover_eq {N a b : ℝ} (hN : 3≤N) (ha : 0<a) (hb : 0<b)
    (he : ratio N a b 2-ratio N a b 1-1≠0) :
    recover (ratio N a b 0,ratio N a b 1,ratio N a b 2,N⁻¹) =
      (N*a/(a+b),a⁻¹,N⁻¹) := by
  let B := b+N-1
  let r := ratio N a b 0
  let R := ratio N a b 1
  let T := ratio N a b 2
  let s := B⁻¹
  let d := (N-a)/B
  have hB : 0<B := by dsimp [B]; linarith
  have hB1 : 0<B-1 := by dsimp [B]; linarith
  have hB2 : 0<B-2 := by dsimp [B]; linarith
  have hN0 : 0<N := by linarith
  have hr : r=N*a/B := by simp [r,ratio,B]
  have hR : R*(1-s)=r+d-s := by
    rw [hr]
    change (N-1)*(a+1)/(b+N-1-1)*(1-B⁻¹)=N*a/B+(N-a)/B-B⁻¹
    rw [show b+N-1-1=B-1 from rfl]
    field_simp [hB.ne',hB1.ne']
    ring
  have hT : T*(1-2*s)=r+2*d-4*s := by
    rw [hr]
    change (N-2)*(a+2)/(b+N-2-1)*(1-2*B⁻¹)=N*a/B+2*((N-a)/B)-4*B⁻¹
    rw [show b+N-2-1=B-2 by unfold B; ring]
    field_simp [hB.ne',hB2.ne']
    ring
  have hS : (T-2*R+r)/(2*(T-R-1))=s := by
    apply (div_eq_iff (mul_ne_zero (by norm_num) he)).mpr
    nlinarith only [hR,hT]
  have hD : R-r-s*(R-1)=d := by nlinarith only [hR]
  change (r/(1-(R-r-((T-2*R+r)/(2*(T-R-1)))*(R-1))+
    (T-2*R+r)/(2*(T-R-1))),((R-r-((T-2*R+r)/(2*(T-R-1)))*(R-1))+r*N⁻¹)/r,N⁻¹)=_
  rw [hS,hD,hr]
  have hpos : 0<N*a/B := div_pos (mul_pos hN0 ha) hB
  congr 1
  · have h : 1-d+s=(a+b)/B := by
      unfold d s
      field_simp [hB.ne']
      dsimp [B]
      ring
    rw [h]
    field_simp
  · congr 1
    unfold d
    field_simp [hB.ne',ha.ne',hN0.ne']
    <;> ring

theorem recover_face {r c : ℝ} (hr : 0<r) (hc : c<1) :
    recover (r,r+c,r+2*c,0)=(r/(1-c),c/r,0) := by
  have h : r+2*c-2*(r+c)+r=0 := by ring
  unfold recover
  simp only [h,zero_div,zero_mul,sub_zero,add_zero]
  rw [show r+c-r=c by ring]
  simp

theorem continuousAt_face {r c : ℝ} (hr : 0<r) (hc : c<1) :
    ContinuousAt recover (r,r+c,r+2*c,0) := by
  have h1 : 2*(r+2*c-(r+c)-1)≠0 := by intro h; linarith
  have h2 : 1-(r+c-r-((r+2*c-2*(r+c)+r)/(2*(r+2*c-(r+c)-1)))*(r+c-1))+
      (r+2*c-2*(r+c)+r)/(2*(r+2*c-(r+c)-1))≠0 := by
    rw [show r+2*c-2*(r+c)+r=0 by ring,zero_div,zero_mul,sub_zero,add_zero]
    intro h
    linarith
  unfold recover
  fun_prop (disch := first | exact h1 | exact h2 | exact hr.ne')

theorem path_recovery {r c : ℝ} (hr : 0<r) (hc : c<1)
    {N a b : ℕ→ℝ} (hN : ∀ᶠ n in atTop,3≤N n)
    (ha : ∀ᶠ n in atTop,0<a n) (hb : ∀ᶠ n in atTop,0<b n)
    (h : Tendsto (fun n ↦ (ratio (N n) (a n) (b n) 0,
      ratio (N n) (a n) (b n) 1,ratio (N n) (a n) (b n) 2,(N n)⁻¹)) atTop
      (𝓝 (r,r+c,r+2*c,0))) :
    Tendsto (fun n ↦ (N n*a n/(a n+b n),(a n)⁻¹,(N n)⁻¹))
      atTop (𝓝 (r/(1-c),c/r,0)) := by
  have hr12 : Tendsto (fun n ↦ ratio (N n) (a n) (b n) 2-ratio (N n) (a n) (b n) 1-1)
      atTop (𝓝 (c-1)) := by
    have hc' : Continuous (fun z : ℝ×ℝ×ℝ×ℝ ↦ z.2.2.1-z.2.1-1) := by fun_prop
    have h' := hc'.continuousAt.tendsto.comp h
    convert h' using 1
    congr 1
    ring
  have hne := hr12.eventually (Iio_mem_nhds (sub_neg.mpr hc))
  have he := (continuousAt_face hr hc).tendsto.comp h
  rw [recover_face hr hc] at he
  apply he.congr'
  filter_upwards [hN,ha,hb,hne] with n hn hna hnb hnc
  exact recover_eq hn hna hnb (ne_of_lt hnc)

abbrev bbMass := UnivariateML.Discrete4BBinom.mass

theorem size_tendsto_of_mass {N : ℕ→ℕ} {a b : ℕ→ℝ} {w : ℕ→ℝ}
    (hw : ∀ j,0<w j) (h : ∀ j,Tendsto (fun n ↦ bbMass (N n) j (a n) (b n)) atTop (𝓝 (w j))) :
    Tendsto N atTop atTop := by
  apply tendsto_atTop.mpr
  intro M
  filter_upwards [(h M).eventually (Ioi_mem_nhds (hw M))] with n hn
  by_contra! hh
  have hz : bbMass (N n) M (a n) (b n)=0 := by
    unfold bbMass UnivariateML.Discrete4BBinom.mass
    rw [Nat.choose_eq_zero_of_lt hh]
    simp
  linarith

theorem mass_path_recovery {r c : ℝ} (hr : 0<r) (hc : c<1)
    {N : ℕ→ℕ} {a b : ℕ→ℝ} {w : ℕ→ℝ}
    (ha : ∀ᶠ n in atTop,0<a n) (hb : ∀ᶠ n in atTop,0<b n)
    (hw : ∀ j,0<w j) (h : ∀ j,Tendsto (fun n ↦ bbMass (N n) j (a n) (b n)) atTop (𝓝 (w j)))
    (hR : ∀ j : ℕ, ((j:ℝ)+1)*(w (j+1)/w j)=r+c*j) :
    Tendsto (fun n ↦ ((N n:ℝ)*a n/(a n+b n),(a n)⁻¹,((N n:ℝ))⁻¹))
      atTop (𝓝 (r/(1-c),c/r,0)) := by
  have hN := size_tendsto_of_mass hw h
  have hR' (j : ℕ) : Tendsto (fun n ↦ ratio (N n:ℝ) (a n) (b n) j) atTop (𝓝 (r+c*j)) := by
    have hh := ((h (j+1)).div (h j) (hw j).ne').const_mul ((j:ℝ)+1)
    rw [hR j] at hh
    apply hh.congr'
    filter_upwards [ha,hb,hN.eventually (eventually_gt_atTop j)] with n hna hnb hn
    exact ratio_eq_mass hn hna hnb
  have h0 : Tendsto (fun n ↦ ratio (N n:ℝ) (a n) (b n) 0) atTop (𝓝 r) := by simpa using hR' 0
  have h1 : Tendsto (fun n ↦ ratio (N n:ℝ) (a n) (b n) 1) atTop (𝓝 (r+c)) := by simpa using hR' 1
  have h2 : Tendsto (fun n ↦ ratio (N n:ℝ) (a n) (b n) 2) atTop (𝓝 (r+2*c)) := by
    simpa [mul_comm] using hR' 2
  have hk : Tendsto (fun n ↦ ((N n:ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop.comp hN)
  exact path_recovery hr hc ((hN.eventually (eventually_ge_atTop 3)).mono
    (fun n hn ↦ by exact_mod_cast hn)) ha hb
    (h0.prodMk_nhds (h1.prodMk_nhds (h2.prodMk_nhds hk)))

open Face.NBinom in
theorem nb_ratio {p : EuclideanSpace ℝ (Fin 2)} (hp : p∈Face.NBinom.domain) (j : ℕ) :
    ((j:ℝ)+1)*(Face.NBinom.mass p (j+1)/Face.NBinom.mass p j)=
      p 0*(1+(j:ℝ)*p 1)/(1+p 1*p 0) := by
  have hm : 0<p 0 := hp.1
  have ht : 0≤p 1 := hp.2
  have hD : 0<1+p 1*p 0 := by positivity
  have hJ : 0<1+(j:ℝ)*p 1 := by positivity
  have hR : 0<(j:ℝ)+1 := by positivity
  have h : Face.NBinom.mass p (j+1)/Face.NBinom.mass p j =
      p 0*(1+(j:ℝ)*p 1)/(((j:ℝ)+1)*(1+p 1*p 0)) := by
    rw [Face.NBinom.mass,Face.NBinom.mass,← exp_sub,← exp_log (div_pos (mul_pos hm hJ) (mul_pos hR hD))]
    congr 1
    unfold Face.NBinom.logDensity
    rw [log_div (mul_pos hm hJ).ne' (mul_pos hR hD).ne',
      log_mul hm.ne' hJ.ne',log_mul hR.ne' hD.ne',Nat.factorial_succ,Nat.cast_mul,
      log_mul (by positivity) (by positivity)]
    by_cases hz : p 1=0
    · simp [hz,Nat.cast_succ]
      ring
    · simp [hz,Finset.sum_range_succ,Nat.cast_succ]
      ring
  rw [h]
  field_simp

/-- Every pointwise mass-convergent finite beta-binomial sequence at an NB
or Poisson truth has its mean, inverse shape and inverse size recovered.
The full statistical localization and local expansion are separate. -/
theorem nb_mass_path {p : EuclideanSpace ℝ (Fin 2)} (hp : p∈Face.NBinom.domain)
    {N : ℕ→ℕ} {a b : ℕ→ℝ}
    (ha : ∀ᶠ n in atTop,0<a n) (hb : ∀ᶠ n in atTop,0<b n)
    (h : ∀ j,Tendsto (fun n ↦ bbMass (N n) j (a n) (b n)) atTop
      (𝓝 (Face.NBinom.mass p j))) :
    Tendsto (fun n ↦ ((N n:ℝ)*a n/(a n+b n),(a n)⁻¹,((N n:ℝ))⁻¹))
      atTop (𝓝 (p 0,p 1,0)) := by
  let r : ℝ := p 0/(1+p 1*p 0)
  let c : ℝ := p 0*p 1/(1+p 1*p 0)
  have hp0 : 0<p 0 := hp.1
  have hp1 : 0≤p 1 := hp.2
  have hD : 0<1+p 1*p 0 := by positivity
  have hr : 0<r := div_pos hp0 hD
  have hc : c<1 := by
    unfold c
    exact (div_lt_one hD).mpr (by linarith)
  have hR (j : ℕ) : ((j:ℝ)+1)*(Face.NBinom.mass p (j+1)/Face.NBinom.mass p j)=r+c*j := by
    rw [nb_ratio hp j]
    unfold r c
    ring
  have hh := mass_path_recovery hr hc ha hb (fun j ↦ exp_pos _) h hR
  have he : ((r/(1-c),c/r,0) : ℝ×ℝ×ℝ)=(p 0,p 1,0) := by
    unfold r c
    congr 1
    · field_simp
      ring
    · congr 1
      field_simp
  change Tendsto _ atTop (𝓝 ((r/(1-c):ℝ),c/r,0)) at hh
  rw [he] at hh
  exact hh

/-- A finite but truth- and neighborhood-dependent prefix of masses
separates all finite positive-shape competitors outside a seam neighborhood.
There is no a priori bound on their integer sizes. -/
theorem finite_prefix_separation {p : EuclideanSpace ℝ (Fin 2)} (hp : p∈Face.NBinom.domain)
    {ε : ℝ} (hε : 0<ε) :
    ∃ J : ℕ, ∃ δ>0, ∀ (N : ℕ) (a b : ℝ), 0<a → 0<b →
      ε≤dist ((N:ℝ)*a/(a+b),a⁻¹,(N:ℝ)⁻¹) ((p 0,p 1,0):ℝ×ℝ×ℝ) →
      ∃ j∈Finset.range J, δ≤|bbMass N j a b-Face.NBinom.mass p j| := by
  by_contra! hn
  have hh (n : ℕ) : ∃ N : ℕ, ∃ a b : ℝ, 0<a ∧ 0<b ∧
      ε≤dist ((N:ℝ)*a/(a+b),a⁻¹,(N:ℝ)⁻¹) ((p 0,p 1,0):ℝ×ℝ×ℝ) ∧
      ∀ j∈Finset.range (n+1), |bbMass N j a b-Face.NBinom.mass p j|<((n:ℝ)+1)⁻¹ := by
    exact hn (n+1) ((n:ℝ)+1)⁻¹ (by positivity)
  choose N a b ha hb hdist hm using hh
  have hmass (j : ℕ) : Tendsto (fun n ↦ bbMass (N n) j (a n) (b n)) atTop
      (𝓝 (Face.NBinom.mass p j)) := by
    rw [Metric.tendsto_atTop]
    intro η hη
    have ht : Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (by
        apply tendsto_atTop.mpr
        intro R
        obtain ⟨K,hK⟩ := exists_nat_gt R
        filter_upwards [eventually_ge_atTop K] with n hn
        have hKn : (K:ℝ)≤n := by exact_mod_cast hn
        linarith)
    obtain ⟨n₀,hn₀⟩ := eventually_atTop.mp (ht.eventually (Iio_mem_nhds hη))
    refine ⟨max n₀ j,?_⟩
    intro n hn
    have hJ : j∈Finset.range (n+1) := Finset.mem_range.mpr (by omega)
    rw [Real.dist_eq]
    exact (hm n j hJ).trans (hn₀ n ((le_max_left _ _).trans hn))
  have hlim := nb_mass_path hp (Eventually.of_forall ha) (Eventually.of_forall hb) hmass
  obtain ⟨n,hn'⟩ := (hlim.eventually (Metric.ball_mem_nhds _ hε)).exists
  exact (not_lt_of_ge (hdist n)) hn'

open MeasureTheory ProbabilityTheory
open scoped ENNReal

/-- In-probability recovery for all finite likelihood-competitive
beta-binomial fits. The two inputs about the truth measure are explicit;
this theorem does not assume convergence of the fitted masses. -/
theorem finite_competitive_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℕ} [IsProbabilityMeasure ν]
    {p : EuclideanSpace ℝ (Fin 2)} (hp : p∈Face.NBinom.domain)
    (hν : ∀ j,ν.real {j}=Face.NBinom.mass p j)
    (hi : Integrable (fun j ↦ log (Face.NBinom.mass p j)) ν)
    (s : IIDSample P ν)
    (N : ℕ→Ω→ℕ) (a b : ℕ→Ω→ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬(0<a n w ∧ 0<b n w ∧
      (∏ i∈Finset.range n,Face.NBinom.mass p (s.obs i w))≤
        ∏ i∈Finset.range n,bbMass (N n w) (s.obs i w) (a n w) (b n w))})
      atTop (𝓝 0)) :
    Consistent P (fun n w ↦ ((N n w:ℝ)*a n w/(a n w+b n w),(a n w)⁻¹,(N n w:ℝ)⁻¹))
      ((p 0,p 1,0):ℝ×ℝ×ℝ) := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨J,δ,hδ,hsep⟩ := finite_prefix_separation hp hε
  let v : ℕ→ℝ := Face.NBinom.mass p
  have hv : v∈DiscreteGrowingSizeFace.positiveMassDomain :=
    ⟨fun _ ↦ exp_pos _,Face.NBinom.mass_normalized hp⟩
  let D := ℕ×ℝ×ℝ
  let C (n : ℕ) (w : Ω) (z : D) : ℝ :=
    if (∏ i∈Finset.range n,bbMass z.1 (s.obs i w) z.2.1 z.2.2)<
      (∏ i∈Finset.range n,v (s.obs i w)) then 1 else 0
  let S (j : ℕ) := {z : D | 0<z.2.1 ∧ 0<z.2.2 ∧ δ≤|bbMass z.1 j z.2.1 z.2.2-v j|}
  have hE (j : ℕ) (hj : j∈Finset.range J) : ∃ d>0, Excludes P C (S j) d := by
    obtain ⟨G,hG,hgood⟩ := DiscreteGrowingSizeFace.separated_product_excluded hv hν hi s j hδ
    refine ⟨1/2,by norm_num,G,hG,?_⟩
    intro n w hw z hz
    let μ : Measure ℕ := BetaBinomialAtoms.law z.1 z.2.1 z.2.2 hz.1 hz.2.1
    have hnorm : HasSum (fun k ↦ bbMass z.1 k z.2.1 z.2.2) 1 := by
      have hn := DiscreteCommon.hasSum_integral_mass
        (fun k ↦ bbMass z.1 k z.2.1 z.2.2)
        (ν:=μ) (fun k ↦ BetaBinomialAtoms.law_mass z.1 z.2.1 z.2.2 hz.1 hz.2.1 k)
        (f:=fun _ ↦ (1:ℝ)) (integrable_const 1)
      simpa using hn
    have hb := hgood n w hw (fun k ↦ bbMass z.1 k z.2.1 z.2.2)
      (fun k ↦ BetaBinomialAtoms.mass_nonneg z.1 k hz.1 hz.2.1) hnorm hz.2.2
    norm_num [C,hb]
  obtain ⟨d,hd,G,hG,hgood⟩ := excludes_finite (P:=P) (Finset.range J) S hE
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hG.add hfit) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=(G n)ᶜ ∪ {w | ¬(0<a n w ∧ 0<b n w ∧
      (∏ i∈Finset.range n,Face.NBinom.mass p (s.obs i w))≤
        ∏ i∈Finset.range n,bbMass (N n w) (s.obs i w) (a n w) (b n w))}) ?_).trans
    (measure_union_le _ _)
  intro w hw
  by_contra hh
  simp only [mem_union,mem_compl_iff,mem_ofPred_eq,not_or,not_not] at hh
  obtain ⟨j,hj,hsep'⟩ := hsep _ _ _ hh.2.1 hh.2.2.1 hw
  have h := hgood n w hh.1 (N n w,a n w,b n w)
    (mem_iUnion.mpr ⟨j,mem_iUnion.mpr ⟨hj,hh.2.1,hh.2.2.1,hsep'⟩⟩)
  have hcmp := hh.2.2.2
  change d<C n w (N n w,a n w,b n w) at h
  simp [C,v,not_lt.mpr hcmp] at h
  linarith

theorem finite_competitive_poisson_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {m : ℝ} (hm : 0<m)
    (s : IIDSample P (poissonMeasure m.toNNReal))
    (N : ℕ→Ω→ℕ) (a b : ℕ→Ω→ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬(0<a n w ∧ 0<b n w ∧
      (∏ i∈Finset.range n,Face.NBinom.mass (Face.NBinom.truth m) (s.obs i w))≤
        ∏ i∈Finset.range n,bbMass (N n w) (s.obs i w) (a n w) (b n w))})
      atTop (𝓝 0)) :
    Consistent P (fun n w ↦ ((N n w:ℝ)*a n w/(a n w+b n w),(a n w)⁻¹,(N n w:ℝ)⁻¹))
      ((m,0,0):ℝ×ℝ×ℝ) := by
  apply finite_competitive_consistent (p:=Face.NBinom.truth m) (Face.NBinom.truth_mem hm)
    ?_ ?_ s N a b hfit
  · intro k
    rw [poissonMeasure_real_singleton,Face.NBinom.truth_mass_eq hm,Real.coe_toNNReal _ hm.le]
  · simpa only [Face.NBinom.mass,log_exp] using Face.NBinom.truth_log_integrable hm

end
end Asymptotics.BetaBinomialGrowingRecovery
end
