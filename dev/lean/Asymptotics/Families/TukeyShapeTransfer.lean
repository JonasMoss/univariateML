module

public import Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyFixedEndpointShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Regular shape contribution with two moving endpoints

The physical support is (-L,2+R). For endpoint windows of width o(1/√n)
the shape increment is the same Gaussian quadratic as at the true support,
uniformly over trials retaining a fixed fraction of every observed gap.

## Deviations

The clearance condition excludes contact. This result controls the shape
increment only. The likelihood at the true shape still depends on both shifts.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.MovingShape

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {s t x L R : ℝ}

noncomputable def param (L R t : ℝ) : V :=
  WithLp.toLp 2 ![1+(R-L)/2,t*(1+(L+R)/2),t]

theorem density_shift (ht : 0 < t) (ht' : t < 1) (hb : 0 < 1 + (L + R) / 2)
    (hx : x ∈ Ioo (-L) (2 + R)) :
    density x (param L R t) = density ((x+L)/(1+(L+R)/2)) (subuniformParam t)/(1+(L+R)/2) ∧
    0 < density x (param L R t) := by
  let b := 1+(L+R)/2
  have hy : (x+L)/b ∈ Ioo (0 : ℝ) 2 :=
    ⟨div_pos (by linarith [hx.1]) hb,(div_lt_iff₀ hb).mpr (by linarith [hx.2])⟩
  suffices h : density x (param L R t) = density ((x+L)/b) (subuniformParam t)/b from
    ⟨h,h.symm ▸ div_pos (density_pos ht ht' hy) hb⟩
  obtain ⟨u,hu,he⟩ := (show (x+L)/b ∈ physical (subuniformParam t) '' Ioo 0 1 by
    rwa [subuniformParam_image ht])
  have hpx : physical (param L R t) u = x := by
    change 1+(R-L)/2 + t*b*UnivariateML.TLHeldScale.Q t u = x
    change 1+t*UnivariateML.TLHeldScale.Q t u = (x+L)/b at he
    have hh := (eq_div_iff (show b ≠ 0 from hb.ne')).mp he
    linear_combination hh + (show b = 1+(L+R)/2 from rfl).symm
  have hp : param L R t ∈ wideDomain := ⟨mul_pos ht hb,ht'.le⟩
  rw [← hpx,density_on_graph_wide hp hu,hpx,← he,
    density_on_graph_wide (subuniformParam_cap ht ht').1 hu]
  change UnivariateML.LocScaleTukeyLambda.weight t u / (t*b) =
    UnivariateML.LocScaleTukeyLambda.weight t u / t / b
  rw [div_div]

noncomputable def gain (s t L R : ℝ) {n : ℕ} (x : Fin n → ℝ) :=
  ∑ i, (log (density (x i) (param L R t)) - log (density (x i) (param L R s)))

private theorem gain_eq {n : ℕ} (x : Fin n → ℝ) (hs : 0 < s) (h1 : s < 1)
    (ht : 0 < t) (ht' : t < 1) (hb : 0 < 1 + (L + R) / 2)
    (hx : ∀ i, x i ∈ Ioo (-L) (2 + R)) :
    gain s t L R x = ∑ i, (log (density ((x i+L)/(1+(L+R)/2)) (subuniformParam t)) -
      log (density ((x i+L)/(1+(L+R)/2)) (subuniformParam s))) := by
  apply Finset.sum_congr rfl
  intro i _
  have hy : (x i+L)/(1+(L+R)/2) ∈ Ioo (0 : ℝ) 2 :=
    ⟨div_pos (by linarith [(hx i).1]) hb,(div_lt_iff₀ hb).mpr (by linarith [(hx i).2])⟩
  rw [(density_shift ht ht' hb (hx i)).1,(density_shift hs h1 hb (hx i)).1,
    log_div (density_pos ht ht' hy).ne' hb.ne',log_div (density_pos hs h1 hy).ne' hb.ne']
  ring

theorem transfer_ae (hs : 0 < s) (h1 : s < 1) (sample : IIDSample P (law (subuniformParam s)))
    {c K : ℝ} (hc : 0 < c) (hc' : c ≤ 1) (hK : 0 < K)
    {d : ℕ → ℝ} (hd : Tendsto (fun n : ℕ ↦ √(n : ℝ) * d n) atTop (𝓝 0)) :
    ∀ᵐ ω ∂P, ∀ ε > 0, ∀ᶠ n : ℕ in atTop, ∀ u L R : ℝ,
      let x := fun i : Fin n ↦ sample.obs i ω
      |u| ≤ K → max |L| |R| ≤ d n →
      (∀ i, c * x i ≤ x i + L) → (∀ i, c * (2-x i) ≤ 2-x i + R) →
      |gain s (s+u/√(n : ℝ)) L R x - shapeQuadratic hs sample n ω u| < ε := by
  obtain ⟨δ,hδ,hδ'⟩ := exists_between (lt_min hs (sub_pos.mpr h1))
  have hp : 0 < s-δ := by linarith [(lt_min_iff.mp hδ').1]
  have hr : s+δ < 1 := by linarith [(lt_min_iff.mp hδ').2]
  have hsm : s ∈ Icc (s-δ) (s+δ) := ⟨by linarith,by linarith⟩
  have hw := hd.mul_const K
  rw [zero_mul] at hw
  filter_upwards [two_endpoint_interaction_ae hp hr hsm hc hc' sample hw,
    uniform_shape_lan hs h1 sample, observations hs h1 sample] with ω hi hg hx
  intro ε hε
  filter_upwards [hi _ (half_pos hε),hg K hK _ (half_pos hε),shape_window (s := s) (K := K) hδ,
    hd.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1/2)),eventually_gt_atTop 0]
    with n hn hn' ht hd' hn0
  intro u L R x hu hLR hL hR
  have hroot : 1 ≤ √(n : ℝ) := Real.one_le_sqrt.mpr (by exact_mod_cast (show 1 ≤ n from hn0))
  have hm := (abs_nonneg _).trans (le_max_left _ _ |>.trans hLR)
  have hd2 : d n ≤ 1/2 := (le_mul_of_one_le_left hm hroot).trans hd'.le
  obtain ⟨ha,hb⟩ := max_le_iff.mp (hLR.trans hd2)
  have hb1 : 1/2 ≤ 1+(L+R)/2 := by linarith [(abs_le.mp ha).1,(abs_le.mp hb).1]
  have hb2 : 1+(L+R)/2 ≤ 2 := by linarith [(abs_le.mp ha).2,(abs_le.mp hb).2]
  let t := s+u/√(n : ℝ)
  have ht' : t ∈ Icc (s-δ) (s+δ) := ht u hu
  have hprod : (n : ℝ) * max |L| |R| * |t-s| ≤ √(n : ℝ) * d n * K := by
    unfold t
    rw [add_sub_cancel_left,abs_div,abs_of_nonneg (sqrt_nonneg _)]
    apply le_trans _ (mul_le_mul (mul_le_mul_of_nonneg_left hLR (sqrt_nonneg _)) hu
      (abs_nonneg _) (by positivity))
    apply le_of_eq
    field_simp
    rw [sq_sqrt (by positivity)]
    ring
  have hsup (i) : x i ∈ Ioo (-L) (2+R) := by
    have hx' : x i ∈ Ioo (0 : ℝ) 2 := hx i
    exact ⟨by linarith [hL i,mul_pos hc hx'.1],
      by linarith [hR i,mul_pos hc (sub_pos.mpr hx'.2)]⟩
  have hb0 : 0 < 1+(L+R)/2 := by linarith
  have herr := hn t ht' L R hb1 hb2 hprod hL hR
  have hfix := hn' u hu
  unfold logLik at hfix
  rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range] at hfix
  rw [gain_eq x hs h1 (hp.trans_le ht'.1) (ht'.2.trans_lt hr) hb0 hsup]
  simp only [Finset.sum_sub_distrib] at herr ⊢
  dsimp [t,x] at herr ⊢
  rw [abs_lt] at herr hfix ⊢
  constructor <;> linarith

private theorem gain_cont {n : ℕ} (hs : 0 < s) (h1 : s < 1)
    (ht : 0 < t) (ht' : t < 1) (hb : 0 < 1 + (L + R) / 2)
    {x : Fin n → ℝ} (hx : ∀ i, x i ∈ Ioo (-L) (2 + R)) :
    ContinuousAt (fun y : Fin n → ℝ ↦ gain s t L R y) x := by
  have h (a : ℝ) (ha : 0 < a) (ha' : a < 1) (i : Fin n) :
      ContinuousAt (fun y : Fin n → ℝ ↦ log (density (y i) (param L R a))) x := by
    have hp : param L R a ∈ boundedCap a := ⟨⟨mul_pos ha hb,ha'.le⟩,le_rfl⟩
    exact ((boundedCap_fixed_density_continuous ha' hp).comp
      (continuous_apply i)).continuousAt.log (density_shift ha ha' hb (hx i)).2.ne'
  exact tendsto_finsetSum _ fun i _ ↦ ((h t ht ht' i).sub (h s hs h1 i)).tendsto

variable {c K ε : ℝ}

/-- An open failure event in the data and score variables, even for
uncountably many shifts. Strict clearance is used only in this event. -/
def Bad (s : ℝ) (hs : 0 < s) (n : ℕ) (c K d ε : ℝ) :
    Set ((Fin n → ℝ) × ℝ) :=
  {y | ∃ u L R : ℝ, |u| ≤ K ∧ max |L| |R| ≤ d ∧
    s+u/√(n : ℝ) ∈ Ioo (0 : ℝ) 1 ∧ 0 < 1+(L+R)/2 ∧
    (∀ i, y.1 i ∈ Ioo (0 : ℝ) 2 ∧ c*y.1 i < y.1 i + L ∧ c*(2-y.1 i) < 2-y.1 i + R) ∧
    ε < |gain s (s+u/√(n : ℝ)) L R y.1 - (u*y.2 - info s hs*u^2/2)|}

private theorem bad_open (hs : 0 < s) (h1 : s < 1) (hc : 0 < c) (n : ℕ) (d : ℝ) :
    IsOpen (Bad s hs n c K d ε) := by
  apply isOpen_iff_mem_nhds.mpr
  rintro y ⟨u,L,R,hu,hd,ht,hb,hx,he⟩
  have hsup (i) : y.1 i ∈ Ioo (-L) (2+R) := by
    obtain ⟨hi,hl,hr⟩ := hx i
    exact ⟨by linarith [mul_pos hc hi.1],by linarith [mul_pos hc (sub_pos.mpr hi.2)]⟩
  have hY : ∀ᶠ z in 𝓝 y, ∀ i, z.1 i ∈ Ioo (0 : ℝ) 2 ∧
      c*z.1 i < z.1 i + L ∧ c*(2-z.1 i) < 2-z.1 i + R := by
    refine eventually_all.mpr fun i ↦ ?_
    have hf : ContinuousAt (fun z : (Fin n → ℝ) × ℝ ↦ z.1 i) y := by fun_prop
    exact (hf.eventually (Ioo_mem_nhds (hx i).1.1 (hx i).1.2)).and
      ((Filter.Tendsto.eventually_lt (hf.const_mul c) (hf.add_const L) (hx i).2.1).and
      (Filter.Tendsto.eventually_lt ((hf.const_sub 2).const_mul c)
        ((hf.const_sub 2).add_const R) (hx i).2.2))
  have hv : ContinuousAt (fun z : (Fin n → ℝ) × ℝ ↦
      |gain s (s+u/√(n : ℝ)) L R z.1 - (u*z.2 - info s hs*u^2/2)|) y :=
    (((gain_cont hs h1 ht.1 ht.2 hb hsup).comp continuousAt_fst).sub
      ((continuousAt_snd.const_mul u).sub_const _)).abs
  filter_upwards [hY,hv.eventually (lt_mem_nhds he)] with z hz hz'
  exact ⟨u,L,R,hu,hd,ht,hb,hz,hz'⟩

noncomputable def data (hs : 0 < s) (sample : IIDSample P (law (subuniformParam s)))
    (n : ℕ) (ω : Ω) : (Fin n → ℝ) × ℝ :=
  (fun i ↦ sample.obs i ω,normalizedScore sample (physicalFixedEndpointShapeScore s hs) n ω)

theorem transfer_probability [IsProbabilityMeasure P] (hs : 0 < s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s)))
    (hc : 0 < c) (hc' : c ≤ 1) (hK : 0 < K) (hε : 0 < ε)
    {d : ℕ → ℝ} (hd : Tendsto (fun n : ℕ ↦ √(n : ℝ) * d n) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (data hs sample n ⁻¹' Bad s hs n c K (d n) ε)) atTop (𝓝 0) := by
  have hv (n) : AEMeasurable (data hs sample n) P := by
    unfold data normalizedScore
    apply AEMeasurable.prodMk
    · exact AEMeasurable.of_eval fun i : Fin n ↦ (sample.law i).aemeasurable
    · exact (Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
        (physicalFixedEndpointShapeScore_measurable hs).comp_aemeasurable
          (sample.law i).aemeasurable).const_smul ((√(n : ℝ))⁻¹)
  let G (n : ℕ) := ((hv n).mk _ ⁻¹' Bad s hs n c K (d n) ε)ᶜ
  have hm (n) : MeasurableSet (G n) :=
    ((bad_open hs h1 hc n (d n)).measurableSet.preimage (hv n).measurable_mk).compl
  have hg : ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ω ∈ G n := by
    filter_upwards [transfer_ae hs h1 sample hc hc' hK hd,
      ae_all_iff.mpr fun n ↦ (hv n).ae_eq_mk] with ω hw heq
    filter_upwards [hw ε hε] with n hn
    change (hv n).mk _ ω ∉ Bad s hs n c K (d n) ε
    rw [← heq n]
    rintro ⟨u,L,R,hu,hd',_,_,hx,he⟩
    exact (hn u L R hu hd' (fun i ↦ (hx i).2.1.le) (fun i ↦ (hx i).2.2.le)).not_gt he
  apply (tendsto_measure_compl_of_ae_eventually hm hg).congr
  intro n
  simp only [G,compl_compl]
  exact measure_congr ((hv n).ae_eq_mk.symm.preimage _)

end Asymptotics.TukeyLambdaRegular.MovingShape
