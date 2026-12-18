module

public import Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false

/-! # Fractional endpoint log contrasts

The compensated Poisson score in the power-edge experiment gives a strictly
concave primitive. Dyadic truncation converges uniformly even on bounded
feasible sets approaching contact. Keeping the support condition separate
avoids assigning a finite log likelihood at contact. For two such paths,
a nonzero linear constraint gives a measurable unique maximum. Neither
independence nor equality of the exponents enters the pathwise proof.

## Deviations

The truncation here is on the limiting Poisson space. Approximation of a
sample likelihood by this process requires a separate probabilistic argument.
-/

public section

open Set Filter Topology MeasureTheory Asymptotics.Endpoint

namespace Asymptotics.Edge

/-- Path properties for one outward endpoint displacement. The derivative
can be arbitrarily large near inward contact. -/
structure PoissonContrast (α : ℝ) (ω : PoissonSpace) : Prop where
  clearance : ∃ m > 0, ∀ v, poissonFeasible α ω v ↔ -m < v
  steep : ∀ B : ℝ, ∃ v < 0, poissonFeasible α ω v ∧ B < poissonScoreLimit α ω v
  scoreCont : ContinuousOn (poissonScoreLimit α ω) {v | poissonFeasible α ω v}
  scoreAnti : StrictAntiOn (poissonScoreLimit α ω) {v | poissonFeasible α ω v}
  root : poissonFeasible α ω (poissonRoot α ω) ∧ poissonScoreLimit α ω (poissonRoot α ω) = 0
  hasDerivAt : ∀ v, poissonFeasible α ω v →
    HasDerivAt (poissonLogLimit α ω) (poissonScoreLimit α ω v) v
  uniform : ∀ K ≥ 0, TendstoUniformlyOn (fun q : ℕ ↦ poissonLog α ω (2^q))
    (poissonLogLimit α ω) atTop {v | |v| ≤ K ∧ poissonFeasible α ω v}

variable {α : ℝ} {ω : PoissonSpace}

theorem PoissonContrast.continuousOn (h : PoissonContrast α ω) :
    ContinuousOn (poissonLogLimit α ω) {v | poissonFeasible α ω v} :=
  fun v hv ↦ (h.hasDerivAt v hv).continuousAt.continuousWithinAt

theorem PoissonContrast.convex (h : PoissonContrast α ω) :
    Convex ℝ {v | poissonFeasible α ω v} := by
  obtain ⟨m, _, hm⟩ := h.clearance
  rw [show {v | poissonFeasible α ω v} = Ioi (-m) from Set.ext hm]
  exact convex_Ioi _

theorem PoissonContrast.strictConcaveOn (h : PoissonContrast α ω) :
    StrictConcaveOn ℝ {v | poissonFeasible α ω v} (poissonLogLimit α ω) := by
  apply StrictAntiOn.strictConcaveOn_of_deriv h.convex h.continuousOn
  intro x hx y hy hxy
  rw [(h.hasDerivAt x (interior_subset hx)).deriv, (h.hasDerivAt y (interior_subset hy)).deriv]
  exact h.scoreAnti (interior_subset hx) (interior_subset hy) hxy

private theorem first_point (hα : 1 < α)
    (hloc : ∀ j i : ℕ, (j : ℝ) < location α ω j i ∧ location α ω j i < (j : ℝ) + 1)
    (hS : ∀ v, Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop
      (𝓝 (poissonScoreLimit α ω v))) :
    ∃ j i, i < (ω j).1 ∧ ∀ k l, l < (ω k).1 → location α ω j i ≤ location α ω k l := by
  have hne : ∃ j, 0 < (ω j).1 := by
    by_contra! hn
    obtain ⟨q,hq⟩ := ((poisson_inverse_sum_diverges hα (hS 0)).eventually
      (eventually_gt_atTop (0:ℝ))).exists
    have he (j : ℕ) : (ω j).1 = 0 := by have := hn j; omega
    simp [he] at hq
  let j := Nat.find hne
  obtain ⟨i,hi,hmin⟩ := Finset.exists_min_image (Finset.range (ω j).1)
    (location α ω j) ⟨0, Finset.mem_range.mpr (Nat.find_spec hne)⟩
  refine ⟨j,i,Finset.mem_range.mp hi,?_⟩
  intro k l hl
  have hj : j ≤ k := Nat.find_min' hne (by omega)
  rcases hj.eq_or_lt with he | hlt
  · subst k
    exact hmin l (Finset.mem_range.mpr hl)
  · have hcast : (j : ℝ) + 1 ≤ (k : ℝ) := by exact_mod_cast hlt
    exact ((hloc j i).2.le.trans hcast).trans (hloc k l).1.le

private theorem steep_of_point (hα : 1 < α)
    (hS : ∀ v, Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop
      (𝓝 (poissonScoreLimit α ω v))) {j i : ℕ} (hi : i < (ω j).1)
    (hm : 0 < location α ω j i)
    (hf : ∀ v, poissonFeasible α ω v ↔ -location α ω j i < v) (B : ℝ) :
    ∃ v < 0, poissonFeasible α ω v ∧ B < poissonScoreLimit α ω v := by
  let m := location α ω j i
  let S := poissonScoreLimit α ω
  let C := |(B - S 0)/(α-1)| + m⁻¹ + 1
  change 0 < m at hm
  have hC : 0 < C := by positivity
  let δ := min (m/2) C⁻¹
  have hδ : 0 < δ := lt_min (by positivity) (by positivity)
  let v := -m + δ
  have hv : v < 0 := by
    have : δ ≤ m/2 := min_le_left _ _
    dsimp [v]; linarith
  have hvf := (hf v).mpr (by change -m < -m + δ; linarith)
  have hf0 := (hf 0).mpr (by change -m < 0; linarith)
  refine ⟨v,hv,hvf,?_⟩
  have hnon (k l : ℕ) (hl : l ∈ Finset.range (ω k).1) : 0 ≤
      (location α ω k l + v)⁻¹ - (location α ω k l + 0)⁻¹ :=
    sub_nonneg.mpr ((inv_le_inv₀ (hf0 k l (Finset.mem_range.mp hl))
      (hvf k l (Finset.mem_range.mp hl))).mpr (by linarith))
  have h1 := Finset.single_le_sum (f := fun l ↦
    (location α ω j l + v)⁻¹ - (location α ω j l + 0)⁻¹)
    (hnon j) (Finset.mem_range.mpr hi)
  have h2 := Finset.single_le_sum (f := fun k ↦ ∑ l ∈ Finset.range (ω k).1,
    ((location α ω k l + v)⁻¹ - (location α ω k l + 0)⁻¹))
    (fun k _ ↦ Finset.sum_nonneg (hnon k))
    (Finset.mem_range.mpr (show j < j+1 by omega))
  have hlow := (mul_le_mul_of_nonneg_left (h1.trans h2) (sub_nonneg.mpr hα.le)).trans
    (score_limit_diff_lower hα hS hvf hf0 hv.le (j+1))
  change (α-1) * ((m+v)⁻¹ - (m+0)⁻¹) ≤ S v - S 0 at hlow
  rw [show m+v = δ by dsimp [v]; ring, add_zero] at hlow
  have hδC : C ≤ δ⁻¹ := by
    rw [← inv_inv C]
    exact (inv_le_inv₀ (inv_pos.mpr hC) hδ).mpr (min_le_right _ _)
  have hlt : (B-S 0)/(α-1) < δ⁻¹-m⁻¹ := by
    dsimp [C] at hδC
    linarith [le_abs_self ((B-S 0)/(α-1))]
  have hb := (div_lt_iff₀ (sub_pos.mpr hα)).mp hlt
  change B < S v
  linarith

theorem poissonContrast_ae (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α, PoissonContrast α ω := by
  filter_upwards [poisson_path_limit hα hα2,poissonScore_path_convergence hα hα2,
    poisson_location_support (show 0 < α by linarith),
    poisson_ae_inverse_square_counts hα hα2] with ω hw hpath hloc hc
  obtain ⟨S,hS,hcont⟩ := hpath
  have he : poissonScoreLimit α ω = S := funext fun v ↦ (hS v).limsup_eq
  rw [← he] at hcont hS
  obtain ⟨j,i,hi,hmin⟩ := first_point hα hloc hS
  let m := location α ω j i
  have hm : 0 < m := (Nat.cast_nonneg j).trans_lt (hloc j i).1
  have hf (v : ℝ) : poissonFeasible α ω v ↔ -m < v := by
    constructor
    · intro hv
      change -location α ω j i < v
      linarith [hv j i hi]
    · intro hv k l hl
      change -location α ω j i < v at hv
      linarith [hmin k l hl]
  have hf0 := (hf 0).mpr (by linarith)
  let D := {v | poissonFeasible α ω v}
  have heD : D = Ioi (-m) := Set.ext hf
  have ho : IsOpen D := heD.symm ▸ isOpen_Ioi
  have hs : ContinuousOn (poissonScoreLimit α ω) D := by
    intro v hv
    apply ContinuousAt.continuousWithinAt
    apply (hcont (|v|+1) (by positivity)).continuousAt
    exact inter_mem (s := {t : ℝ | |t| ≤ |v| + 1}) (mem_of_superset
      ((continuous_abs.continuousAt (x := v)).preimage_mem_nhds
        (Iio_mem_nhds (show |v| < |v|+1 by linarith)))
      (fun _ ht ↦ le_of_lt ht)) (ho.mem_nhds hv)
  have hd (v : ℝ) (hv : poissonFeasible α ω v) :
      HasDerivAt (poissonLogLimit α ω) (poissonScoreLimit α ω v) v :=
    intervalIntegral.integral_hasDerivAt_right
      (score_continuousOn_uIcc hcont hf0 hv).intervalIntegrable
      (hs.stronglyMeasurableAtFilter ho v hv) (hs.continuousAt (ho.mem_nhds hv))
  refine ⟨⟨m,hm,hf⟩,steep_of_point hα hS hi hm hf, hs,hw.2.2.1,
    ⟨hw.1,hw.2.1⟩,hd,?_⟩
  intro K hK
  let T := Icc (-K) K ∩ D
  have hconv : Convex ℝ T := (convex_Icc _ _).inter (heD.symm ▸ convex_Ioi _)
  have ht0 : (0 : ℝ) ∈ T := ⟨abs_le.mp (by simpa using hK), hf0⟩
  have hu := poissonScore_uniform_path hα ω hloc hc (hS 0) hK
  apply Metric.tendstoUniformlyOn_iff.mpr
  intro ε hε
  have hδ : 0 < ε/(K+1) := by positivity
  filter_upwards [Metric.tendstoUniformlyOn_iff.mp hu _ hδ] with q hq
  intro v hv
  have hh := Convex.norm_image_sub_le_of_norm_hasDerivWithin_le (s := T)
    (f := fun t ↦ poissonLogLimit α ω t - poissonLog α ω (2^q) t)
    (f' := fun t ↦ poissonScoreLimit α ω t - poissonScore α ω (2^q) t)
    (C := ε/(K+1))
    (fun t ht ↦ ((hd t ht.2).sub (poissonLog_deriv ω (2^q)
      (fun k _ l _ ↦ (Nat.cast_nonneg k).trans_lt (hloc k l).1) ht.2)).hasDerivWithinAt)
    (fun t ht ↦ by rw [← dist_eq_norm]; exact (hq t (abs_le.mpr ht.1)).le)
    hconv ht0 (show v ∈ T from ⟨abs_le.mp hv.1,hv.2⟩)
  have he0 : poissonLogLimit α ω 0 - poissonLog α ω (2^q) 0 = 0 := by
    simp [poissonLogLimit,poissonLog]
  rw [he0,sub_zero,sub_zero,Real.norm_eq_abs v] at hh
  rw [dist_eq_norm]
  apply hh.trans_lt
  rw [div_mul_eq_mul_div]
  apply (div_lt_iff₀ (by positivity : 0 < K+1)).mpr
  exact mul_lt_mul_of_pos_left (by linarith [hv.1]) hε

theorem PoissonContrast.zero (h : PoissonContrast α ω) : poissonFeasible α ω 0 := by
  obtain ⟨m,hm,hf⟩ := h.clearance
  exact (hf 0).mpr (by linarith)

theorem PoissonContrast.up (h : PoissonContrast α ω) {x y : ℝ}
    (hx : poissonFeasible α ω x) (hxy : x ≤ y) : poissonFeasible α ω y := by
  obtain ⟨m,_,hf⟩ := h.clearance
  exact (hf y).mpr (((hf x).mp hx).trans_le hxy)

namespace PoissonPair

/-- Constraint on two endpoint displacements, allowing different exponents.
The cases c=1 and c=-1 give radius and location respectively. -/
@[expose] def domain (α β c : ℝ) (x y : PoissonSpace) : Set ℝ :=
  {t | poissonFeasible α x (c*t) ∧ poissonFeasible β y t}

@[expose] noncomputable def logLik (α β c : ℝ) (x y : PoissonSpace) (t : ℝ) : ℝ :=
  poissonLogLimit α x (c*t) + poissonLogLimit β y t

@[expose] noncomputable def score (α β c : ℝ) (x y : PoissonSpace) (t : ℝ) : ℝ :=
  c * poissonScoreLimit α x (c*t) + poissonScoreLimit β y t

variable {β c : ℝ} {x y : PoissonSpace}

theorem convex (hx : PoissonContrast α x) (hy : PoissonContrast β y) (c : ℝ) :
    Convex ℝ (domain α β c x y) := by
  intro t ht u hu a b ha hb hab
  refine ⟨?_, hy.convex ht.2 hu.2 ha hb hab⟩
  rw [smul_eq_mul,smul_eq_mul,show c * (a*t+b*u) = a • (c*t) + b • (c*u) by
    simp only [smul_eq_mul]; ring]
  exact hx.convex ht.1 hu.1 ha hb hab

theorem continuousOn_score (hx : PoissonContrast α x) (hy : PoissonContrast β y) (c : ℝ) :
    ContinuousOn (score α β c x y) (domain α β c x y) :=
  ((hx.scoreCont.comp (f := fun t ↦ c*t) (by fun_prop)
      (show MapsTo (fun t ↦ c*t) (domain α β c x y) _ from fun _ ht ↦ ht.1)).const_mul c).add
    (hy.scoreCont.mono (fun _ ht ↦ ht.2))

theorem deriv (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    {t : ℝ} (ht : t ∈ domain α β c x y) :
    HasDerivAt (logLik α β c x y) (score α β c x y t) t := by
  have h := ((hx.hasDerivAt _ ht.1).comp t ((hasDerivAt_id' t).const_mul c)).add
    (hy.hasDerivAt t ht.2)
  rw [mul_one,mul_comm] at h
  exact h

theorem score_strictAnti (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) : StrictAntiOn (score α β c x y) (domain α β c x y) := by
  intro t ht u hu htu
  apply add_lt_add _ (hy.scoreAnti ht.2 hu.2 htu)
  rcases hc.lt_or_gt with h | h
  · exact mul_lt_mul_of_neg_left (hx.scoreAnti hu.1 ht.1 (mul_lt_mul_of_neg_left htu h)) h
  · exact mul_lt_mul_of_pos_left (hx.scoreAnti ht.1 hu.1 (mul_lt_mul_of_pos_left htu h)) h

theorem strictConcaveOn (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) : StrictConcaveOn ℝ (domain α β c x y) (logLik α β c x y) := by
  apply StrictAntiOn.strictConcaveOn_of_deriv (convex hx hy c)
    (fun _ ht ↦ (deriv hx hy ht).continuousAt.continuousWithinAt)
  intro t ht u hu htu
  rw [(deriv hx hy (interior_subset ht)).deriv, (deriv hx hy (interior_subset hu)).deriv]
  exact score_strictAnti hx hy hc (interior_subset ht) (interior_subset hu) htu

private theorem lower (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) : ∃ t ∈ domain α β c x y, 0 < score α β c x y t := by
  obtain ⟨s,hs,hsf,hsy⟩ := hy.steep (-(c * poissonScoreLimit α x 0))
  rcases hc.lt_or_gt with h | h
  · have hpos := mul_pos_of_neg_of_neg h hs
    have hf := hx.up hx.zero hpos.le
    have hh := mul_lt_mul_of_neg_left (hx.scoreAnti hx.zero hf hpos) h
    exact ⟨s,⟨hf,hsf⟩,by unfold score; linarith⟩
  · obtain ⟨u,hu,huf,hux⟩ := hx.steep (-poissonScoreLimit β y 0 / c)
    have hux' := (div_lt_iff₀ h).mp hux
    rcases le_total u (c*s) with hle | hle
    · have hf := hx.up huf hle
      have hh := mul_lt_mul_of_pos_left (hx.scoreAnti hf hx.zero (mul_neg_of_pos_of_neg h hs)) h
      exact ⟨s,⟨hf,hsf⟩, by unfold score; linarith⟩
    · have he : c*(u/c) = u := by field_simp
      have hf : poissonFeasible β y (u/c) := hy.up hsf ((le_div_iff₀ h).mpr (by rwa [mul_comm]))
      have hh := hy.scoreAnti hf hy.zero (div_neg_of_neg_of_pos hu h)
      refine ⟨u/c,⟨he.symm ▸ huf,hf⟩,?_⟩
      unfold score
      rw [he]
      linarith

private theorem upper (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) : ∃ t ∈ domain α β c x y, score α β c x y t ≤ 0 := by
  rcases hc.lt_or_gt with h | h
  · obtain ⟨u,hu,huf,hux⟩ := hx.steep (-poissonScoreLimit β y 0 / c)
    have he : c*(u/c) = u := by field_simp
    have hpos := div_pos_of_neg_of_neg hu h
    have hf := hy.up hy.zero hpos.le
    have hh := hy.scoreAnti hy.zero hf hpos
    refine ⟨u/c,⟨he.symm ▸ huf,hf⟩,?_⟩
    unfold score
    rw [he]
    linarith [(div_lt_iff_of_neg h).mp hux]
  · let t := max (poissonRoot α x / c) (poissonRoot β y)
    have hxle : poissonRoot α x ≤ c*t := by
      rw [mul_comm]; exact (div_le_iff₀ h).mp (le_max_left _ _)
    have hyle : poissonRoot β y ≤ t := le_max_right _ _
    have hxf := hx.up hx.root.1 hxle
    have hyf := hy.up hy.root.1 hyle
    have hx0 := hx.scoreAnti.antitoneOn hx.root.1 hxf hxle
    have hy0 := hy.scoreAnti.antitoneOn hy.root.1 hyf hyle
    rw [hx.root.2] at hx0
    rw [hy.root.2] at hy0
    exact ⟨t,⟨hxf,hyf⟩,add_nonpos (mul_nonpos_of_nonneg_of_nonpos h.le hx0) hy0⟩

theorem isOpen (hx : PoissonContrast α x) (hy : PoissonContrast β y) (c : ℝ) :
    IsOpen (domain α β c x y) := by
  obtain ⟨m,_,hm⟩ := hx.clearance
  obtain ⟨n,_,hn⟩ := hy.clearance
  simp only [domain,hm,hn]
  exact (isOpen_lt continuous_const (continuous_const.mul continuous_id')).inter isOpen_Ioi

theorem exists_zero (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) : ∃ t ∈ domain α β c x y, score α β c x y t = 0 := by
  obtain ⟨a,ha,hsa⟩ := lower hx hy hc
  obtain ⟨b,hb,hsb⟩ := upper hx hy hc
  have hab : a ≤ b := by
    by_contra! h
    exact (score_strictAnti hx hy hc hb ha h).not_ge (hsb.trans hsa.le)
  have hsub := (convex hx hy c).ordConnected.out ha hb
  obtain ⟨t,ht,he⟩ := intermediate_value_Icc' hab ((continuousOn_score hx hy c).mono hsub)
    (show (0:ℝ) ∈ Icc (score α β c x y b) (score α β c x y a) from ⟨hsb,hsa.le⟩)
  exact ⟨t,hsub ht,he⟩

@[expose] def pos (α β c t : ℝ) : Set (PoissonSpace × PoissonSpace) :=
  {p | t ∈ domain α β c p.1 p.2 ∧ 0 < score α β c p.1 p.2 t}

theorem measurableSet_pos (α β c t : ℝ) : MeasurableSet (pos α β c t) :=
  (((measurableSet_poissonFeasible α (c*t)).preimage measurable_fst).inter
    ((measurableSet_poissonFeasible β t).preimage measurable_snd)).inter
    (measurableSet_lt measurable_const
      ((((measurable_poissonScoreLimit α (c*t)).comp measurable_fst).const_mul c).add
        ((measurable_poissonScoreLimit β t).comp measurable_snd)))

open Classical in
/-- Countable selector, using only feasible tests with strictly positive score. -/
@[expose] noncomputable def root (α β c : ℝ) (p : PoissonSpace × PoissonSpace) : ℝ :=
  (⨆ q : ℚ, if p ∈ pos α β c q then ((q:ℝ):EReal) else ⊥).toReal

theorem measurable_root (α β c : ℝ) : Measurable (root α β c) := by
  unfold root
  apply Measurable.ereal_toReal
  apply Measurable.iSup
  intro q
  exact measurable_const.piecewise (measurableSet_pos α β c q) measurable_const

theorem root_eq (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) {t : ℝ} (ht : t ∈ domain α β c x y) (hs : score α β c x y t = 0) :
    root α β c (x,y) = t := by
  classical
  have hanti := score_strictAnti hx hy hc
  have he : (⨆ q : ℚ, if (x,y) ∈ pos α β c q then ((q:ℝ):EReal) else ⊥) = (t:EReal) := by
    apply le_antisymm
    · apply iSup_le
      intro q
      split_ifs with hq
      · apply EReal.coe_le_coe
        by_contra! h
        exact (hanti ht hq.1 h).not_ge (hs.le.trans hq.2.le)
      · exact bot_le
    · by_contra! h
      obtain ⟨q,hq,huq⟩ := EReal.exists_rat_btwn_of_lt h
      have huq' : (q:ℝ) < t := EReal.coe_lt_coe_iff.mp huq
      obtain ⟨a,ha,has⟩ := lower hx hy hc
      have hat : a < t := by
        by_contra! h'
        exact has.not_ge ((hanti.antitoneOn ht ha h').trans hs.le)
      obtain ⟨r,hr,hrt⟩ := exists_rat_btwn (max_lt huq' hat)
      have hrf := (convex hx hy c).ordConnected.out ha ht
        (show (r : ℝ) ∈ Icc a t from ⟨(le_max_right _ _).trans hr.le,hrt.le⟩)
      have hm : (x,y) ∈ pos α β c r := ⟨hrf,hs.ge.trans_lt (hanti hrf ht hrt)⟩
      have hle := le_iSup (fun s : ℚ ↦ if (x,y) ∈ pos α β c s then
        ((s:ℝ):EReal) else ⊥) r
      rw [ite_eq_left hm] at hle
      exact hq.not_ge ((EReal.coe_le_coe ((le_max_left _ _).trans hr.le)).trans hle)
  unfold root
  rw [he]
  rfl

theorem root_mem (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) : root α β c (x,y) ∈ domain α β c x y := by
  obtain ⟨t,ht,hs⟩ := exists_zero hx hy hc
  rwa [root_eq hx hy hc ht hs]

theorem score_root (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) : score α β c x y (root α β c (x,y)) = 0 := by
  obtain ⟨t,ht,hs⟩ := exists_zero hx hy hc
  rwa [root_eq hx hy hc ht hs]

theorem continuousOn (hx : PoissonContrast α x) (hy : PoissonContrast β y) (c : ℝ) :
    ContinuousOn (logLik α β c x y) (domain α β c x y) :=
  fun _ ht ↦ (deriv hx hy ht).continuousAt.continuousWithinAt

theorem strict_max (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) {t : ℝ} (ht : t ∈ domain α β c x y) (hne : t ≠ root α β c (x, y)) :
    logLik α β c x y t < logLik α β c x y (root α β c (x,y)) := by
  have hr := root_mem hx hy hc
  have hz := score_root hx hy hc
  have hanti := score_strictAnti hx hy hc
  rcases hne.lt_or_gt with h | h
  · have hsub := (convex hx hy c).ordConnected.out ht hr
    obtain ⟨u,hu,he⟩ := exists_hasDerivAt_eq_slope _ (score α β c x y) h
      ((continuousOn hx hy c).mono hsub)
      (fun _ hv ↦ deriv hx hy (hsub (Ioo_subset_Icc_self hv)))
    have hh := hz.ge.trans_lt (hanti (hsub (Ioo_subset_Icc_self hu)) hr hu.2)
    rw [he] at hh
    exact sub_pos.mp ((lt_div_iff₀ (sub_pos.mpr h)).mp hh |>.trans_eq' (zero_mul _))
  · have hsub := (convex hx hy c).ordConnected.out hr ht
    obtain ⟨u,hu,he⟩ := exists_hasDerivAt_eq_slope _ (score α β c x y) h
      ((continuousOn hx hy c).mono hsub)
      (fun _ hv ↦ deriv hx hy (hsub (Ioo_subset_Icc_self hv)))
    have hh := (hanti hr (hsub (Ioo_subset_Icc_self hu)) hu.1).trans_eq hz
    rw [he] at hh
    exact sub_neg.mp (((div_lt_iff₀ (sub_pos.mpr h)).mp hh).trans_eq (zero_mul _))


/-- A fixed threshold test for the constrained maximum. Failure of the right
clearance always means the maximum lies above the test. Failure of the left
clearance has this interpretation only when the two movements have equal sign. -/
theorem root_tail (hx : PoissonContrast α x) (hy : PoissonContrast β y)
    (hc : c ≠ 0) (t : ℝ) : t < root α β c (x,y) ↔
      ¬ poissonFeasible β y t ∨ (0 < c ∧ ¬ poissonFeasible α x (c*t)) ∨ (x,y) ∈ pos α β c t := by
  have hr := root_mem hx hy hc
  have hz := score_root hx hy hc
  have hanti := score_strictAnti hx hy hc
  constructor
  · intro ht
    by_cases hf : poissonFeasible β y t
    · right
      by_cases hg : poissonFeasible α x (c*t)
      · exact Or.inr ⟨⟨hg,hf⟩,hz.ge.trans_lt (hanti ⟨hg,hf⟩ hr ht)⟩
      · rcases hc.lt_or_gt with h | h
        · exact (hg (hx.up hr.1 (mul_lt_mul_of_neg_left ht h).le)).elim
        · exact Or.inl ⟨h,hg⟩
    · exact Or.inl hf
  · rintro (hf | ⟨h,hg⟩ | ⟨hm,hs⟩) <;> by_contra! ht
    · exact hf (hy.up hr.2 ht)
    · exact hg (hx.up hr.1 (mul_le_mul_of_nonneg_left ht h.le))
    · exact hs.not_ge ((hanti.antitoneOn hr hm ht).trans hz.le)

/-- An independent pair of fractional paths gives an atomless constrained
argmax. Conditioning on the left process turns equality with a fixed test
into one feasible score level on the right. -/
theorem root_no_atom (hα : 1 < α) (hα2 : α < 2) (hβ : 1 < β) (hβ2 : β < 2)
    (hc : c ≠ 0) (t : ℝ) :
    ∀ᵐ p ∂(poissonLaw α).prod (poissonLaw β), root α β c p ≠ t := by
  have := poissonLaw_probability β
  apply (Measure.ae_prod_iff_ae_ae
    (measurableSet_eq_fun (measurable_root α β c) (measurable_const (a := t))).compl).mpr
  filter_upwards [poissonContrast_ae hα hα2] with x hx
  have hn : ∀ᵐ y ∂poissonLaw β, ¬(poissonFeasible β y t ∧
      poissonScoreLimit β y t = -(c * poissonScoreLimit α x (c*t))) := by
    rw [ae_iff]
    simpa only [not_not] using
      poisson_score_level_no_atom hβ hβ2 t (-(c * poissonScoreLimit α x (c*t)))
  filter_upwards [poissonContrast_ae hβ hβ2, hn] with y hy h
  intro he
  have hr := root_mem hx hy hc
  have hz := score_root hx hy hc
  rw [he] at hr hz
  unfold score at hz
  exact h ⟨hr.2,by linarith⟩

end PoissonPair

end Asymptotics.Edge

end
