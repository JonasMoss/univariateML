module

public import Asymptotics.Families.FKMLFractionalMLE
import all Asymptotics.Families.FKMLWindows
import Mathlib.Analysis.MeanInequalitiesPow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform parameter Hölder continuity of the fractional FKML density

A lower bound on the quantile slope controls the clamped inverse even
when an observation crosses an endpoint. In probability coordinates the
density is a scaled parallel sum of two positive powers. Variation of the
exponents costs only a Lipschitz factor on a fixed neighborhood.

## Deviations

Both true shapes are strictly between one half and one. The estimates
are local in the parameters and uniform in the observation.
-/

public section
noncomputable section

open Real Set Filter Topology

namespace Asymptotics.FKMLFractional

namespace Holder

variable {a b x y t r γ : ℝ}

private theorem pow_exp_aux (hx : x ∈ Icc (0 : ℝ) 1) (hg : 0 < γ)
    (ha : γ ≤ a) (hab : a ≤ b) : |x ^ a - x ^ b| ≤ γ⁻¹ * |a - b| := by
  have ha0 := hg.trans_le ha
  have hb0 := ha0.trans_le hab
  rcases hx.1.eq_or_lt with h | h
  · subst x
    rw [zero_rpow ha0.ne', zero_rpow hb0.ne', sub_self, abs_zero]
    positivity
  rw [abs_of_nonneg (sub_nonneg.mpr (rpow_le_rpow_of_exponent_ge h hx.2 hab)),
    abs_of_nonpos (sub_nonpos.mpr hab), neg_sub]
  have hlog := Real.log_nonpos h.le hx.2
  have h1 : x ^ a * (-log x) ≤ γ⁻¹ := by
    have hl := log_le_sub_one_of_pos (show 0 < (x ^ a)⁻¹ by positivity)
    rw [log_inv, log_rpow h] at hl
    have h2 : γ * (-log x) ≤ (x ^ a)⁻¹ := by
      nlinarith [mul_le_mul_of_nonneg_right ha (neg_nonneg.mpr hlog)]
    rw [← one_div, le_div_iff₀ hg]
    rw [← one_div] at h2
    have h3 := (le_div_iff₀ (by positivity : 0 < x ^ a)).mp h2
    linarith only [h3]
  have h2 := Real.add_one_le_exp (log x * (b - a))
  rw [← rpow_def_of_pos h, rpow_sub h] at h2
  have h3 := (le_div_iff₀ (show 0 < x ^ a by positivity)).mp h2
  nlinarith only [h3, mul_le_mul_of_nonneg_right h1 (sub_nonneg.mpr hab)]

private theorem pow_exp (hx : x ∈ Icc (0 : ℝ) 1) (hg : 0 < γ)
    (ha : γ ≤ a) (hb : γ ≤ b) : |x ^ a - x ^ b| ≤ γ⁻¹ * |a - b| := by
  rcases le_total a b with h | h
  · exact pow_exp_aux hx hg ha h
  rw [abs_sub_comm, abs_sub_comm a]
  exact pow_exp_aux hx hg hb h

private theorem pow_base (hx : x ∈ Icc (0 : ℝ) 1) (hy : y ∈ Icc (0 : ℝ) 1)
    (hg : 0 < γ) (ha : γ ≤ a) (ha1 : a ≤ 1) :
    |x ^ a - y ^ a| ≤ |x - y| ^ γ := by
  have h0 := hg.le.trans ha
  have h : |x - y| ≤ 1 := abs_le.mpr (by constructor <;> linarith [hx.1,hx.2,hy.1,hy.2])
  refine le_trans ?_ (rpow_le_rpow_of_exponent_ge' (abs_nonneg _) h hg.le ha)
  apply abs_sub_le_iff.mpr
  constructor
  · rw [sub_le_iff_le_add]
    refine (Real.rpow_le_rpow hx.1 (sub_le_iff_le_add.mp (le_abs_self (x-y))) h0).trans
      (Real.rpow_add_le_add_rpow (abs_nonneg _) hy.1 h0 ha1)
  · rw [abs_sub_comm, sub_le_iff_le_add]
    refine (Real.rpow_le_rpow hy.1 (sub_le_iff_le_add.mp (le_abs_self (y-x))) h0).trans
      (Real.rpow_add_le_add_rpow (abs_nonneg _) hx.1 h0 ha1)

private def A (t r : ℝ) (q : Chart) := (1 + q.2.1 / q.2.2) / spanUnits t r q
private def B (t r : ℝ) (q : Chart) := A t r q * q.1.1
private def C (q : Chart) := q.2.1 / q.2.2
private def D (t r : ℝ) (q : Chart) := (1 / q.2.1 + 1 / q.2.2) / spanUnits t r q

private def H (t r p : ℝ) (q : Chart) (u : ℝ) :=
  gap q.2.1 q.2.2 u - (A t r q * gap t r (inside p) + B t r q)

private structure Good (t r γ : ℝ) (q : Chart) : Prop where
  a : q.2.1 ∈ Ioo (1 / 2 : ℝ) (1 - γ)
  b : q.2.2 ∈ Ioo (1 / 2 : ℝ) (1 - γ)
  L : 1 < spanUnits t r q

private theorem good_ball (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ γ > 0, ∃ R > 0, R < (1/2 : ℝ) ∧ ∀ q ∈ Metric.ball (truth t r) R, Good t r γ q := by
  obtain ⟨γ,hg,hg'⟩ := exists_between
    (lt_min (sub_pos.mpr ht.2) (sub_pos.mpr hr.2))
  have ha : Continuous (fun q : Chart ↦ q.2.1) := by fun_prop
  have hb : Continuous (fun q : Chart ↦ q.2.2) := by fun_prop
  have hL : Continuous (spanUnits t r) := by unfold spanUnits; fun_prop
  have hL' : 1 < spanUnits t r (truth t r) := by
    simp [spanUnits,truth,div_pos (show 0 < t by linarith [ht.1]) (show 0 < r by linarith [hr.1])]
  have h : ∀ᶠ q in 𝓝 (truth t r), Good t r γ q ∧ q ∈ Metric.ball (truth t r) (1/4) := by
    filter_upwards [ha.continuousAt (x := truth t r) (Ioo_mem_nhds ht.1
      (show t < 1 - γ by linarith [(lt_min_iff.mp hg').1])),
      hb.continuousAt (x := truth t r) (Ioo_mem_nhds hr.1
      (show r < 1 - γ by linarith [(lt_min_iff.mp hg').2])),
      hL.continuousAt (x := truth t r) (Ioi_mem_nhds hL'),
      Metric.ball_mem_nhds (truth t r) (by norm_num : (0 : ℝ) < 1/4)] with q h₁ h₂ h₃ h₄
    exact ⟨⟨h₁,h₂,h₃⟩,h₄⟩
  obtain ⟨R,hR,hsub⟩ := Metric.mem_nhds_iff.mp h
  exact ⟨γ,hg,min R (1/4),lt_min hR (by norm_num),lt_of_le_of_lt (min_le_right _ _) (by norm_num),
    fun q hq ↦ (hsub (Metric.ball_subset_ball (min_le_left _ _) hq)).1⟩

private def coeff (t r : ℝ) (q : Chart) : Chart := ((A t r q,B t r q),C q,D t r q)

variable {q z : Chart} {p u v : ℝ}

private theorem Good.a0 (hq : Good t r γ q) : 0 < q.2.1 := by linarith [hq.a.1]
private theorem Good.b0 (hq : Good t r γ q) : 0 < q.2.2 := by linarith [hq.b.1]
private theorem Good.L0 (hq : Good t r γ q) : 0 < spanUnits t r q := by linarith [hq.L]

private theorem coeff_lip {R : ℝ} (h : ∀ q ∈ Metric.ball (truth t r) R, Good t r γ q)
    (hR : 0 < R) :
    ∃ K > 0, ∀ q ∈ Metric.ball (truth t r) (R/2), ∀ z ∈ Metric.ball (truth t r) (R/2),
      ‖coeff t r q - coeff t r z‖ ≤ K * ‖q-z‖ := by
  have hd : ContDiffOn ℝ 1 (coeff t r) (Metric.closedBall (truth t r) (R/2)) := by
    intro q hq
    have hq' := h _ (Metric.closedBall_subset_ball (half_lt_self hR) hq)
    apply ContDiffAt.contDiffWithinAt
    have hL := hq'.L0.ne'
    have ha := hq'.a0.ne'
    have hb := hq'.b0.ne'
    unfold coeff B A C D spanUnits at *
    fun_prop (disch := assumption)
  obtain ⟨K,hK⟩ := hd.exists_lipschitzOnWith one_ne_zero (convex_closedBall _ _)
    (isCompact_closedBall _ _)
  refine ⟨K+1,by positivity,fun q hq z hz ↦ ?_⟩
  have he := hK.dist_le_mul q (Metric.ball_subset_closedBall hq)
    z (Metric.ball_subset_closedBall hz)
  rw [dist_eq_norm, dist_eq_norm] at he
  exact he.trans (by gcongr; linarith)

private theorem coord (q z : Chart) : |q.1.1-z.1.1| ≤ ‖q-z‖ ∧
    |q.1.2-z.1.2| ≤ ‖q-z‖ ∧ |q.2.1-z.2.1| ≤ ‖q-z‖ ∧ |q.2.2-z.2.2| ≤ ‖q-z‖ := by
  simp [Prod.norm_def,Real.norm_eq_abs]

private theorem mirror (hu : u ∈ Icc (0 : ℝ) 1) : 1-u ∈ Icc (0 : ℝ) 1 :=
  ⟨sub_nonneg.mpr hu.2,sub_le_self _ hu.1⟩

private theorem residual_lip (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hg : 0 < γ) (hq : Good t r γ q) (hz : Good t r γ z) {K : ℝ}
    (h : ‖coeff t r q - coeff t r z‖ ≤ K * ‖q - z‖) (p : ℝ) (hu : u ∈ Icc (0 : ℝ) 1) :
    |H t r p q u - H t r p z u| ≤ (6 + 5*K) * ‖q-z‖ := by
  obtain ⟨ha,hb,hc,_⟩ := coord (coeff t r q) (coeff t r z)
  simp only [coeff] at ha hb hc
  have h1 := (pow_exp hu (by norm_num : (0 : ℝ) < 1/2) hq.a.1.le hz.a.1.le).trans
    (mul_le_mul_of_nonneg_left (coord q z).2.2.1 (by positivity))
  have h2 := (pow_exp (mirror hu) (by norm_num : (0 : ℝ) < 1/2) hq.b.1.le hz.b.1.le).trans
    (mul_le_mul_of_nonneg_left (coord q z).2.2.2 (by positivity))
  have h3 : |C q| ≤ 2 := by
    unfold C
    rw [abs_of_pos (div_pos hq.a0 hq.b0),div_le_iff₀ hq.b0]
    linarith [hq.a.2,hq.b.1]
  have h4 : |1 - (1-u) ^ z.2.2| ≤ 1 := by
    rw [abs_of_nonneg (sub_nonneg.mpr (rpow_le_one (mirror hu).1 (mirror hu).2 hz.b0.le))]
    exact sub_le_self _ (rpow_nonneg (mirror hu).1 _)
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have h5 : |gap t r (inside p)| ≤ 3 := by
    have hi := gap_inside ht0 hr0 (inside_mem p)
    rw [abs_of_pos hi.1]
    have he : t / r < 2 := (div_lt_iff₀ hr0).mpr (by linarith [ht.2,hr.1])
    linarith [hi.2]
  have eq (q : Chart) (h0 : 0 < q.2.2) :
      gap q.2.1 q.2.2 u = u ^ q.2.1 + C q * (1 - (1-u)^q.2.2) := by
    unfold gap FKMLWindows.opposite C
    rw [ite_eq_right h0.ne']
    ring
  unfold H
  rw [eq q hq.b0, eq z hz.b0]
  have eq' : u ^ q.2.1 + C q * (1 - (1-u)^q.2.2) - (A t r q * gap t r (inside p) + B t r q)
      - (u ^ z.2.1 + C z * (1 - (1-u)^z.2.2) - (A t r z * gap t r (inside p) + B t r z)) =
      (u ^ q.2.1 - u ^ z.2.1) + C q * ((1-u)^z.2.2 - (1-u)^q.2.2) +
      (C q-C z) * (1 - (1-u)^z.2.2) - (A t r q - A t r z) * gap t r (inside p) -
      (B t r q - B t r z) := by ring
  rw [eq']
  rw [abs_sub_comm] at h2
  refine (abs_sub _ _).trans ?_
  refine (add_le_add (abs_sub _ _) (hb.trans h)).trans ?_
  refine (add_le_add (add_le_add (abs_add_le _ _) le_rfl) le_rfl).trans ?_
  refine (add_le_add (add_le_add (add_le_add (abs_add_le _ _) le_rfl) le_rfl) le_rfl).trans ?_
  simp only [abs_mul]
  have h6 := mul_le_mul h3 h2 (abs_nonneg _) (by norm_num)
  have h7 := mul_le_mul (hc.trans h) h4 (abs_nonneg _) ((abs_nonneg _).trans (hc.trans h))
  have h8 := mul_le_mul (ha.trans h) h5 (abs_nonneg _) ((abs_nonneg _).trans (ha.trans h))
  linarith only [h1,h6,h7,h8]

private theorem lower (hg : 0 < γ) (hq : Good t r γ q) (p : ℝ)
    (hu : u ∈ Icc (0 : ℝ) 1) (hv : v ∈ Icc (0 : ℝ) 1) (huv : u ≤ v) :
    1 / 2 * (v-u) ≤ H t r p q v - H t r p q u := by
  unfold H
  rw [sub_sub_sub_cancel_right]
  have hc : Continuous (gap q.2.1 q.2.2) := by
    unfold gap FKMLWindows.opposite
    simp only [ite_eq_right hq.b0.ne']
    fun_prop (disch := first | exact hq.a0.le | exact hq.b0.le | positivity [hq.a0, hq.b0])
  refine (convex_Icc (0 : ℝ) 1).mul_sub_le_image_sub_of_le_deriv
    hc.continuousOn ?_ ?_ u hu v hv huv
  · rw [interior_Icc]
    exact fun w hw ↦ (gap_deriv (r := q.2.2) hq.a0 hw).differentiableAt.differentiableWithinAt
  · rw [interior_Icc]
    intro w hw
    rw [(gap_deriv hq.a0 hw).deriv]
    unfold jac
    refine hq.a.1.le.trans (le_mul_of_one_le_right hq.a0.le ?_)
    exact (one_le_rpow_of_pos_of_le_one_of_nonpos hw.1 hw.2.le
      (show q.2.1 - 1 ≤ 0 by linarith [hq.a.2])).trans
      (le_add_of_nonneg_right (rpow_nonneg (sub_nonneg.mpr hw.2.le) _))

private def parallel (x y : ℝ) := x * y / (x + y)
private def shape (q : Chart) (u : ℝ) := parallel (u ^ (1-q.2.1)) ((1-u) ^ (1-q.2.2))

private structure Clamp (t r p : ℝ) (q : Chart) (u : ℝ) : Prop where
  mem : u ∈ Icc (0 : ℝ) 1
  left : 0 < u → H t r p q u ≤ 0
  right : u < 1 → 0 ≤ H t r p q u
  val : densityAt t r p q = D t r q * shape q u

private theorem clamp_exists (hg : 0 < γ) (hq : Good t r γ q) (p : ℝ) :
    ∃ u, Clamp t r p q u := by
  let d := gap t r (inside p) + q.1.1
  let L := spanUnits t r q
  have hL : 0 < L := hq.L0
  have hN : 0 < 1 + q.2.1/q.2.2 := by positivity [hq.a0,hq.b0]
  have hA : 0 < A t r q := div_pos hN hL
  have hH (u : ℝ) : H t r p q u = gap q.2.1 q.2.2 u - A t r q * d := by
    unfold H d B
    ring
  have hA' : A t r q * L = 1 + q.2.1/q.2.2 := div_mul_cancel₀ _ hL.ne'
  by_cases hd : 0 < d ∧ d < L
  · have hi : A t r q * d ∈ Ioo 0 (1 + q.2.1/q.2.2) :=
      ⟨mul_pos hA hd.1,(mul_lt_mul_of_pos_left hd.2 hA).trans_eq hA'⟩
    obtain ⟨u,hu,he⟩ := solve_gap hq.a0 hq.b0 hi
    have h0 : H t r p q u = 0 := by rw [hH,he,sub_self]
    refine ⟨u,Ioo_subset_Icc_self hu,fun _ ↦ h0.le,fun _ ↦ h0.ge,?_⟩
    have hc : cdfGap q.2.1 q.2.2 (A t r q * d) = u := by
      rw [← he]
      exact gap_cdf_eq hq.a0 _ hu
    unfold densityAt
    dsimp only
    rw [ite_eq_left hd]
    unfold endpointLog
    rw [add_zero,add_zero,show (1 + q.2.1/q.2.2)*d/L = A t r q * d by
      unfold A L; ring, hc]
    have hu0 := hu.1
    have hv0 := sub_pos.mpr hu.2
    unfold FKMLFractionalDensity.logDensity shape parallel D
    rw [exp_sub,exp_neg,exp_log (by positivity),exp_log (by positivity [hq.L0,hq.a0,hq.b0])]
    rw [show q.2.1 - 1 = -(1-q.2.1) by ring, show q.2.2 - 1 = -(1-q.2.2) by ring,
      rpow_neg hu0.le, rpow_neg hv0.le]
    have ha := Real.rpow_pos_of_pos hu0 (1-q.2.1)
    have hb := Real.rpow_pos_of_pos hv0 (1-q.2.2)
    field_simp
    ring
  have hz : densityAt t r p q = 0 := by
    unfold densityAt
    exact ite_eq_right hd
  rcases le_or_gt d 0 with h | h
  · refine ⟨0,⟨le_rfl,zero_le_one⟩,fun h ↦ False.elim (lt_irrefl _ h),fun _ ↦ ?_,?_⟩
    · rw [hH,show gap q.2.1 q.2.2 0 = 0 by
        simp [gap,FKMLWindows.opposite,hq.a0.ne',hq.b0.ne']]
      exact sub_nonneg.mpr (mul_nonpos_of_nonneg_of_nonpos hA.le h)
    · simp [hz,shape,parallel, Real.zero_rpow (show 1 - q.2.1 ≠ 0 by linarith [hq.a.2])]
  · refine ⟨1,⟨zero_le_one,le_rfl⟩,fun _ ↦ ?_,fun h ↦ False.elim (lt_irrefl _ h),?_⟩
    · rw [hH,show gap q.2.1 q.2.2 1 = 1 + q.2.1/q.2.2 by
        simp [gap,FKMLWindows.opposite,hq.b0.ne',div_eq_mul_inv],← hA']
      exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (le_of_not_gt fun he ↦ hd ⟨h,he⟩) hA.le)
    · simp [hz,shape,parallel, Real.zero_rpow (show 1 - q.2.2 ≠ 0 by linarith [hq.b.2])]

private theorem clamp_lip (hg : 0 < γ) (hq : Good t r γ q) (hz : Good t r γ z)
    (hu : Clamp t r p q u) (hv : Clamp t r p z v) {d : ℝ} (hd : 0 ≤ d)
    (h : ∀ w ∈ Icc (0 : ℝ) 1, |H t r p q w - H t r p z w| ≤ d) :
    |u-v| ≤ 2*d := by
  rcases lt_trichotomy u v with huv | huv | huv
  · rw [abs_of_neg (sub_neg.mpr huv)]
    have h0 := (abs_le.mp (h v hv.mem)).2
    linarith only [lower hg hq p hu.mem hv.mem huv.le, h0,
      hu.right (huv.trans_le hv.mem.2), hv.left (hu.mem.1.trans_lt huv)]
  · rw [huv, sub_self, abs_zero]
    positivity
  · rw [abs_of_pos (sub_pos.mpr huv)]
    have h0 := (abs_le.mp (h u hu.mem)).1
    linarith only [lower hg hz p hv.mem hu.mem huv.le, h0,
      hv.right (huv.trans_le hu.mem.2), hu.left (hv.mem.1.trans_lt huv)]

private theorem parallel_lip (ha : 0 ≤ a) (hb : 0 ≤ b) (hx : 0 ≤ x) (hy : 0 ≤ y)
    (hab : 0 < a + b) (hxy : 0 < x + y) :
    |parallel a b - parallel x y| ≤ |a-x| + |b-y| := by
  unfold parallel
  rw [div_sub_div _ _ hab.ne' hxy.ne', abs_div, abs_of_pos (mul_pos hab hxy),
    div_le_iff₀ (mul_pos hab hxy), show a*b*(x+y)-(a+b)*(x*y) =
      (a-x)*(b*y) + (b-y)*(a*x) by ring, add_mul]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul,abs_mul (b-y),abs_of_nonneg (mul_nonneg hb hy),abs_of_nonneg (mul_nonneg ha hx)]
  gcongr <;> linarith

private theorem shape_coords (hg : 0 < γ) (hq : Good t r γ q)
    (hu : u ∈ Icc (0 : ℝ) 1) :
    u ^ (1-q.2.1) ∈ Icc (0 : ℝ) 1 ∧ (1-u) ^ (1-q.2.2) ∈ Icc (0 : ℝ) 1 ∧
    0 < u ^ (1-q.2.1) + (1-u) ^ (1-q.2.2) := by
  have ha := rpow_nonneg hu.1 (1-q.2.1)
  have hb := rpow_nonneg (mirror hu).1 (1-q.2.2)
  refine ⟨⟨ha,rpow_le_one hu.1 hu.2 (by linarith [hq.a.2])⟩,
    ⟨hb,rpow_le_one (mirror hu).1 (mirror hu).2 (by linarith [hq.b.2])⟩, ?_⟩
  rcases hu.1.eq_or_lt with h | h
  · exact add_pos_of_nonneg_of_pos ha (rpow_pos_of_pos (by linarith) _)
  exact add_pos_of_pos_of_nonneg (rpow_pos_of_pos h _) hb

private theorem pow_joint {d M : ℝ} (hg : 0 < γ) (hg1 : γ ≤ 1)
    (hx : x ∈ Icc (0 : ℝ) 1) (hy : y ∈ Icc (0 : ℝ) 1)
    (ha : a ∈ Icc γ 1) (hb : b ∈ Icc γ 1)
    (hd : d ∈ Icc (0 : ℝ) 1) (hm : 0 < M) (hxy : |x - y| ≤ M * d) (hab : |a - b| ≤ d) :
    |x ^ a - y ^ b| ≤ (M ^ γ + γ⁻¹) * d ^ γ := by
  have he : d ≤ d ^ γ := by
    simpa using Real.rpow_le_rpow_of_exponent_ge' hd.1 hd.2 hg.le hg1
  rw [add_mul,← Real.mul_rpow hm.le hd.1]
  refine (abs_sub_le (x ^ a) (y ^ a) (y ^ b)).trans (add_le_add ?_ ?_)
  · exact (pow_base hx hy hg ha.1 ha.2).trans (rpow_le_rpow (abs_nonneg _) hxy hg.le)
  exact (pow_exp hy hg ha.1 hb.1).trans (mul_le_mul_of_nonneg_left (hab.trans he) (by positivity))

private theorem shape_lip (hg : 0 < γ) (hq : Good t r γ q) (hz : Good t r γ z)
    (hu : u ∈ Icc (0 : ℝ) 1) (hv : v ∈ Icc (0 : ℝ) 1)
    {M : ℝ} (hm : 0 < M) (hd : ‖q - z‖ ≤ 1) (h : |u - v| ≤ M * ‖q - z‖) :
    |shape q u - shape z v| ≤ 2 * (M ^ γ + γ⁻¹) * ‖q-z‖ ^ γ := by
  obtain ⟨ha,hb,hab⟩ := shape_coords hg hq hu
  obtain ⟨hx,hy,hxy⟩ := shape_coords hg hz hv
  have hg1 : γ ≤ 1 := by linarith [hq.a.2,hq.a0]
  have hd' : ‖q-z‖ ∈ Icc (0 : ℝ) 1 := ⟨norm_nonneg _,hd⟩
  rw [mul_assoc,two_mul]
  refine (parallel_lip ha.1 hb.1 hx.1 hy.1 hab hxy).trans (add_le_add ?_ ?_)
  · refine pow_joint hg hg1 hu hv ⟨by linarith [hq.a.2], sub_le_self _ hq.a0.le⟩
      ⟨by linarith [hz.a.2], sub_le_self _ hz.a0.le⟩ hd' hm h ?_
    rw [sub_sub_sub_cancel_left, abs_sub_comm]
    exact (coord q z).2.2.1
  refine pow_joint hg hg1 (mirror hu) (mirror hv) ⟨by linarith [hq.b.2], sub_le_self _ hq.b0.le⟩
      ⟨by linarith [hz.b.2], sub_le_self _ hz.b0.le⟩ hd' hm ?_ ?_
  · rw [sub_sub_sub_cancel_left, abs_sub_comm]
    exact h
  rw [sub_sub_sub_cancel_left, abs_sub_comm]
  exact (coord q z).2.2.2

private theorem shape_le (hg : 0 < γ) (hq : Good t r γ q)
    (hu : u ∈ Icc (0 : ℝ) 1) : |shape q u| ≤ 1 := by
  obtain ⟨ha,hb,hab⟩ := shape_coords hg hq hu
  unfold shape parallel
  rw [abs_of_nonneg (div_nonneg (mul_nonneg ha.1 hb.1) hab.le),div_le_iff₀ hab,one_mul]
  exact (mul_le_of_le_one_right ha.1 hb.2).trans (le_add_of_nonneg_right hb.1)

private theorem scale_le (hq : Good t r γ q) : |D t r q| ≤ 4 := by
  have ha : 1 / q.2.1 < 2 := (div_lt_iff₀ hq.a0).mpr (by linarith [hq.a.1])
  have hb : 1 / q.2.2 < 2 := (div_lt_iff₀ hq.b0).mpr (by linarith [hq.b.1])
  unfold D
  rw [abs_of_pos (by positivity [hq.a0, hq.b0, hq.L0]),div_le_iff₀ hq.L0]
  linarith [hq.L]

end Holder

open Holder

/-- The FKML density extended by zero varies Hölder continuously in the
endpoint and shape chart, uniformly in the observation. -/
theorem density_holder {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ R C γ : ℝ, 0 < R ∧ 0 < C ∧ 0 < γ ∧ ∀ p : ℝ, ∀ q ∈ Metric.ball (truth t r) R,
      ∀ z ∈ Metric.ball (truth t r) R,
        |densityAt t r p q - densityAt t r p z| ≤ C * ‖q - z‖ ^ γ := by
  obtain ⟨γ,hg,R,hR,hR1,hgood⟩ := good_ball ht hr
  obtain ⟨K,hK,hcoeff⟩ := coeff_lip hgood hR
  let M := 2 * (6 + 5*K)
  have hm : 0 < M := by unfold M; positivity
  refine ⟨R/2,4 * (2 * (M ^ γ + γ⁻¹)) + K,γ,half_pos hR,by positivity,hg,?_⟩
  intro p q hq z hz
  have hd : ‖q-z‖ ≤ 1 := by
    rw [← dist_eq_norm]
    have hq' := Metric.mem_ball.mp hq
    have hz' := Metric.mem_ball.mp hz
    linarith [dist_triangle_right q z (truth t r)]
  have h := hcoeff q hq z hz
  have hq' := hgood q (Metric.ball_subset_ball (half_lt_self hR).le hq)
  have hz' := hgood z (Metric.ball_subset_ball (half_lt_self hR).le hz)
  obtain ⟨u,hu⟩ := clamp_exists hg hq' p
  obtain ⟨v,hv⟩ := clamp_exists hg hz' p
  have huv : |u-v| ≤ M * ‖q-z‖ := by
    unfold M
    rw [mul_assoc]
    exact clamp_lip hg hq' hz' hu hv (by positivity) fun _ hw ↦
      residual_lip ht hr hg hq' hz' h p hw
  have he := shape_lip hg hq' hz' hu.mem hv.mem hm hd huv
  have hD : |D t r q - D t r z| ≤ K * ‖q-z‖ ^ γ := by
    refine ((coord (coeff t r q) (coeff t r z)).2.2.2.trans h).trans
      (mul_le_mul_of_nonneg_left ?_ hK.le)
    have hg1 : γ ≤ 1 := by linarith [hq'.a.2,hq'.a0]
    simpa using Real.rpow_le_rpow_of_exponent_ge' (norm_nonneg _) hd hg.le hg1
  rw [hu.val,hv.val,show D t r q * shape q u - D t r z * shape z v =
    D t r q * (shape q u - shape z v) + (D t r q - D t r z) * shape z v by ring,add_mul,mul_assoc]
  refine (abs_add_le _ _).trans (add_le_add ?_ ?_)
  · rw [abs_mul]
    exact mul_le_mul (scale_le hq') he (abs_nonneg _) (by norm_num)
  rw [abs_mul]
  exact (mul_le_of_le_one_right (abs_nonneg _) (shape_le hg hz' hv.mem)).trans hD

end Asymptotics.FKMLFractional
