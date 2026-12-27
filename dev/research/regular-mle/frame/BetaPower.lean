import Mathlib.Analysis.Calculus.ContDiff.RCLike
import Asymptotics.Intrinsic.SquareModulus
import Asymptotics.Intrinsic.PowerFeature
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

/-! # Moving beta edges on a fixed observation interval

## Deviations

These results prove the two-point modulus for normalized kernels on the fixed interval.
The change of variables from physical data, rank and fit assumptions are separate.
-/

open Real MeasureTheory Set Filter Topology
namespace Asymptotics.Intrinsic.BetaPower

variable {E : Type*} [NormedAddCommGroup E]
local notation "vol01" => (volume.restrict (Icc (0 : ℝ) 1))

/-- The interval is fixed in observation space. Only parameters move. -/
def Bound (r : ℝ) (f : E → ℝ → ℝ) : Prop :=
  ∃ W : ℝ → ℝ, Integrable W vol01 ∧
    ∀ᵐ x ∂vol01, ∀ h k : E, ‖h‖ ≤ r → ‖k‖ ≤ r →
      (f h x - f k x)^2 ≤ W x * (‖h‖ + ‖k‖) * ‖h-k‖

variable {r C : ℝ} {f g : E → ℝ → ℝ}

theorem Bound.modulus (h : Bound r f) (hr : 0 < r) :
    SquareModulus vol01 (fun y x ↦ (f y x)^2) := by
  obtain ⟨W,hW,hw⟩ := h
  let B := fun x ↦ √(4 * |W x|)
  have hi : Integrable (fun x ↦ 4 * |W x|) vol01 := hW.abs.const_mul _
  have hm : AEStronglyMeasurable B vol01 :=
    continuous_sqrt.comp_aestronglyMeasurable hi.aestronglyMeasurable
  refine ⟨r,B,hr,(memLp_two_iff_integrable_sq hm).mpr ?_,?_⟩
  · simpa only [B,sq_sqrt (by positivity : 0 ≤ 4 * |W _|)] using hi
  filter_upwards [hw] with x hx
  intro u v hu hv
  have h := (hx u v hu hv).trans (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right (le_abs_self _) (by positivity)) (norm_nonneg _))
  have ha := pow_le_pow_left₀ (abs_nonneg _) (abs_abs_sub_abs_le_abs_sub (f u x) (f v x)) 2
  rw [sq_abs,sq_abs] at ha
  simp only [sqrt_sq_eq_abs,B,sq_sqrt (by positivity : 0 ≤ 4 * |W x|),mul_pow]
  linarith only [ha,h]

private theorem combine {a b c d e F : ℝ} (h : |a| ≤ C * |b| + F * |c|)
    (hb : b^2 ≤ d) (hc : c^2 ≤ e) :
    a^2 ≤ 2 * C^2 * d + 2 * F^2 * e := by
  have hh := pow_le_pow_left₀ (abs_nonneg _) h 2
  rw [sq_abs] at hh
  have hs : (C * |b| + F * |c|)^2 ≤ 2 * C^2 * b^2 + 2 * F^2 * c^2 := by
    rw [← sq_abs b,← sq_abs c]
    linarith only [sq_nonneg (C * |b| - F * |c|)]
  exact (hh.trans hs).trans (add_le_add
    (mul_le_mul_of_nonneg_left hb (by positivity))
    (mul_le_mul_of_nonneg_left hc (by positivity)))

theorem Bound.mul (hf : Bound r f) (hg : Bound r g) {D : ℝ}
    (hF : ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, |f h x| ≤ C)
    (hG : ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, |g h x| ≤ D) :
    Bound r (fun h x ↦ f h x * g h x) := by
  obtain ⟨W,hW,hw⟩ := hf
  obtain ⟨Z,hZ,hz⟩ := hg
  refine ⟨_,(hZ.const_mul (2*C^2)).add (hW.const_mul (2*D^2)),?_⟩
  filter_upwards [hw,hz,ae_restrict_mem measurableSet_Icc] with x hx hy hi
  intro u v hu hv
  have h : |f u x*g u x-f v x*g v x| ≤ C*|g u x-g v x| + D*|f u x-f v x| := by
    calc
      _ = |f u x*(g u x-g v x)+g v x*(f u x-f v x)| := by congr 1; ring
      _ ≤ _ := (abs_add_le _ _).trans (by
        rw [abs_mul,abs_mul]
        exact add_le_add (mul_le_mul_of_nonneg_right (hF u hu x hi) (abs_nonneg _))
          (mul_le_mul_of_nonneg_right (hG v hv x hi) (abs_nonneg _)))
  exact (combine h (hy u v hu hv) (hx u v hu hv)).trans_eq (by dsimp; ring)

theorem Bound.lip (hf : ∀ h k, ‖h‖ ≤ r → ‖k‖ ≤ r →
    ∀ x ∈ Icc (0:ℝ) 1, |f h x - f k x| ≤ C * ‖h-k‖) :
    Bound r f := by
  refine ⟨_,integrable_const (C^2),?_⟩
  filter_upwards [ae_restrict_mem measurableSet_Icc] with x hx
  intro u v hu hv
  have h := pow_le_pow_left₀ (abs_nonneg _) (hf u v hu hv x hx) 2
  rw [sq_abs,mul_pow,sq ‖u-v‖,← mul_assoc] at h
  exact h.trans (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (norm_sub_le _ _) (sq_nonneg _)) (norm_nonneg _))

/-- Vary the exponent down to one, uniformly even at zero. -/
theorem exponent {x p q : ℝ} (hx : x ∈ Icc (0:ℝ) 1) (hp : 1 ≤ p) (hq : 1 ≤ q) :
    |x^p-x^q| ≤ |p-q| := by
  rcases hx.1.eq_or_lt with rfl | h
  · rw [zero_rpow (by linarith : p ≠ 0),zero_rpow (by linarith : q ≠ 0),sub_self,abs_zero]
    exact abs_nonneg _
  have hc : |log x| * x ≤ 1 := by
    have hl := log_le_sub_one_of_pos (inv_pos.mpr h)
    rw [log_inv] at hl
    rw [abs_of_nonpos (log_nonpos h.le hx.2)]
    exact (mul_le_mul_of_nonneg_right hl h.le).trans (by
      rw [sub_mul,inv_mul_cancel₀ h.ne',one_mul]; linarith)
  have step (a b : ℝ) (ha : 1 ≤ a) : x^a-x^b ≤ |a-b| := by
    have h1 := mul_le_mul_of_nonneg_right (add_one_le_exp (log x*(b-a)))
      (rpow_nonneg h.le a)
    have he : exp (log x*(b-a)) * x^a = x^b := by
      rw [rpow_def_of_pos h,rpow_def_of_pos h,← exp_add]
      congr 1; ring
    rw [he] at h1
    calc
      _ ≤ log x * (a-b) * x^a := by linarith
      _ ≤ |log x * (a-b) * x^a| := le_abs_self _
      _ ≤ _ := by
        rw [abs_mul,abs_mul,abs_of_nonneg (rpow_nonneg h.le a),mul_right_comm]
        exact mul_le_of_le_one_left (abs_nonneg _)
          ((mul_le_mul_of_nonneg_left (rpow_le_self_of_le_one h.le hx.2 ha)
            (abs_nonneg _)).trans hc)
  exact abs_sub_le_iff.mpr ⟨step p q hp,by rw [abs_sub_comm p]; exact step q p hq⟩

theorem base {x y p : ℝ} (hx : x ∈ Icc (0:ℝ) 1) (hy : y ∈ Icc (0:ℝ) 1)
    (hp : 1 ≤ p) : |x^p-y^p| ≤ p * |x-y| := by
  have h := (convex_Icc (0:ℝ) 1).norm_image_sub_le_of_norm_deriv_le
    (f := fun z : ℝ ↦ z^p) (C := p)
    (fun z _ ↦ (hasDerivAt_rpow_const (Or.inr hp)).differentiableAt)
    (fun z hz ↦ by
      rw [Real.deriv_rpow_const,Real.norm_eq_abs,abs_of_nonneg
        (mul_nonneg (by linarith) (rpow_nonneg hz.1 _))]
      exact mul_le_of_le_one_right (by linarith) (rpow_le_one hz.1 hz.2 (by linarith)))
    hy hx
  exact h

/-- A local Lipschitz coordinate on the parameter ball. -/
def Slope (r C : ℝ) (p : E → ℝ) : Prop :=
  ∀ u v, ‖u‖ ≤ r → ‖v‖ ≤ r → |p u - p v| ≤ C * ‖u-v‖

theorem Bound.pow {p : E → ℝ} (hf : Bound r f)
    (hf' : ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, f h x ∈ Icc (0:ℝ) 1)
    (hp : ∀ h, ‖h‖ ≤ r → p h ∈ Icc 1 C) (hs : Slope r C p) :
    Bound r (fun h x ↦ (f h x) ^ p h) := by
  obtain ⟨W,hW,hw⟩ := hf
  refine ⟨_,(hW.const_mul (2*C^2)).add (integrable_const (2*C^2)),?_⟩
  filter_upwards [hw,ae_restrict_mem measurableSet_Icc] with x hx hi
  intro u v hu hv
  have h : |f u x ^ p u - f v x ^ p v| ≤ C*|f u x-f v x| + C*‖u-v‖ :=
    (abs_sub_le _ (f v x ^ p u) _).trans (add_le_add
      ((base (hf' u hu x hi) (hf' v hv x hi) (hp u hu).1).trans
        (mul_le_mul_of_nonneg_right (hp u hu).2 (abs_nonneg _)))
      ((exponent (hf' v hv x hi) (hp u hu).1 (hp v hv).1).trans (hs u v hu hv)))
  have h' : ‖u-v‖^2 ≤ (‖u‖+‖v‖)*‖u-v‖ := by
    rw [sq]; exact mul_le_mul_of_nonneg_right (norm_sub_le _ _) (norm_nonneg _)
  rw [← abs_of_nonneg (norm_nonneg (u-v))] at h
  exact (combine h (hx u v hu hv) h').trans_eq (by dsimp; ring)

/-- A power of a moving signed feature. A linear lower bound on the
*true* feature locates the only possible singularity of the envelope. -/
theorem Bound.edge {z a d : ℝ} (hr : 0 < r) (hC : 0 ≤ C)
    (ha : 1 / 2 < a) (ha' : a ≤ 1) (hz : z ∈ Icc (0:ℝ) 1) (hd : 0 < d)
    (margin : ∀ x ∈ Icc (0:ℝ) 1, d * |x-z| ≤ |f 0 x|)
    (lip : ∀ u v, ‖u‖ ≤ r → ‖v‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1,
      |f u x - f v x| ≤ C * ‖u-v‖) :
    Bound r (fun h x ↦ (max (f h x) 0)^a) := by
  let W := fun x : ℝ ↦ (|x-z| ^ (a-1))^2
  have hi : Integrable W vol01 := by
    have h := (integrable_indicator_iff measurableSet_Ioo).mpr
      (anchor_integrable (by norm_num : (0:ℝ)<2) ha)
    apply (h.comp_sub_right z).integrableOn.congr_fun _ measurableSet_Icc
    intro x hx
    exact indicator_of_mem (show x-z ∈ Ioo (-2:ℝ) 2 from
      ⟨by linarith [hx.1,hz.2],by linarith [hx.2,hz.1]⟩) _
  refine ⟨_,hi.const_mul (3 * (d ^ (a-1))^2 * C^2),?_⟩
  filter_upwards [ae_restrict_mem measurableSet_Icc,
    ae_restrict_of_ae (μ := volume) (volume.ae_ne z)] with x hx hxz
  intro u v hu hv
  have hpos := mul_pos hd (abs_pos.mpr (sub_ne_zero.mpr hxz))
  have hm := margin x hx
  have ht := rpow_le_rpow_of_nonpos hpos hm (sub_nonpos.mpr ha')
  rw [mul_rpow hd.le (abs_nonneg _)] at ht
  have hp := power_pair (g := fun y ↦ (max y 0)^a) ha.le ha'
    (fun _ he ↦ edge_secant (by linarith) ha' he)
    (abs_pos.mp (hpos.trans_le hm)) (f 0 x - f u x) (f 0 x - f v x)
  rw [sub_sub_cancel,sub_sub_cancel,sub_sub_sub_cancel_left,abs_sub_comm (f v x)] at hp
  have h0 : ‖(0:E)‖ ≤ r := by simpa using hr.le
  have h1 := add_le_add (lip 0 u h0 hu x hx) (lip 0 v h0 hv x hx)
  rw [zero_sub,zero_sub,norm_neg,norm_neg] at h1
  refine hp.trans (le_trans (mul_le_mul (mul_le_mul
    (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) ht 2) (by norm_num)) h1
      (by positivity) (by positivity)) (lip u v hu hv x hx) (by positivity) (by positivity)) ?_)
  dsimp [W]
  exact le_of_eq (by ring)

private theorem power_margin {x z p : ℝ} (hx : 0 ≤ x) (hz : 0 < z) (hp : 1 ≤ p) :
    z ^ (p-1) * |x-z| ≤ |z^p-x^p| := by
  have he : z ^ (p-1) * z = z^p := by rw [← rpow_add_one hz.ne',sub_add_cancel]
  rw [abs_sub_comm (z^p)]
  rcases le_total z x with h|h
  · rw [abs_of_nonneg (sub_nonneg.mpr h),mul_sub,he]
    apply le_trans _ (le_abs_self _)
    have ht := mul_le_mul_of_nonneg_right
      (rpow_le_rpow hz.le h (sub_nonneg.mpr hp)) hx
    rw [← rpow_add_one (hz.trans_le h).ne',sub_add_cancel] at ht
    exact sub_le_sub_right ht _
  · rw [abs_of_nonpos (sub_nonpos.mpr h),neg_sub,mul_sub,he]
    apply le_trans _ (neg_le_abs _)
    rw [neg_sub]
    rcases hx.eq_or_lt with rfl | hh
    · rw [zero_rpow (by linarith : p ≠ 0),mul_zero]
    have ht := mul_le_mul_of_nonneg_right
      (rpow_le_rpow hx h (sub_nonneg.mpr hp)) hx
    rw [← rpow_add_one hh.ne',sub_add_cancel] at ht
    exact sub_le_sub_left ht _

/-- Write the exponent as α times a Lipschitz function at least one.
Only α controls the singular power. -/
def Shape (r C : ℝ) (b : E → ℝ) : Prop :=
  ∃ α : ℝ, 1 / 2 < α ∧ α ≤ 1 ∧
    (∀ h, ‖h‖ ≤ r → b h / α ∈ Icc 1 C) ∧ Slope r C (fun h ↦ b h / α)

noncomputable def feature (g : E → ℝ → ℝ) (b : E → ℝ) (h : E) (x : ℝ) :=
  max (g h x) 0 ^ b h

theorem feature_unit {b : E → ℝ} (hb : Shape r C b)
    (hg : ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, g h x ≤ 1) :
    ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, |feature g b h x| ≤ 1 := by
  obtain ⟨a,ha,_,hp,_⟩ := hb
  intro h hh x hx
  have hp' := (le_div_iff₀ (by linarith : 0 < a)).mp (hp h hh).1
  unfold feature
  rw [abs_of_nonneg (rpow_nonneg (le_max_right _ _) _)]
  exact rpow_le_one (le_max_right _ _) (max_le (hg h hh x hx) zero_le_one) (by linarith)

theorem feature_bound {z d D : ℝ} {b : E → ℝ}
    (hr : 0 < r) (hb : Shape r C b) (hD : 0 ≤ D)
    (hz : z ∈ Icc (0:ℝ) 1) (hd : 0 < d)
    (hu : ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, g h x ≤ 1)
    (margin : ∀ x ∈ Icc (0:ℝ) 1, d * |x-z| ≤ |g 0 x|)
    (lip : ∀ u v, ‖u‖ ≤ r → ‖v‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1,
      |g u x - g v x| ≤ D * ‖u-v‖) : Bound r (feature g b) := by
  obtain ⟨a,ha,ha',hp,hs⟩ := hb
  have h := Bound.edge hr hD ha ha' hz hd margin lip
  have ha0 : 0 < a := by linarith
  have he := h.pow (fun u h x hx ↦
    ⟨rpow_nonneg (le_max_right _ _) _,rpow_le_one (le_max_right _ _)
      (max_le (hu u h x hx) zero_le_one) ha0.le⟩) hp hs
  unfold feature
  simpa only [← rpow_mul (le_max_right _ _),mul_div_cancel₀ _ ha0.ne'] using he

/-- On a fixed observation interval, allow *both* edges and shapes to move.
The original observation can first be mapped into the unit interval by
a fixed affine change. -/
noncomputable def twoEdges (l u a b : E → ℝ) (h : E) (x : ℝ) : ℝ :=
  (max (x-l h) 0)^a h * (max (u h-x) 0)^b h

theorem nsbeta {l u a b : E → ℝ} (hr : 0 < r) (hc : 0 ≤ C)
    (hl : Slope r C l) (hu : Slope r C u)
    (hl' : ∀ h, ‖h‖ ≤ r → l h ∈ Icc 0 1)
    (hu' : ∀ h, ‖h‖ ≤ r → u h ∈ Icc 0 1)
    (ha : Shape r C a) (hb : Shape r C b) :
    Bound r (twoEdges l u a b) := by
  have h0 : ‖(0:E)‖ ≤ r := by simpa using hr.le
  have h1 : ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, x-l h ≤ 1 :=
    fun h hh x hx ↦ (sub_le_self _ (hl' h hh).1).trans hx.2
  have h2 : ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, u h-x ≤ 1 :=
    fun h hh x hx ↦ (sub_le_self _ hx.1).trans (hu' h hh).2
  have L := feature_bound (g := fun h x ↦ x-l h) hr ha hc (hl' 0 h0) one_pos h1
    (by intros; simp) (fun v w hv hw x _ ↦ by
      rw [sub_sub_sub_cancel_left,abs_sub_comm]; exact hl v w hv hw)
  have U := feature_bound (g := fun h x ↦ u h-x) hr hb hc (hu' 0 h0) one_pos h2
    (fun x _ ↦ by rw [one_mul,abs_sub_comm]) (fun v w hv hw x _ ↦ by
      rw [sub_sub_sub_cancel_right]; exact hu v w hv hw)
  exact L.mul U (feature_unit ha h1) (feature_unit hb h2)

/-- After a fixed power change of observation, the three exponents are
the left root exponent q, the power p, and the moving root exponent b. -/
noncomputable def oneEdge (c p q b : E → ℝ) (h : E) (x : ℝ) : ℝ :=
  x^q h * (max (c h-x^p h) 0)^b h

theorem genbeta {c p q b : E → ℝ} (hr : 0 < r) (hc : 0 ≤ C)
    (hcut : Slope r C c) (hp : Slope r C p) (hq : Slope r C q)
    (hcut' : ∀ h, ‖h‖ ≤ r → c h ≤ 1)
    (hp' : ∀ h, ‖h‖ ≤ r → 1 ≤ p h) (hq' : ∀ h, ‖h‖ ≤ r → 1 ≤ q h)
    (hb : Shape r C b) {z : ℝ} (hz : z ∈ Ioc (0:ℝ) 1) (he : c 0 = z^p 0) :
    Bound r (oneEdge c p q b) := by
  have h0 : ‖(0:E)‖ ≤ r := by simpa using hr.le
  have L : Bound r (fun h x ↦ x^q h) :=
    Bound.lip fun u v hu hv x hx ↦
      (exponent hx (hq' u hu) (hq' v hv)).trans (hq u v hu hv)
  let G := fun h (x : ℝ) ↦ c h - x^p h
  have h1 : ∀ h, ‖h‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, G h x ≤ 1 :=
    fun h hh x hx ↦ (sub_le_self _ (rpow_nonneg hx.1 _)).trans (hcut' h hh)
  have U : Bound r (feature G b) := by
    refine feature_bound hr hb (add_nonneg hc hc) ⟨hz.1.le,hz.2⟩
      (rpow_pos_of_pos hz.1 (p 0-1)) h1 ?_ ?_
    · intro x hx
      unfold G
      rw [he]
      exact power_margin hx.1 hz.1 (hp' 0 h0)
    intro u v hu hv x hx
    unfold G
    rw [sub_sub_sub_comm,add_mul]
    exact (abs_sub _ _).trans (add_le_add (hcut u v hu hv)
      ((exponent hx (hp' u hu) (hp' v hv)).trans (hp u v hu hv)))
  refine L.mul U (C := 1) ?_ (feature_unit hb h1)
  intro u hu x hx
  rw [abs_of_nonneg (rpow_nonneg hx.1 _)]
  exact rpow_le_one hx.1 hx.2 (zero_le_one.trans (hq' u hu))

noncomputable def size (f : E → ℝ → ℝ) (u : E) := √(∫ x, (f u x)^2 ∂vol01)
noncomputable def density (f : E → ℝ → ℝ) (u : E) (x : ℝ) :=
  ((size f u)⁻¹ * f u x)^2

private theorem norm_toLp {F : ℝ → ℝ} (h : MemLp F 2 vol01) :
    ‖h.toLp F‖ ^ 2 = ∫ x, F x ^ 2 ∂vol01 := by
  rw [norm_sq_integral]
  exact integral_congr_ae (h.coeFn_toLp.mono fun _ hx ↦ congrArg (· ^ 2) hx)

private theorem size_diff (h : Bound r f) (hm : ∀ u, ‖u‖ ≤ r → MemLp (f u) 2 vol01) :
    ∃ K : ℝ, 0 < K ∧ ∀ u v, ‖u‖ ≤ r → ‖v‖ ≤ r →
      (size f u - size f v)^2 ≤ K^2 * (‖u‖ + ‖v‖) * ‖u-v‖ := by
  obtain ⟨W,hW,hw⟩ := h
  let M := |∫ x, W x ∂vol01| + 1
  have hM : 0 < M := by unfold M; positivity
  refine ⟨√M,sqrt_pos.mpr hM,?_⟩
  intro u v hu hv
  have hn (z : E) (hz : ‖z‖ ≤ r) : size f z = ‖(hm z hz).toLp (f z)‖ := by
    rw [size,← norm_toLp (hm z hz),sqrt_sq (norm_nonneg _)]
  rw [hn u hu,hn v hv,sq_sqrt hM.le]
  have hi := abs_norm_sub_norm_le ((hm u hu).toLp (f u)) ((hm v hv).toLp (f v))
  have hh := pow_le_pow_left₀ (abs_nonneg _) hi 2
  rw [sq_abs,← MemLp.toLp_sub,norm_toLp] at hh
  have hle := integral_mono_ae ((hm u hu).sub (hm v hv)).integrable_sq
    ((hW.mul_const (‖u‖ + ‖v‖)).mul_const ‖u-v‖) (hw.mono fun _ hx ↦ hx u v hu hv)
  rw [integral_mul_const,integral_mul_const] at hle
  exact (hh.trans hle).trans (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right ((le_abs_self _).trans (le_add_of_nonneg_right zero_le_one))
      (by positivity)) (by positivity))

/-- Normalizing the raw kernels needs only positive mass at truth.
No derivatives of the normalizing constant enter the two-point estimate. -/
theorem Bound.normalize (h : Bound r f) (hr : 0 < r)
    (hm : ∀ u, ‖u‖ ≤ r → MemLp (f u) 2 vol01)
    (h1 : ∀ u, ‖u‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, |f u x| ≤ 1)
    (h0 : 0 < ∫ x, (f 0 x)^2 ∂vol01) :
    SquareModulus vol01 (density f) := by
  obtain ⟨K,hK,hb⟩ := size_diff h hm
  let m := size f 0 / 2
  have hm0 : 0 < m := half_pos (sqrt_pos.mpr h0)
  let d := min r (m/K)
  have hd : 0 < d := lt_min hr (div_pos hm0 hK)
  have hsub : d ≤ r := min_le_left _ _
  have hlo (u : E) (hu : ‖u‖ ≤ d) : m ≤ size f u := by
    have he := hb 0 u (by simpa using hr.le) (hu.trans hsub)
    rw [norm_zero,zero_add,zero_sub,norm_neg,mul_assoc,← sq,← mul_pow] at he
    have hdiff := le_of_sq_le_sq he (by positivity)
    have hd' := (le_div_iff₀ hK).mp (hu.trans (min_le_right _ _))
    unfold m at *
    linarith
  have hinv : Bound d (fun u _ ↦ (size f u)⁻¹) := by
    refine ⟨_,integrable_const (K^2 / (m*m)^2),ae_of_all _ fun x u v hu hv ↦ ?_⟩
    have hu' := hlo u hu
    have hv' := hlo v hv
    have hu0 := hm0.trans_le hu'
    have hv0 := hm0.trans_le hv'
    rw [inv_sub_inv (ne_of_gt hu0) (ne_of_gt hv0),div_pow,sub_sq_comm,
      div_mul_eq_mul_div,div_mul_eq_mul_div]
    exact div_le_div₀ (by positivity) (hb u v (hu.trans hsub) (hv.trans hsub))
      (by positivity) (by gcongr)
  have hf : Bound d f := by
    obtain ⟨W,hW,hw⟩ := h
    exact ⟨W,hW,hw.mono fun _ hx u v hu hv ↦ hx u v (hu.trans hsub) (hv.trans hsub)⟩
  exact (hinv.mul hf (C := m⁻¹) (fun u hu _ _ ↦ by
    rw [abs_of_pos (inv_pos.mpr (hm0.trans_le (hlo u hu)))]
    simpa only [one_div] using one_div_le_one_div_of_le hm0 (hlo u hu))
    (fun u hu ↦ h1 u (hu.trans hsub))).modulus hd

private theorem on_interval (h : Bound r f) (hr : 0 < r)
    (hm : ∀ u, ‖u‖ ≤ r → Continuous (f u))
    (h1 : ∀ u, ‖u‖ ≤ r → ∀ x ∈ Icc (0:ℝ) 1, |f u x| ≤ 1)
    {a b : ℝ} (ha : 0 ≤ a) (hb : b ≤ 1) (hab : a < b)
    (h0 : ∀ x ∈ Ioo a b, 0 < f 0 x) :
    SquareModulus vol01 (density f) := by
  have hmem (u : E) (hu : ‖u‖ ≤ r) : MemLp (f u) 2 vol01 :=
    (memLp_two_iff_integrable_sq (hm u hu).aestronglyMeasurable).mpr
      (((hm u hu).pow 2).continuousOn.integrableOn_compact isCompact_Icc)
  apply h.normalize hr hmem h1
  apply (integral_pos_iff_support_of_nonneg (fun x ↦ sq_nonneg (f 0 x))
    (hmem 0 (by simpa using hr.le)).integrable_sq).mpr
  have hs : Ioo a b ⊆ Icc (0:ℝ) 1 := fun x hx ↦ ⟨ha.trans hx.1.le,hx.2.le.trans hb⟩
  have hv : 0 < vol01 (Ioo a b) := by
    rw [Measure.restrict_apply measurableSet_Ioo,inter_eq_left.mpr hs,Real.volume_Ioo]
    exact ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)
  exact hv.trans_le (measure_mono fun x hx ↦ (pow_pos (h0 x hx) 2).ne')

theorem Shape.pos {a : E → ℝ} (h : Shape r C a) (u : E) (hu : ‖u‖ ≤ r) : 0 < a u := by
  obtain ⟨α,hα,_,hb,_⟩ := h
  have he := (le_div_iff₀ (by linarith : 0 < α)).mp (hb u hu).1
  linarith

private theorem unit_pow {x a : ℝ} (ha : 0 < a) (hx : x ≤ 1) : |max x 0 ^ a| ≤ 1 := by
  rw [abs_of_nonneg (rpow_nonneg (le_max_right _ _) _)]
  exact rpow_le_one (le_max_right _ _) (max_le hx zero_le_one) ha.le

theorem nsbeta_modulus {l u a b : E → ℝ} (hr : 0 < r) (hc : 0 ≤ C)
    (hl : Slope r C l) (hu : Slope r C u)
    (hl' : ∀ h, ‖h‖ ≤ r → l h ∈ Icc 0 1)
    (hu' : ∀ h, ‖h‖ ≤ r → u h ∈ Icc 0 1)
    (ha : Shape r C a) (hb : Shape r C b) (hlt : l 0 < u 0) :
    SquareModulus vol01 (density (twoEdges l u a b)) := by
  have h0 : ‖(0:E)‖ ≤ r := by simpa using hr.le
  refine on_interval (nsbeta hr hc hl hu hl' hu' ha hb) hr ?_ ?_
    (hl' 0 h0).1 (hu' 0 h0).2 hlt ?_
  · intro h hh
    exact ((continuous_rpow_const (ha.pos h hh).le).comp
      ((continuous_id.sub continuous_const).max continuous_const)).mul
      ((continuous_rpow_const (hb.pos h hh).le).comp
        ((continuous_const.sub continuous_id).max continuous_const))
  · intro h hh x hx
    rw [twoEdges,abs_mul]
    exact (mul_le_of_le_one_left (abs_nonneg _)
      (unit_pow (ha.pos h hh) ((sub_le_self _ (hl' h hh).1).trans hx.2))).trans
      (unit_pow (hb.pos h hh) ((sub_le_self _ hx.1).trans (hu' h hh).2))
  intro x hx
  exact mul_pos (rpow_pos_of_pos ((sub_pos.mpr hx.1).trans_le (le_max_left _ _)) _)
    (rpow_pos_of_pos ((sub_pos.mpr hx.2).trans_le (le_max_left _ _)) _)

theorem genbeta_modulus {c p q b : E → ℝ} (hr : 0 < r) (hc : 0 ≤ C)
    (hcut : Slope r C c) (hp : Slope r C p) (hq : Slope r C q)
    (hcut' : ∀ h, ‖h‖ ≤ r → c h ≤ 1)
    (hp' : ∀ h, ‖h‖ ≤ r → 1 ≤ p h) (hq' : ∀ h, ‖h‖ ≤ r → 1 ≤ q h)
    (hb : Shape r C b) {z : ℝ} (hz : z ∈ Ioc (0:ℝ) 1) (he : c 0 = z^p 0) :
    SquareModulus vol01 (density (oneEdge c p q b)) := by
  refine on_interval (genbeta hr hc hcut hp hq hcut' hp' hq' hb hz he) hr ?_ ?_
    le_rfl hz.2 hz.1 ?_
  · intro h hh
    exact (continuous_rpow_const (zero_le_one.trans (hq' h hh))).mul
      ((continuous_rpow_const (hb.pos h hh).le).comp
        ((continuous_const.sub (continuous_rpow_const
          (zero_le_one.trans (hp' h hh)))).max continuous_const))
  · intro h hh x hx
    rw [oneEdge,abs_mul,abs_of_nonneg (rpow_nonneg hx.1 _)]
    exact (mul_le_of_le_one_left (abs_nonneg _)
      (rpow_le_one hx.1 hx.2 (zero_le_one.trans (hq' h hh)))).trans
      (unit_pow (hb.pos h hh) ((sub_le_self _ (rpow_nonneg hx.1 _)).trans (hcut' h hh)))
  intro x hx
  have ht : x ^ p 0 < c 0 := by
    rw [he]
    exact rpow_lt_rpow hx.1.le hx.2 (zero_lt_one.trans_le (hp' 0 (by simpa using hr.le)))
  exact mul_pos (rpow_pos_of_pos hx.1 _)
    (rpow_pos_of_pos ((sub_pos.mpr ht).trans_le (le_max_left _ _)) _)

variable [NormedSpace ℝ E]

omit [NormedSpace ℝ E] in
private theorem small_ball {P : E → Prop} (h : ∀ᶠ x in 𝓝 (0:E), P x) :
    ∀ᶠ r in 𝓝[>] (0:ℝ), ∀ x, ‖x‖ ≤ r → P x := by
  obtain ⟨b,hb,hsub⟩ := Metric.mem_nhds_iff.mp h
  filter_upwards [eventually_nhdsWithin_of_eventually_nhds (gt_mem_nhds hb)] with r hr x hx
  exact hsub (show x ∈ Metric.ball (0:E) b by simpa using hx.trans_lt hr)

private theorem slope {p : E → ℝ} (h : ContDiffAt ℝ 1 p 0) :
    ∀ᶠ r in 𝓝[>] (0:ℝ), Slope r r⁻¹ p := by
  obtain ⟨K,s,hs,hK⟩ := h.exists_lipschitzOnWith
  filter_upwards [small_ball (P := fun x ↦ x ∈ s) hs,
    tendsto_inv_nhdsGT_zero.eventually (eventually_ge_atTop (K:ℝ))] with r hr hkr
  intro u v hu hv
  simpa only [dist_eq_norm,Real.norm_eq_abs] using (hK.dist_le_mul _ (hr u hu) _ (hr v hv)).trans
    (mul_le_mul_of_nonneg_right hkr dist_nonneg)

private theorem shape {p : E → ℝ} (h : ContDiffAt ℝ 1 p 0) (hp : 1 / 2 < p 0) :
    ∀ᶠ r in 𝓝[>] (0:ℝ), Shape r r⁻¹ p := by
  obtain ⟨a,ha,ha'⟩ := exists_between (lt_min hp (by norm_num : (1:ℝ)/2 < 1))
  let q := fun x ↦ p x / a
  have hq : ContDiffAt ℝ 1 q 0 := h.div_const _
  have h1 : 1 < q 0 := (one_lt_div (by linarith : 0 < a)).mpr (lt_min_iff.mp ha').1
  filter_upwards [slope hq,small_ball (hq.continuousAt.eventually
    (Ioo_mem_nhds h1 (lt_add_one _))),
    tendsto_inv_nhdsGT_zero.eventually (eventually_ge_atTop (q 0+1))] with r hs hb hbig
  exact ⟨a,ha,(lt_min_iff.mp ha').2.le,fun x hx ↦
    ⟨(hb x hx).1.le,(hb x hx).2.le.trans hbig⟩,hs⟩

/-- The two-endpoint chart only needs smooth coordinate functions and the
strict inequalities at truth. The exponents here are root exponents. -/
theorem nsbeta_chart {l u a b : E → ℝ}
    (hl : ContDiffAt ℝ 1 l 0) (hu : ContDiffAt ℝ 1 u 0)
    (ha : ContDiffAt ℝ 1 a 0) (hb : ContDiffAt ℝ 1 b 0)
    (h0 : 0 < l 0) (hlu : l 0 < u 0) (h1 : u 0 < 1)
    (ha' : 1 / 2 < a 0) (hb' : 1 / 2 < b 0) :
    SquareModulus vol01 (density (twoEdges l u a b)) := by
  suffices ∀ᶠ _r in 𝓝[>] (0:ℝ), SquareModulus vol01 (density (twoEdges l u a b))
    from this.exists.choose_spec
  filter_upwards [self_mem_nhdsWithin,slope hl,slope hu,shape ha ha',shape hb hb',
    small_ball (hl.continuousAt.eventually (Ioo_mem_nhds h0 (hlu.trans h1))),
    small_ball (hu.continuousAt.eventually (Ioo_mem_nhds (h0.trans hlu) h1))]
      with r hr hL hU hA hB hl' hu'
  exact nsbeta_modulus hr (inv_nonneg.mpr (le_of_lt hr)) hL hU
    (fun x hx ↦ Ioo_subset_Icc_self (hl' x hx)) (fun x hx ↦ Ioo_subset_Icc_self (hu' x hx))
    hA hB hlu

/-- A moving endpoint in the generalized beta family. The fixed change of
observation can make the inner power and fixed-side root exponent exceed one. -/
theorem genbeta_chart {c p q b : E → ℝ}
    (hc : ContDiffAt ℝ 1 c 0) (hp : ContDiffAt ℝ 1 p 0)
    (hq : ContDiffAt ℝ 1 q 0) (hb : ContDiffAt ℝ 1 b 0)
    (hc' : c 0 ∈ Ioo (0:ℝ) 1) (hp' : 1 < p 0) (hq' : 1 < q 0) (hb' : 1 / 2 < b 0) :
    SquareModulus vol01 (density (oneEdge c p q b)) := by
  have hp0 : 0 < p 0 := zero_lt_one.trans hp'
  let z := c 0 ^ (p 0)⁻¹
  have hz : z ∈ Ioc (0:ℝ) 1 :=
    ⟨rpow_pos_of_pos hc'.1 _,rpow_le_one hc'.1.le hc'.2.le (by positivity)⟩
  have he : c 0 = z ^ p 0 := by
    unfold z
    rw [← rpow_mul hc'.1.le,inv_mul_cancel₀ hp0.ne',rpow_one]
  suffices ∀ᶠ _r in 𝓝[>] (0:ℝ), SquareModulus vol01 (density (oneEdge c p q b))
    from this.exists.choose_spec
  filter_upwards [self_mem_nhdsWithin,slope hc,slope hp,slope hq,shape hb hb',
    small_ball (hc.continuousAt.eventually (gt_mem_nhds hc'.2)),
    small_ball (hp.continuousAt.eventually (lt_mem_nhds hp')),
    small_ball (hq.continuousAt.eventually (lt_mem_nhds hq'))]
      with r hr hC hP hQ hB hcut hpow hleft
  exact genbeta_modulus hr (inv_nonneg.mpr (le_of_lt hr)) hC hP hQ
    (fun x hx ↦ (hcut x hx).le) (fun x hx ↦ (hpow x hx).le)
    (fun x hx ↦ (hleft x hx).le) hB hz he

/-- On the original scale take X = L * x^d. The new coordinates use
the fixed observation x for every competitor. -/
noncomputable def transformed (L d : ℝ) (s p a b : E → ℝ) :=
  density (oneEdge (fun h ↦ (s h / L) ^ p h) (fun h ↦ d * p h)
    (fun h ↦ (d * p h * a h - 1) / 2) (fun h ↦ (b h - 1) / 2))

/-- Only the shape at the moving edge needs to exceed two. A fixed power
change covers arbitrary positive opposite shape and arbitrary positive power. -/
theorem genbeta_regular {s p a b : E → ℝ} {L : ℝ}
    (hs : ContDiffAt ℝ 1 s 0) (hp : ContDiffAt ℝ 1 p 0)
    (ha : ContDiffAt ℝ 1 a 0) (hb : ContDiffAt ℝ 1 b 0)
    (hs' : s 0 ∈ Ioo 0 L) (hp' : 0 < p 0) (ha' : 0 < a 0) (hb' : 2 < b 0) :
    ∃ d : ℝ, 0 < d ∧ SquareModulus vol01 (transformed L d s p a b) := by
  have hL := hs'.1.trans hs'.2
  obtain ⟨d,hd⟩ := exists_gt (max (1 / p 0) (3 / (p 0 * a 0)))
  have h1 := (div_lt_iff₀ hp').mp ((max_lt_iff.mp hd).1)
  have h2 := (div_lt_iff₀ (mul_pos hp' ha')).mp ((max_lt_iff.mp hd).2)
  have h3 := div_pos hs'.1 hL
  refine ⟨d, (div_pos one_pos hp').trans (max_lt_iff.mp hd).1,
    genbeta_chart ((hs.div_const L).rpow hp h3.ne') (contDiffAt_const.mul hp)
      ((((contDiffAt_const.mul hp).mul ha).sub contDiffAt_const).div_const 2)
      ((hb.sub contDiffAt_const).div_const 2) ?_ h1 ?_ ?_⟩
  · exact ⟨rpow_pos_of_pos h3 _,rpow_lt_one h3.le ((div_lt_one hL).mpr hs'.2) hp'⟩
  · linarith
  · linarith

/-- Apply an affine change putting the true interval strictly inside
the observation interval. Both endpoint coordinates may then move. -/
theorem nsbeta_regular {l u a b : E → ℝ}
    (hl : ContDiffAt ℝ 1 l 0) (hu : ContDiffAt ℝ 1 u 0)
    (ha : ContDiffAt ℝ 1 a 0) (hb : ContDiffAt ℝ 1 b 0)
    (h0 : 0 < l 0) (hlu : l 0 < u 0) (h1 : u 0 < 1)
    (ha' : 2 < a 0) (hb' : 2 < b 0) :
    SquareModulus vol01 (density
      (twoEdges l u (fun h ↦ (a h-1)/2) (fun h ↦ (b h-1)/2))) :=
  nsbeta_chart hl hu ((ha.sub contDiffAt_const).div_const 2)
    ((hb.sub contDiffAt_const).div_const 2) h0 hlu h1 (by linarith) (by linarith)

#print axioms Bound.edge
#print axioms Bound.normalize
#print axioms nsbeta_chart
#print axioms genbeta_chart
#print axioms nsbeta_regular
#print axioms genbeta_regular
end Asymptotics.Intrinsic.BetaPower
