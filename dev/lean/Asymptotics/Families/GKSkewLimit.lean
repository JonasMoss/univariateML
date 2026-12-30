module

public import Asymptotics.Families.GKTailSkew
import all Asymptotics.Families.GKTailSkewLimits
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Variable-skew g-and-k likelihood limits off the median

As skew diverges the other parameters may also vary. Off the limiting
median the log likelihood still converges to the rescaled symmetric
density. The latent coordinate remains separated from zero.

## Deviations

Values at the limiting median will require an extra parameter when
the median itself is free.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


abbrev Fit := Param × ℝ

def domain : Set Fit := {r | r.1 ∈ D}

def logLike (x : ℝ) (r : Fit) := L r.2 x r.1

theorem continuous_logLike (x : ℝ) : ContinuousOn (logLike x) domain := by
  have hc (y : ℝ) : Continuous (fun r : Fit ↦ Q r.2 r.1 y) := by
    unfold Q forward
    dsimp only [GK.shape]
    fun_prop (disch := intros; positivity)
  have hi : ContinuousOn (fun r : Fit ↦ inv r.2 x r.1) domain := by
    intro r hr
    apply tendsto_order.2
    constructor
    · intro y hy
      have h : Q r.2 r.1 y < x := ((mono hr r.2) hy).trans_eq (eval_inv hr r.2 x)
      filter_upwards [self_mem_nhdsWithin,mem_nhdsWithin_of_mem_nhds
        (((hc y).tendsto r).eventually (Iio_mem_nhds h))] with t ht ha
      exact (mono ht t.2).lt_iff_lt.mp (lt_of_lt_of_eq ha (eval_inv ht t.2 x).symm)
    · intro y hy
      have h : x < Q r.2 r.1 y := (eval_inv hr r.2 x).symm.trans_lt ((mono hr r.2) hy)
      filter_upwards [self_mem_nhdsWithin,mem_nhdsWithin_of_mem_nhds
        (((hc y).tendsto r).eventually (Ioi_mem_nhds h))] with t ht ha
      exact (mono ht t.2).lt_iff_lt.mp ((eval_inv ht t.2 x).trans_lt ha)
  apply ContinuousOn.congr _ (fun r (hr : r ∈ domain) ↦ L_inv (p := r.1) hr r.2 x)
  unfold score
  apply ContinuousOn.sub (by fun_prop)
  apply ContinuousOn.log
  · unfold jac
    dsimp only [GK.shape]
    fun_prop (disch := intros; positivity)
  · exact fun r hr ↦ ((GK.regular r.2).positive hr.1 hr.2 _).ne'

variable {ι : Type*} {F : Filter ι} {u : ι → Param} {s : ι → ℝ}

private theorem to_end (hp : p ∈ D) (hu : ∀ᶠ i in F, u i ∈ D) (ht : Tendsto u F (𝓝 p))
    {c : ℝ} (hc : 0 < c)
    (hb : Tendsto (fun i ↦ coeff (s i * inv (s i) x (u i))) F (𝓝 c))
    (hd : Tendsto (fun i ↦ slope (s i * inv (s i) x (u i))) F (𝓝 c)) :
    Tendsto (fun i ↦ L (s i) x (u i)) F (𝓝 (L 0 x (resized p c))) := by
  let r := resized p c
  have hr : r ∈ D := mem_resize hp hc
  have hz : Tendsto (fun i ↦ inv (s i) x (u i)) F (𝓝 (inv 0 x r)) := by
    have h : Continuous (fun w : Param × ℝ ↦ resized w.1 w.2) := by unfold resized; fun_prop
    have hw : Tendsto (fun i ↦ resized (u i) (coeff (s i * inv (s i) x (u i))))
        F (𝓝[D] r) := tendsto_nhdsWithin_iff.mpr
      ⟨(h.tendsto (p,c)).comp (ht.prodMk_nhds hb),hu.mono fun _ h ↦ mem_resize h (pos_coeff _)⟩
    apply ((continuous_inv 0 x r hr).tendsto.comp hw).congr'
    filter_upwards [hu] with i hi
    exact as_inv hi _ _
  have hj := (GK.regular 0).positive hr.1 hr.2 (inv 0 x r)
  change 0 < jac _ (resized p c).1.2 (resized p c).2 _ at hj
  rw [J_sym] at hj
  have hJ : Continuous (fun w : Param × ℝ × ℝ × ℝ ↦ J w.1 w.2.1 w.2.2.1 w.2.2.2) := by
    unfold J
    fun_prop (disch := intros; positivity)
  have hlim := (hJ.tendsto (p,inv 0 x r,c,c)).comp
    (ht.prodMk_nhds (hz.prodMk_nhds (hb.prodMk_nhds hd)))
  have hh := (((hz.pow 2).neg.div_const 2).sub (hlim.log hj.ne'))
  rw [L_inv hr,score,J_sym]
  apply hh.congr'
  filter_upwards [hu] with i hi
  rw [L_inv hi,score,J_eq]
  rfl

/-- The two rescaled densities apply when the median moves as well. -/
theorem off_center (hp : p ∈ D) (hu : ∀ᶠ i in F, u i ∈ D) (ht : Tendsto u F (𝓝 p))
    (ha : a ≠ 0) (hs : Tendsto s F atTop) (hx : x ≠ p.1.1) :
    Tendsto (fun i ↦ L (a * s i) x (u i)) F (𝓝 (endScore a x p)) := by
  let r := resized p (9/5)
  have hr : r ∈ D := mem_resize hp (by norm_num)
  obtain ⟨y,hy,he⟩ := signed hr 0 x
  have h : a * (x - p.1.1) = y * (a * inv 0 x r) := by
    change x - p.1.1 = _ at he
    rw [he]
    ring
  have hv : Tendsto (fun i ↦ a * inv 0 x (resized (u i) (9/5))) F (𝓝 (a * inv 0 x r)) := by
    have hm : Tendsto (fun i ↦ resized (u i) (9/5)) F (𝓝[D] r) :=
      tendsto_nhdsWithin_iff.mpr ⟨((show Continuous (fun q ↦ resized q (9/5)) by
        unfold resized; fun_prop).tendsto p).comp ht,hu.mono fun _ h ↦ mem_resize h (by norm_num)⟩
    exact ((continuous_inv 0 x r hr).tendsto.comp hm).const_mul a
  have hw : Tendsto (fun i ↦ a * (x - (u i).1.1)) F (𝓝 (a * (x - p.1.1))) :=
    (ht.fst_nhds.fst_nhds.const_sub x).const_mul a
  rw [endScore,ite_eq_right hx]
  rcases lt_or_gt_of_ne (mul_ne_zero ha (sub_ne_zero.mpr hx)) with hn|hn
  · rw [ite_eq_right hn.not_gt]
    have hl := hs.atTop_mul_neg (neg_of_mul_neg_right
      (h ▸ hn : y * (a * inv 0 x r) < 0) hy.le) hv
    have hz : Tendsto (fun i ↦ a * s i * inv (a * s i) x (u i)) F atBot := by
      refine tendsto_atBot_mono' F ?_ hl
      filter_upwards [hu,hs.eventually (eventually_ge_atTop 0),hw.eventually (gt_mem_nhds hn)]
        with i hi hs' hx'
      simp only [mul_comm a (s i),mul_assoc]
      exact mul_le_mul_of_nonneg_left ((GKTail.compare hi _ _).2 hx') hs'
    exact to_end hp hu ht (by norm_num) (neg_limits.1.comp hz) (neg_limits.2.comp hz)
  · rw [ite_eq_left hn]
    have hl := hs.atTop_mul_pos (pos_of_mul_pos_right
      (h ▸ hn : 0 < y * (a * inv 0 x r)) hy.le) hv
    have hz : Tendsto (fun i ↦ a * s i * inv (a * s i) x (u i)) F atTop := by
      refine tendsto_atTop_mono' F ?_ hl
      filter_upwards [hu,hs.eventually (eventually_ge_atTop 0),hw.eventually (lt_mem_nhds hn)]
        with i hi hs' hx'
      simp only [mul_comm a (s i),mul_assoc]
      exact mul_le_mul_of_nonneg_left ((GKTail.compare hi _ _).1 hx') hs'
    exact to_end hp hu ht (by norm_num) (pos_limits.1.comp hz) (pos_limits.2.comp hz)

end
end Asymptotics.GKSkew
end
