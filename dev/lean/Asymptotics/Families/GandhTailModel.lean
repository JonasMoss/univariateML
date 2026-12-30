module

public import Asymptotics.Families.GandhConsistency
public import UnivariateML.Family.GandhTail
import all Asymptotics.Families.GQuantileTransport
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.LinearAlgebra.Matrix.Notation

/-!
# The Tukey g-and-h likelihood with varying tail

Use the public median, scale and tail as parameters. The normalizing
constant cancels in log likelihood differences. The inverse quantile
is continuous on the open support. At the edge of support the density
continues by zero because escaping normal coordinates force it to zero.

## Deviations

Skew is fixed. All comparisons use the nonnegative tail branch.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GandhTail

noncomputable section

abbrev Param := (ℝ × ℝ) × ℝ

def D : Set Param := {p | 0 < p.1.2 ∧ 0 ≤ p.2}

def loc (p : Param) : GQuantileWald.V := !₂[p.1.1, p.1.2]

def Q (g : ℝ) (p : Param) := forward (Gandh.shape g) p.1.1 p.1.2 p.2

def inv (g x : ℝ) (p : Param) := Function.invFun (Q g p) x

open Classical in
def pdf (g x : ℝ) (p : Param) :=
  if x ∈ range (Q g p) then exp (score (Gandh.shape g) p.1.2 p.2 (inv g x p)) else 0

def μ (g : ℝ) (p : Param) := law (Gandh.shape g) p.2 (loc p)

variable {p q : Param} {g z : ℝ}

theorem loc_mem (hp : p ∈ D) : loc p ∈ GQuantileWald.D := hp.1

theorem mono (hp : p ∈ D) (g : ℝ) : StrictMono (Q g p) :=
  Gandh.increasing _ _ hp.1 hp.2

theorem derivQ (g : ℝ) (p : Param) (z : ℝ) :
    HasDerivAt (Q g p) (jac (Gandh.shape g) p.1.2 p.2 z) z :=
  derivative _ _ _ _ (Gandh.deriv_B g z) (Gandh.deriv_L g z)

theorem Q_cont (p : Param) (g : ℝ) : Continuous (Q g p) :=
  continuous_iff_continuousAt.mpr fun z ↦ (derivQ g p z).continuousAt

theorem continuous_Q (g z : ℝ) : Continuous (fun p ↦ Q g p z) := by
  unfold Q forward
  fun_prop

theorem inv_eval (hp : p ∈ D) (g z : ℝ) : inv g (Q g p z) p = z :=
  Function.leftInverse_invFun (mono hp g).injective z

theorem eval_inv {x : ℝ} (hx : x ∈ range (Q g p)) : Q g p (inv g x p) = x :=
  Function.invFun_eq hx

theorem pdf_eq (hp : p ∈ D) (g z : ℝ) :
    pdf g (Q g p z) p = exp (score (Gandh.shape g) p.1.2 p.2 z) := by
  rw [pdf, ite_eq_left (mem_range_self z), inv_eval hp]

theorem nn (g x : ℝ) (p : Param) : 0 ≤ pdf g x p := by
  unfold pdf
  split <;> positivity

theorem pos_iff (g x : ℝ) (p : Param) : 0 < pdf g x p ↔ x ∈ range (Q g p) := by
  unfold pdf
  split <;> simp_all [exp_pos]

private theorem bracket {x a b : ℝ} (hp : p ∈ D)
    (ha : Q g p a ≤ x) (hb : x ≤ Q g p b) : x ∈ range (Q g p) := by
  have h := (mono hp g).le_iff_le.mp (ha.trans hb)
  obtain ⟨z,_,hz⟩ := intermediate_value_Icc h (Q_cont _ g).continuousOn
    (show x ∈ Icc _ _ from ⟨ha,hb⟩)
  exact ⟨z,hz⟩

private theorem nearby {x : ℝ} (hp : p ∈ D) (hx : x ∈ range (Q g p)) :
    ∀ᶠ r in 𝓝[univ ×ˢ D] (x,p), r.1 ∈ range (Q g r.2) := by
  obtain ⟨z,rfl⟩ := hx
  have ho : IsOpen {r : ℝ × Param | Q g r.2 (z-1) < r.1 ∧ r.1 < Q g r.2 (z+1)} :=
    (isOpen_lt ((continuous_Q _ _).comp continuous_snd) continuous_fst).inter
      (isOpen_lt continuous_fst ((continuous_Q _ _).comp continuous_snd))
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
    (ho.mem_nhds (x := (Q g p z,p)) ⟨mono hp g (by linarith),mono hp g (by linarith)⟩)]
    with r hr h
  exact bracket hr.2 h.1.le h.2.le

private theorem joint_inv {x : ℝ} (hp : p ∈ D) (hx : x ∈ range (Q g p)) :
    ContinuousWithinAt (Function.uncurry (inv g)) (univ ×ˢ D) (x,p) := by
  apply tendsto_order.2
  constructor
  · intro y hy
    have h : Q g p y < x := ((mono hp g) hy).trans_eq (eval_inv hx)
    have ho : IsOpen {r : ℝ × Param | Q g r.2 y < r.1} :=
      isOpen_lt ((continuous_Q g y).comp continuous_snd) continuous_fst
    filter_upwards [self_mem_nhdsWithin, nearby hp hx, mem_nhdsWithin_of_mem_nhds
      (ho.mem_nhds (x := (x,p)) h)] with r hr hv hu
    exact (mono hr.2 g).lt_iff_lt.mp (lt_of_lt_of_eq hu (eval_inv hv).symm)
  · intro y hy
    have h : x < Q g p y := (eval_inv hx).symm.trans_lt ((mono hp g) hy)
    have ho : IsOpen {r : ℝ × Param | r.1 < Q g r.2 y} :=
      isOpen_lt continuous_fst ((continuous_Q g y).comp continuous_snd)
    filter_upwards [self_mem_nhdsWithin, nearby hp hx, mem_nhdsWithin_of_mem_nhds
      (ho.mem_nhds (x := (x,p)) h)] with r hr hv hu
    exact (mono hr.2 g).lt_iff_lt.mp ((eval_inv hv).trans_lt hu)

theorem joint_pdf (g : ℝ) :
    ContinuousOn (Function.uncurry (pdf g)) (univ ×ˢ D) := by
  rintro ⟨x,p⟩ ⟨_,hp⟩
  by_cases hx : x ∈ range (Q g p)
  · have hi := joint_inv hp hx
    have hc : ContinuousWithinAt (fun r : ℝ × Param ↦ exp (score (Gandh.shape g)
        r.2.1.2 r.2.2 (Function.uncurry (inv g) r))) (univ ×ˢ D) (x,p) := by
      apply ContinuousWithinAt.rexp
      unfold score
      apply ContinuousWithinAt.sub (by fun_prop)
      apply ContinuousWithinAt.log
      · have hd := (Gandh.regular g).contD
        have hl := (Gandh.regular g).contL
        have hb := (Gandh.regular g).contB
        have ht := (Gandh.regular g).contP
        unfold jac
        fun_prop
      · exact ((Gandh.regular g).positive hp.1 hp.2 _).ne'
    apply hc.congr_of_eventuallyEq _ (by exact ite_eq_left hx)
    filter_upwards [nearby hp hx] with r hr
    exact ite_eq_left hr
  change Tendsto _ _ (𝓝 (pdf g x p))
  rw [pdf, ite_eq_right hx]
  apply tendsto_order.2
  constructor
  · exact fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le (nn _ _ _)
  intro b hb
  let c := p.1.2/2
  have hc : 0 < c := half_pos hp.1
  let R := -log c + (|g|+1)^2/2 - log b
  have ho : IsOpen {r : ℝ × Param | c < r.2.1.2 ∧
      (r.1 < Q g r.2 (-R) ∨ Q g r.2 R < r.1)} :=
    (isOpen_lt (continuous_const (y := c)) (show Continuous (fun r : ℝ × Param ↦ r.2.1.2) by
      fun_prop)).inter
      ((isOpen_lt continuous_fst ((continuous_Q _ _).comp continuous_snd)).union
        (isOpen_lt ((continuous_Q _ _).comp continuous_snd) continuous_fst))
  have he : x < Q g p (-R) ∨ Q g p R < x := by
    by_contra! h
    exact hx (bracket hp h.1 h.2)
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
    (ho.mem_nhds (x := (x,p)) ⟨half_lt_self hp.1,he⟩)] with r hr hu
  change pdf g r.1 r.2 < b
  unfold pdf
  split
  · rename_i hv
    have h : R < |inv g r.1 r.2| := by
      by_contra! h
      have ht := (mono hr.2 g).monotone
      have hl := (ht (abs_le.mp h).1).trans_eq (eval_inv hv)
      have hr' := (eval_inv hv).symm.trans_le (ht (abs_le.mp h).2)
      exact hu.2.elim hl.not_gt hr'.not_gt
    rw [← lt_log_iff_exp_lt hb]
    exact lt_of_le_of_lt (UnivariateML.GandhTail.score_scale hr.2.1 hr.2.2 hc hu.1.le g _)
      (by unfold R at h; linarith)
  · exact hb

theorem cont_x (hp : p ∈ D) (g : ℝ) : Continuous (fun x ↦ pdf g x p) :=
  (joint_pdf g).comp_continuous (continuous_id.prodMk continuous_const) (fun _ ↦ ⟨trivial,hp⟩)

theorem cont (g x : ℝ) : ContinuousOn (pdf g x) D :=
  (joint_pdf g).comp (continuousOn_const.prodMk continuousOn_id) (fun _ hp ↦ ⟨trivial,hp⟩)

theorem prob (_hp : p ∈ D) (g : ℝ) : IsProbabilityMeasure (μ g p) :=
  (Measure.isProbabilityMeasure_map_iff (Q_cont p g).measurable.aemeasurable).mpr inferInstance

theorem atomless (hp : p ∈ D) (g x : ℝ) : μ g p {x} = 0 := by
  change (gaussianReal 0 1).map (Q g p) {x} = 0
  rw [Measure.map_apply (Q_cont p g).measurable (measurableSet_singleton _)]
  by_cases hx : x ∈ range (Q g p)
  · obtain ⟨z,rfl⟩ := hx
    rw [show Q g p ⁻¹' {Q g p z} = {z} by ext y; exact (mono hp g).injective.eq_iff]
    exact gaussianReal_absolutelyContinuous 0 one_ne_zero (measure_singleton _)
  · rw [show Q g p ⁻¹' {x} = ∅ from eq_empty_of_forall_notMem fun z hz ↦ hx ⟨z,hz⟩,
      measure_empty]

theorem pos_ae (hp : p ∈ D) (g : ℝ) : ∀ᵐ x ∂μ g p, 0 < pdf g x p := by
  apply (ae_map_iff (Q_cont p g).measurable.aemeasurable
    (measurableSet_lt measurable_const (cont_x hp g).measurable)).mpr
  exact ae_of_all _ fun z ↦ (pos_iff g _ p).mpr (mem_range_self z)

end
end Asymptotics.GandhTail
end
