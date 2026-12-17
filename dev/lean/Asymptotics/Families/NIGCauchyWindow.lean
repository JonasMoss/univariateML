module

public import Asymptotics.Families.NIGCauchyTrial
public import Asymptotics.Families.NIGCauchyIndependent
public import Asymptotics.Families.NIGCauchyRate
public import Asymptotics.Basic.CompactTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Simultaneous confinement at the Cauchy apex

The regular quadratic upper bound controls the amount the regular fit
can subsidize an extreme tail fit. Superlinear growth of the limiting
penalty then bounds both tail coordinates. Substituting back gives the
regular rate and the limiting objective on each convergent path.

## Deviations

The input is a path on which the signed mean, the regular score and
the local expansions have their indicated limits. The statistical
transfer to such paths is separate.
-/

@[expose] public section
open Real Set Filter Topology RealInnerProductSpace
open UnivariateML.NIG2Escape
open Asymptotics.Face (criterion)
namespace Asymptotics.NIGCauchy
open LeftEMGEdgeUnique (good)

variable {ι : Type*} {l : Filter ι} {p : BhattRace.Path} {N : ι → ℕ} {q : ι → Param}
  {S : ℝ} {z : V} {U : Submodule ℝ V} {held apex : Bool}

def Expansion (p : BhattRace.Path) (N : ι → ℕ) (l : Filter ι) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ r > 0, ∀ᶠ j in l, ∀ v : V, ‖v - center‖ ≤ r →
    |regGain (obs (N j) p) v + criterion J (bulk (N j) p) (√(N j:ℝ) • (v-center))| ≤
      ε * ‖√(N j:ℝ) • (v-center)‖^2

theorem Expansion.mono {l' : Filter ι} (h : Expansion p N l) (he : l' ≤ l) : Expansion p N l' := by
  intro ε hε
  obtain ⟨r,hr,h⟩ := h ε hε
  exact ⟨r,hr,h.filter_mono he⟩

theorem Expansion.along (h : Expansion p N l) (hq : Tendsto q l (𝓝 truth))
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in l, |regGain (obs (N i) p) (base (q i)) +
      criterion J (bulk (N i) p) (regular (N i) (q i))| ≤ ε * ‖regular (N i) (q i)‖^2 := by
  obtain ⟨r,hr,hu⟩ := h ε he
  filter_upwards [hu,Metric.tendsto_nhds.mp ((base_continuous.tendsto _).comp hq) r hr]
    with i hi hi'
  rw [dist_eq_norm] at hi'
  exact hi _ hi'.le

private theorem quadratic {M A : ℝ} {v z : V} (hz : ‖z‖ ≤ M)
    (he : |A + criterion J z v| ≤ curvature.curvature / 4 * ‖v‖ ^ 2) :
    A + curvature.curvature / 8 * ‖v‖^2 ≤ 2*M^2 / curvature.curvature := by
  have hh := curvature.lower v
  have hl := (real_inner_le_norm z v).trans (mul_le_mul_of_nonneg_right hz (norm_nonneg _))
  have hu := (le_abs_self _).trans he
  unfold criterion at hu
  have hk := curvature.positive
  have h : M * ‖v‖ - curvature.curvature / 8 * ‖v‖^2 ≤ 2*M^2 / curvature.curvature := by
    apply (le_div_iff₀ hk).mpr
    nlinarith only [sq_nonneg (curvature.curvature * ‖v‖ - 4*M)]
  linarith

theorem window [l.NeBot] (hx : p.2 ∈ good) (hn : Tendsto N l atTop)
    (hs : Tendsto (fun j ↦ mean (obs (N j) p)) l (𝓝 S))
    (hz : Tendsto (fun j ↦ bulk (N j) p) l (𝓝 z)) (he : Expansion p N l)
    (hq : Tendsto q l (𝓝 truth))
    (hw : ∀ᶠ j in l, Win (obs (N j) p) U held apex (q j)) :
    ∃ B : ℝ, ∀ᶠ j in l, ‖regular (N j) (q j)‖ ≤ B ∧ ‖scaled (N j) (q j)‖ ≤ B := by
  obtain ⟨M,hM⟩ := hz.norm.isBoundedUnder_le.eventually_le
  let C := 2*M^2 / curvature.curvature
  let k := curvature.curvature / 8
  have hk : 0 < k := div_pos curvature.positive (by norm_num)
  have h : ∀ᶠ j in l, -C + k * ‖regular (N j) (q j)‖ ^ 2 ≤
      tail (obs (N j) p) (base (q j)) (scaled (N j) (q j)) := by
    filter_upwards [hn.eventually (eventually_gt_atTop 0),hw,hM,
      he.along hq (div_pos curvature.positive (by norm_num : (0:ℝ) < 4))]
      with j hj hjw hm hr
    have hg : 0 ≤ gain (obs (N j) p) (q j) :=
      sub_nonneg.mpr (hjw.2 (truth_mem U held apex))
    rw [gain_eq hj _ hjw.1] at hg
    have hq' := quadratic hm hr
    unfold C k
    linarith
  obtain ⟨R,hR⟩ := tail_bound (p:=p) hx hn ((base_continuous.tendsto _).comp hq) hs
    (hw.mono fun j hj ↦ scaled_mem (N j) hj.1)
    (h.mono fun j hj ↦ (le_add_of_nonneg_right (mul_nonneg hk.le (sq_nonneg _))).trans hj)
  refine ⟨max (√((R+C)/k)) R,?_⟩
  filter_upwards [h,hR] with j hj hR'
  refine ⟨le_max_of_le_left ?_,hR'.1.trans (le_max_right _ _)⟩
  apply le_sqrt_of_sq_le
  rw [le_div_iff₀ hk,mul_comm]
  linarith only [hj.trans hR'.2]

theorem gain_limit [l.NeBot] (hx : p.2 ∈ good) (hn : Tendsto N l atTop)
    (hs : Tendsto (fun j ↦ mean (obs (N j) p)) l (𝓝 S))
    (hz : Tendsto (fun j ↦ bulk (N j) p) l (𝓝 z)) (he : Expansion p N l)
    (hq : Tendsto q l (𝓝 truth)) (hw : ∀ᶠ j in l, q j ∈ feasibleSet U held apex)
    {v : V} {a : ℝ × ℝ} (hv : Tendsto (fun j ↦ regular (N j) (q j)) l (𝓝 v))
    (ha : Tendsto (fun j ↦ scaled (N j) (q j)) l (𝓝 a)) :
    Tendsto (fun j ↦ gain (obs (N j) p) (q j)) l
      (𝓝 (-criterion J z v + objective (points p.2) S a)) := by
  have ht := tail_limit (p:=p) hx hn ((base_continuous.tendsto _).comp hq) hs
    (hw.mono fun j hj ↦ scaled_mem (N j) hj) ha
  have h0 : Tendsto (fun j ↦ regGain (obs (N j) p) (base (q j)) +
      criterion J (bulk (N j) p) (regular (N j) (q j))) l (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    let M := ‖v‖^2 + 1
    have hM : 0 < M := by unfold M; positivity
    filter_upwards [he.along hq (div_pos hε hM),
      (hv.norm.pow 2).eventually (gt_mem_nhds (show ‖v‖^2 < M by unfold M; linarith))]
      with i hi h
    rw [Real.dist_eq,sub_zero]
    exact hi.trans_lt ((mul_lt_mul_of_pos_left h (div_pos hε hM)).trans_eq
      (div_mul_cancel₀ ε hM.ne'))
  have hc := ((Face.continuous_criterion J).tendsto _).comp (hz.prodMk_nhds hv)
  have hb : Tendsto (fun j ↦ regGain (obs (N j) p) (base (q j))) l (𝓝 (-criterion J z v)) := by
    simpa only [Function.comp_apply,zero_sub,add_sub_cancel_right] using h0.sub hc
  apply (hb.add ht).congr'
  filter_upwards [hw,hn.eventually (eventually_gt_atTop 0)] with j hj hj'
  exact (gain_eq hj' _ hj).symm

end Asymptotics.NIGCauchy
