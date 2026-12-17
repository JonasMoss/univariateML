module

public import Asymptotics.Families.SkewNormalWindow
public import Asymptotics.Families.SkewNormalSelection
import TauCeti.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # Agreement of all skew-normal chart maximizers

The comparison includes the exact decision even at zero. The result
is simultaneous in the maximizing choice on a common probability-one
set, before transporting it to the unordered sample.

## Deviations

The edge coupling here requires convergence of the first two moments
along the path. Their almost sure convergence is proved separately.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewNormalAgreement
open HalfNormalSelectionRate LeftEMGEdgeWindow LeftEMGEdgeWinner
open SkewNormalChart SkewNormalRace SkewNormalWindow SkewNormalSelection
open Twopiece4GedPathLaw

abbrev Edge := (Point × ℝ) × (ℝ × ℝ) × (ℝ × ℝ)

noncomputable def edge (b : ℝ) (x : ℕ → ℝ) : Edge :=
  ((winner x, if winner x = 0 then 1 else 0), (x 0, value x),
    (HalfNormalProfileRate.m (sqrt 2*b), 0))

noncomputable def statistic (b : ℝ) (n : ℕ) (y : Fin n → ℝ) : Edge :=
  let p := fit b n y
  ((p, if p = 0 then 1 else 0), (n*c b*low n y, objective b n y p),
    (avg n y, (sqrt n)⁻¹))

variable {b : ℝ}

theorem edge_measurable (b : ℝ) : Measurable (edge b) :=
  (measurable_winner.prodMk (Measurable.ite
    (measurableSet_eq_fun measurable_winner measurable_const) measurable_const
    measurable_const)).prodMk (((measurable_pi_apply 0).prodMk measurable_value).prodMk
      measurable_const)

theorem statistic_measurable (hb : 0 < b) (n : ℕ) : Measurable (statistic b n) := by
  have hf := fit_measurable hb n
  exact (hf.prodMk (Measurable.ite (measurableSet_eq_fun hf measurable_const)
    measurable_const measurable_const)).prodMk
    (((measurable_const.mul (low_cont n).measurable).prodMk
      ((objective_measurable b n).comp (measurable_id.prodMk hf))).prodMk
        ((avg_cont n).measurable.prodMk measurable_const))

theorem statistic_perm (hb : 0 < b) {n : ℕ} (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    statistic b n (y ∘ σ) = statistic b n y := by
  simp only [statistic, fit_perm hb, low_perm, objective_perm, avg_perm]

theorem agreement (hb : 0 < b) : ∀ᵐ x ∂stdExpSpace,
    Tendsto (fun n ↦ avg n (obs b n x)) atTop (𝓝 (HalfNormalProfileRate.m (sqrt 2*b))) →
    Tendsto (fun n ↦ sq n (obs b n x)) atTop (𝓝 (b^2)) →
    Tendsto (fun n ↦ statistic b n (obs b n x)) atTop (𝓝 (edge b x)) ∧
    ∀ ε : ℝ, 0 < ε → ∀ᶠ n in atTop, obs b n x ∉ bad b ε n := by
  filter_upwards [raw_positive, window hb, unique, unique_winner] with x hx hw hu hw'
  intro ha hs
  obtain ⟨K, W, hK⟩ := hw ha hs
  obtain ⟨hp, hmax⟩ := (hw' (winner x)).mpr rfl
  constructor
  · have ht := W.selection hu hp hmax (w := fun n ↦ fit b n (obs b n x)) (by
      filter_upwards [W.attain hK] with n hn
      have hf := fit_spec hb n (obs b n x)
      exact ⟨hf.1,(hf.2 hn).1⟩)
    have hN := (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop
    exact (ht.fst_nhds.fst_nhds.prodMk_nhds ht.snd_nhds).prodMk_nhds
      (((low_scaled_limit hb hx).prodMk_nhds ht.fst_nhds.snd_nhds).prodMk_nhds
        (ha.prodMk_nhds hN))
  intro ε hε
  have hU : {z : Point × ℝ | dist z.1 (winner x) < ε/2} ∈ 𝓝 (winner x, limit x (winner x)) :=
    continuous_fst.continuousAt.preimage_mem_nhds (Metric.ball_mem_nhds _ (by positivity))
  filter_upwards [W.all_winners hu hp hmax hU] with n hn
  rintro ⟨p,hp,hm,q,hq,hq',hd⟩
  obtain ⟨hdp, hep⟩ := hn p hp hm
  obtain ⟨hdq, heq⟩ := hn q hq hq'
  change dist p (winner x) < ε/2 at hdp
  change dist q (winner x) < ε/2 at hdq
  have hd' : dist p q < ε := by linarith [dist_triangle_right p q (winner x)]
  rw [Prod.dist_eq] at hd
  simp only [hep, heq, dist_self, max_eq_left dist_nonneg] at hd
  exact hd'.not_ge hd

/-- The limiting displacement, width and gain are independent of the
first arrival. The selector itself need not be independent of its first
input on paths where the maximizing comparison is ambiguous. -/
theorem first_independent :
    IndepFun (fun x : Path ↦ x 0) (fun x ↦ (winner x, value x)) stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let e : Unit → ℕ := fun _ ↦ 0
  let g : ℕ → ℕ := fun j ↦ j + 1
  let a (x : Path) (i : Unit) := x (e i)
  let t (x : Path) (j : ℕ) := x (g j)
  have ha : Measurable a := Measurable.of_eval fun i ↦ measurable_pi_apply (e i)
  have ht : Measurable t := Measurable.of_eval fun i ↦ measurable_pi_apply (g i)
  have hd : Disjoint (range e) (range g) := by
    rw [Set.disjoint_left]
    rintro _ ⟨i,rfl⟩ ⟨j,hj⟩
    exact Nat.succ_ne_zero j hj
  have hI : IndepFun a t stdExpSpace := by
    rw [indepFun_iff_map_prod_eq_prod_map_map ha.aemeasurable ht.aemeasurable, stdExpSpace_def]
    have hg : Function.Injective g := add_left_injective 1
    have he := TauCeti.Probability.infinitePi_map_pair_comp (fun _ : ℕ ↦ expMeasure 1)
      (e := e) (g := g) hg hd
    unfold a t
    rw [Measure.map_infinitePi_infinitePi_of_inj hg]
    exact he
  let B (x : Path) : Path := fun j ↦ Nat.casesOn j 1 x
  have hB : Measurable B := by
    apply Measurable.of_eval
    rintro (_ | j)
    · exact measurable_const
    · exact measurable_pi_apply j
  have h := hI.comp (measurable_pi_apply ()) ((measurable_winner.prodMk measurable_value).comp hB)
  refine h.congr (ae_of_all _ fun _ ↦ rfl) ?_
  filter_upwards [raw_positive, tail_good, gap_upper_ae, unique_winner] with x hx hg hu hw
  have hpos : ∀ j, 0 < B (t x) j := by
    rintro (_ | j)
    · exact one_pos
    · exact hx (j+1)
  have hwin := winner_spec (B (t x)) ⟨hpos,hg,hu⟩
  have he : winner (B (t x)) = winner x := (hw _).mp hwin
  change (winner (B (t x)), limit (B (t x)) (winner (B (t x)))) = (winner x, value x)
  rw [he]
  rfl

end Asymptotics.SkewNormalAgreement
