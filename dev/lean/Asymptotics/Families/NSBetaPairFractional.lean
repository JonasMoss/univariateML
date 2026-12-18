module

public import Asymptotics.Edge.PairScore
public import Asymptotics.Families.NSBetaFractionalJoint
public import Asymptotics.Families.NSBetaTwoCriticalJoint
public import Asymptotics.Families.NSBetaConditionalTwoBelowTwoStatistics
public import Asymptotics.Families.NSBetaAffine

set_option linter.style.header false

/-!
# Two fractional endpoints of the nonstandard beta likelihood

The scalar fits each hold the other endpoint at its true value.
On the individual endpoint scales the pair of these oracles locates
the joint maximum to arbitrary accuracy with probability tending to one.

## Deviations

Both shapes are fixed in (1,2). Observations have been standardized to
(0,1), and displacements point outwards. The comparison uses outer
probabilities and does not supply a measurable maximizer or prove
independence of the two scalar limits.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.NSBetaPairFractional

open Edge.PairScore NSBetaMixedContrast NSBetaFractionalClearance
open NSBetaFractionalJoint
open NSBetaConditionalTwoBelowTwoStatistics (reflect reflect_obs)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a b : ℝ}

noncomputable def anchor (s : IIDSample P (betaMeasure a b)) :=
  NSBetaEdge.widthStatistic s (rate a b)

def cleared {n : ℕ} (d : Fin n → ℝ) (R x : ℝ) : Prop :=
  ∀ i, 0 < d i + x / R

/-- A simultaneous bound, clearance and quadratic drop on a fixed
radius chosen for the requested error probability. -/
theorem single_peak (ha : 1 < a) (ha2 : a < 2) (hb : 0 < b)
    (s : IIDSample P (betaMeasure a b)) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ M ≥ 0, ∃ r > 0, ∃ c > 0, ∀ᶠ n in atTop,
      P {w | ¬ Peak (fun x ↦ contrast (fun i : Fin n ↦ s.obs i w) a b (x / rate a b n) 0)
        (cleared (fun i : Fin n ↦ s.obs i w) (rate a b n)) (anchor s n w) M r c} < η := by
  let p : EuclideanSpace ℝ (Fin 2) := !₂[a,b]
  let e := Function.Embedding.refl (Fin 2)
  have hη2 : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hε : 0 < η/2/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff
    (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  obtain ⟨M,hM,hT⟩ := boundedInProbability_of_limit
    (oracle_limit (p:=p) ha ha2 hb s e) (η/2/2) hε
  obtain ⟨r,hr,hR⟩ := radius_probability (p:=p) ha ha2 hb s e (η/2/2) hε
  obtain ⟨c,hc,hG⟩ := separated_gap_probability (p:=p) ha ha2 hb s e (η/2) hη2
  refine ⟨M,hM,r,hr,c,hc,?_⟩
  filter_upwards [hT,hR,hG,eventually_gt_atTop (0:ℕ)] with n ht hrad hg hn
  have hrate : 0 < rate a b n := Edge.scale_pos (NSBetaEdge.edge (zero_lt_one.trans ha) hb).1 hn
  refine lt_of_le_of_lt (measure_mono ?_) ((measure_union_le _ _).trans_lt
    ((ENNReal.add_lt_add ((measure_union_le _ _).trans_lt
      ((ENNReal.add_lt_add ht hrad).trans_le (ENNReal.add_halves _).le)) hg).trans_le
      (ENNReal.add_halves _).le))
  intro w hw
  by_contra h
  apply hw
  let o := oracle p e s n w
  have ho : ‖o‖ ≤ M := le_of_not_gt fun hh ↦ h (Or.inl (Or.inl hh))
  have hδ : r < radius p e s n w := lt_of_not_ge fun hh ↦ h (Or.inl (Or.inr hh))
  have hw' (u : ℝ) (hu : |u - anchor s n w| ≤ r) :
      (u,o.2) ∈ Metric.closedBall o (radius p e s n w) := by
    rw [Metric.mem_closedBall, Prod.dist_eq, Real.dist_eq, dist_self]
    exact max_le (hu.trans hδ.le) (hr.trans hδ).le
  constructor
  · change |o.1| ≤ M
    rw [Prod.norm_def,Real.norm_eq_abs] at ho
    exact (le_max_left _ _).trans ho
  · intro u hu i
    have H := window_feasible (p:=p) (e:=e) (s:=s) (w:=w) hn hrate (hr.trans hδ) (hw' u hu)
    have hpos : 0 < rate a b n * s.obs i w + u := (hr.trans hδ).trans_le (H.2 i)
    rw [← mul_pos_iff_of_pos_left hrate, mul_add, mul_div_cancel₀ _ hrate.ne']
    exact hpos
  · intro u hu
    have H : c * ‖(u,o.2) - o‖^2 ≤ separated p e s n w o - separated p e s n w (u,o.2) :=
      le_of_not_gt fun hh ↦ h (Or.inr ⟨_,hw' u hu,hh⟩)
    rw [Prod.norm_def,Prod.snd_sub,sub_self,norm_zero,max_eq_left (norm_nonneg _),
      Prod.fst_sub,Real.norm_eq_abs,sq_abs] at H
    unfold separated at H
    dsimp only at H
    rw [sub_sub_sub_cancel_right,add_sub_add_right_eq_sub,sub_sub_sub_cancel_right] at H
    exact H

variable {n : ℕ}

noncomputable def objective (d : Fin n → ℝ) (a b R S : ℝ) (z : ℝ × ℝ) :=
  contrast d a b (z.1 / R) (z.2 / S)

def feasible (d : Fin n → ℝ) (R S : ℝ) (z : ℝ × ℝ) : Prop :=
  cleared d R z.1 ∧ cleared (fun i ↦ 1 - d i) S z.2

theorem width_pos (hn : 0 < n) {d : Fin n → ℝ} {R S : ℝ} {z : ℝ × ℝ}
    (hz : feasible d R S z) : 0 < 1 + z.1/R + z.2/S := by
  let j : Fin n := ⟨0,hn⟩
  linarith [hz.1 j, hz.2 j]

theorem objective_continuous (hn : 0 < n) (d : Fin n → ℝ) (a b R S : ℝ)
    {K : Set (ℝ × ℝ)} (hk : ∀ z ∈ K, feasible d R S z) :
    ContinuousOn (objective d a b R S) K := by
  intro z hz
  have h := hk z hz
  apply ContinuousAt.continuousWithinAt
  unfold objective contrast
  have hL (i : Fin n) :
      ContinuousAt (fun x : ℝ × ℝ ↦ log (d i + x.1/R)) z :=
    ContinuousAt.log (by fun_prop) (h.1 i).ne'
  have hR (i : Fin n) :
      ContinuousAt (fun x : ℝ × ℝ ↦ log (1 - d i + x.2/S)) z :=
    ContinuousAt.log (by fun_prop) (h.2 i).ne'
  have hW : ContinuousAt (fun x : ℝ × ℝ ↦ log (1 + x.1/R + x.2/S)) z :=
    ContinuousAt.log (by fun_prop) (width_pos hn h).ne'
  have HL : ContinuousAt (fun x : ℝ × ℝ ↦ ∑ i, log (d i + x.1/R)) z :=
    tendsto_finsetSum _ (fun i _ ↦ hL i)
  have HR : ContinuousAt (fun x : ℝ × ℝ ↦ ∑ i, log (1 - d i + x.2/S)) z :=
    tendsto_finsetSum _ (fun i _ ↦ hR i)
  exact ((((HL.const_mul _).add (HR.const_mul _)).sub (hW.const_mul _))).sub_const _

local notation "V" => EuclideanSpace ℝ (Fin 2)
noncomputable def coords (R S : ℝ) (p : V) : ℝ × ℝ :=
  (-p 0 * R, (p 1 - 1) * S)

noncomputable def endpoints (R S : ℝ) (z : ℝ × ℝ) : V :=
  !₂[-(z.1/R), 1 + z.2/S]

theorem undo {R S : ℝ} (hR : 0 < R) (hS : 0 < S) (z : ℝ × ℝ) :
    coords R S (endpoints R S z) = z := by
  simp [coords,endpoints,hR.ne',hS.ne']

open NSBetaBoth

theorem value {d : Fin n → ℝ} {y : Fin n → ℝ} (hy : ∀ i, sigmoid (y i) = d i)
    {R S : ℝ} (hR : 0 < R) (hS : 0 < S) (p : V)
    (hp : ∀ i, p 0 < sigmoid (y i) ∧ sigmoid (y i) < p 1) :
    (∑ i, criterion a b (y i) p) = (objective d a b R S (coords R S p) : EReal) := by
  rw [sum_eq,ite_eq_left hp]
  congr 1
  simp only [NSBetaJoint.kernel,hy,objective,coords,contrast,mul_div_cancel_right₀ _ hR.ne',
    mul_div_cancel_right₀ _ hS.ne', Matrix.cons_val_zero, Matrix.cons_val_one,
    Matrix.cons_val_two, Matrix.cons_val_three, Matrix.head_cons, Matrix.tail_cons,
    ← sub_eq_add_neg]
  simp_rw [show 1 - p 0 + (p 1 - 1) = p 1 - p 0 by ring,
    show ∀ x : ℝ, 1 - x + (p 1 - 1) = p 1 - x by intro; ring]
  simp only [Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,Beta.logPartition]
  ring

theorem global_strict_pair (ha : 1 < a) (hb : 1 < b) (hn : 0 < n)
    {d : Fin n → ℝ} (hd : ∀ i, 0 < d i ∧ d i < 1)
    {R S : ℝ} (hR : 0 < R) (hS : 0 < S) {z : ℝ × ℝ}
    (hz : feasible d R S z) (hm : IsLocalMax (objective d a b R S) z) :
    ∀ t, feasible d R S t → t ≠ z → objective d a b R S t < objective d a b R S z := by
  let y := fun i ↦ log (d i) - log (1 - d i)
  have hy (i : Fin n) : sigmoid (y i) = d i := by
    rw [sigmoid_def,show -y i = log (1 - d i) - log (d i) by unfold y;ring,
      exp_sub,exp_log (sub_pos.mpr (hd i).2),exp_log (hd i).1]
    field_simp [(hd i).1.ne']
    ring
  have H (x : ℝ × ℝ) (hx : feasible d R S x) (i : Fin n) :
      endpoints R S x 0 < sigmoid (y i) ∧ sigmoid (y i) < endpoints R S x 1 := by
    rw [hy]
    change -(x.1 / R) < d i ∧ d i < 1 + x.2 / S
    constructor <;> linarith [hx.1 i,hx.2 i]
  let L := fun p : V ↦ ∑ i, criterion a b (y i) p
  let m := endpoints R S z
  have Hval (x : ℝ × ℝ) (hx : feasible d R S x) :
      L (endpoints R S x) = (objective d a b R S x : EReal) := by
    unfold L
    rw [value hy hR hS _ (H x hx),undo hR hS]
  have hct : Continuous (coords R S) := by unfold coords; fun_prop
  have hm' : ∀ᶠ p in 𝓝 m, objective d a b R S (coords R S p) ≤ objective d a b R S z :=
    (show Tendsto (coords R S) (𝓝 m) (𝓝 z) from
      (undo hR hS z) ▸ hct.continuousAt (x:=m)).eventually hm
  let K := {p | L p ≤ L m}
  have hi : m ∈ interior K := by
    apply mem_interior_iff_mem_nhds.mpr
    filter_upwards [hm'] with p hp
    change L p ≤ L (endpoints R S z)
    rw [Hval z hz]
    by_cases hf : ∀ i, p 0 < sigmoid (y i) ∧ sigmoid (y i) < p 1
    · unfold L
      rw [value hy hR hS p hf,EReal.coe_le_coe_iff]
      exact hp
    · unfold L
      rw [sum_eq,ite_eq_right hf]
      exact bot_le
  intro t ht hne
  have hne' : endpoints R S t ≠ m := fun h ↦ hne (by
    simpa only [m,undo hR hS] using congrArg (coords R S) h)
  have hw : L (endpoints R S t) < L (endpoints R S z) :=
    global_strict_superunit ha hb hn y hi (H z hz) (fun _ h ↦ h) _ hne'
  rwa [Hval t ht,Hval z hz,EReal.coe_lt_coe_iff] at hw

def Winner (d : Fin n → ℝ) (a b R S : ℝ) (z : ℝ × ℝ) : Prop :=
  feasible d R S z ∧ ∀ t, feasible d R S t → t ≠ z →
    objective d a b R S t < objective d a b R S z

/-- The scale assumptions here are deterministic. For unequal endpoint
rates R and S the interaction only costs n/(R * S). -/
theorem joint_winner (ha : 1 < a) (hb : 1 < b) (hn : 0 < n)
    {d : Fin n → ℝ} (hd : ∀ i, 0 < d i ∧ d i < 1)
    {R S x y r c M : ℝ} (hR : 0 < R) (hS : 0 < S) (hr : 0 < r) (hc : 0 < c)
    (hL : Peak (fun u ↦ contrast d a b (u / R) 0) (cleared d R) x M r c)
    (hU : Peak (fun v ↦ contrast (fun i ↦ 1 - d i) b a (v / S) 0)
      (cleared (fun i ↦ 1 - d i) S) y M r c)
    (hRM : 4 * (M + r) ≤ R) (hSM : 4 * (M + r) ≤ S)
    (hsmall : 2 * (4 * |a + b - 1| * (M + r) ^ 2 * ((n : ℝ) / (R * S))) < c * r ^ 2) :
    ∃ z ∈ Metric.ball (x,y) r, Winner d a b R S z := by
  have hbox (z : ℝ × ℝ) (hz : z ∈ Metric.closedBall (x,y) r) :
      |z.1-x| ≤ r ∧ |z.2-y| ≤ r := by
    rwa [Metric.mem_closedBall, Prod.dist_eq, Real.dist_eq, Real.dist_eq,max_le_iff] at hz
  have hfeas : ∀ z ∈ Metric.closedBall (x,y) r, feasible d R S z :=
    fun z hz ↦ ⟨hL.feasible _ (hbox z hz).1,hU.feasible _ (hbox z hz).2⟩
  have hc' := objective_continuous hn d a b R S hfeas
  have H := exists_local hL hU hr hc hsmall (k := -contrast d a b 0 0) (hc:=hc')
  obtain ⟨z,hz,hl,hu,hm⟩ := H (by
    intro t ht
    have hx : |t.1| ≤ M + r := by
      have h := abs_add_le (t.1-x) x
      rw [sub_add_cancel] at h
      linarith [hL.bounded,(hbox t ht).1]
    have hy : |t.2| ≤ M + r := by
      have h := abs_add_le (t.2-y) y
      rw [sub_add_cancel] at h
      linarith [hU.bounded,(hbox t ht).2]
    have B := NSBetaTwoEdgeInteraction.scaled_split_bound d a b a b t.1 t.2 R S
      (M+r) |a+b-1| hR hS ((abs_nonneg _).trans hx) hx hy le_rfl hRM hSM
    unfold objective
    rw [← NSBetaTwoCriticalJoint.contrast_reflect d (zero_lt_one.trans ha)
        (zero_lt_one.trans hb) 0 (t.2/S)]
    convert B using 2
    ring)
  exact ⟨z,hz,⟨hl,hu⟩,global_strict_pair ha hb hn hd hR hS ⟨hl,hu⟩ hm⟩

/-- A joint global maximum, unique among all feasible intervals,
lies in any prescribed scaled neighborhood of the two marginal
oracles with probability tending to one. -/
theorem localization (ha : 1 < a) (ha2 : a < 2) (hb : 1 < b) (hb2 : b < 2)
    (s : IIDSample P (betaMeasure a b)) {ε : ℝ} (hε : 0 < ε) :
    let t := reflect (zero_lt_one.trans ha) (zero_lt_one.trans hb) s
    Tendsto (fun n ↦ P {w | ¬ ∃ z ∈ Metric.ball (anchor s n w,anchor t n w) ε,
      Winner (fun i : Fin n ↦ s.obs i w) a b (rate a b n) (rate b a n) z}) atTop (𝓝 0) := by
  intro t
  have ha0 := zero_lt_one.trans ha
  have hb0 := zero_lt_one.trans hb
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨M,hM,r,hr,c,hc,hL⟩ := single_peak ha ha2 hb0 s _ hη2
  obtain ⟨N,hN,u,hu,d,hd,hU⟩ := single_peak hb hb2 ha0 t _ hη2
  let W := max M N
  let ρ := min ε (min r u)
  let κ := min c d
  have hρ : 0 < ρ := lt_min hε (lt_min hr hu)
  have hκ : 0 < κ := lt_min hc hd
  have hprod : Tendsto (fun n : ℕ ↦ (n:ℝ) / (rate a b n * rate b a n)) atTop (𝓝 0) := by
    have hh := (sqrt_ratio ha0 hb0 ha2).mul (sqrt_ratio hb0 ha0 hb2)
    rw [zero_mul] at hh
    apply hh.congr'
    exact Eventually.of_forall fun n ↦ by
      dsimp only
      rw [div_mul_div_comm,mul_self_sqrt (Nat.cast_nonneg n)]
  have hsmall := (hprod.const_mul (4 * |a+b-1| * (W+ρ)^2)).const_mul 2
  rw [mul_zero,mul_zero] at hsmall
  have hR := (Edge.scale_tendsto (NSBetaEdge.edge ha0 hb0).1).eventually
    (eventually_ge_atTop (4*(W+ρ)))
  have hS := (Edge.scale_tendsto (NSBetaEdge.edge hb0 ha0).1).eventually
    (eventually_ge_atTop (4*(W+ρ)))
  filter_upwards [hL,hU,hR,hS,hsmall.eventually (Iio_mem_nhds
    (show 0 < κ * ρ^2 by positivity)),eventually_gt_atTop (0:ℕ)] with n hl hu' hR hS hs hn
  refine lt_of_le_of_lt (measure_mono_ae ?_) ((measure_union_le _ _).trans_lt
    ((ENNReal.add_lt_add hl hu').trans_le (ENNReal.add_halves _).le))
  filter_upwards [NSBetaEdge.sample_lt_one s, NSBetaEdge.sample_lt_one t] with w hw hw' hbad
  by_contra h
  have href (i : ℕ) : t.obs i w = 1 - s.obs i w := reflect_obs ha0 hb0 s i w
  have hsample (i : Fin n) : 0 < s.obs i w ∧ s.obs i w < 1 :=
    ⟨by linarith [hw' i, href i],hw i⟩
  have H := not_or.mp h
  simp only [Set.mem_ofPred_eq,not_not] at H
  obtain ⟨h₁,h₂⟩ := H
  simp only [href] at h₂
  have h₃ := h₁.mono (le_max_left M N) (show ρ ≤ r from
    (min_le_right _ _).trans (min_le_left _ _)) (min_le_left c d)
  have h₄ := h₂.mono (le_max_right M N) (show ρ ≤ u from
    (min_le_right _ _).trans (min_le_right _ _)) (min_le_right c d)
  obtain ⟨z,hz,hm⟩ := joint_winner ha hb hn hsample (Edge.scale_pos (NSBetaEdge.edge ha0 hb0).1 hn)
    (Edge.scale_pos (NSBetaEdge.edge hb0 ha0).1 hn) hρ hκ h₃ h₄ hR hS hs
  exact hbad ⟨z,Metric.ball_subset_ball (min_le_left ε _) hz,hm⟩

end Asymptotics.NSBetaPairFractional
end
