module

public import Asymptotics.Families.FKMLMixedLowerLoss
public import Asymptotics.Families.FKMLMultiPath
public import Asymptotics.Families.FKMLMultiSum
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The mixed lower-bound decision on a reference window

Compare the actual fit and a fixed-endpoint step with one common
feasible trial at the location reference. The endpoint penalty
localizes the actual fit before the step, even with held location.

## Deviations
The slow shape is free at minus one. A reference fit with a bounded
scaled shift and a positive fraction of every true gap is required.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

open FKMLCritical (projectClosed scaled_distance_closed scaled_trial_closed held_cost_closed)

variable {d : Bool}

def Decision (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (f : Free)
    (ε : ℝ) (Z : V) (y : ℝ) :=
  let Y := projectClosed ht hr f Z
  (y = -1 → Y 2 ≤ ε) ∧ (y ≠ -1 → -ε ≤ ⟪Z - J t r Y,dir⟫)

def Clear (q : Chart) (p : ℕ → ℝ) (n : ℕ) (R b : ℝ) :=
  ∀ i < n, (1+(R+1))⁻¹ * gap q.2.1 q.2.2 (p i) ≤ gap q.2.1 q.2.2 (p i) + b

set_option maxHeartbeats 2800000 in
-- The two likelihood comparisons share the scaled trial, charge and hold estimates.
theorem path (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (he : (orient d q).2.2 = -1)
    (hf : f.slow = true) (hfit : MultiFit s hq d f Q) (hR : 0 < R) (hε : 0 < ε) :
    ∃ η > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ,
      let z := orient d q
      let p := fun i ↦ (fromSide s d).obs i w
      let Z := central s d q n w
      |(n : ℝ)^z.2.1*b| ≤ R → √(n : ℝ) * |b| ≤ η → ‖Z‖ ≤ R → ‖projectClosed ht hr f Z‖ ≤ R →
      Clear z p n R b → (f.active = false → b = 0) →
      (f.active = true → ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap z.2.1 z.2.2 (u i) = gap z.2.1 z.2.2 (p i) + b) ∧
        ∑ i ∈ Finset.range n, pivotRef false z.2.1 z.2.2 (u i) = 0) →
      Decision ht hr f ε Z (orient d (Q n w)).2.2 := by
  let z := orient d q
  let S := fromSide s d
  have hz := orient_domain d hq
  have ht₀ : 0 < z.2.1 := by linarith [ht.1]
  have hR' : 0 < R+1 := by positivity
  have hR₂ : 1 ≤ R+2 := by linarith
  obtain ⟨B,hB,hstep⟩ := loss S hz ht he hf hR₂
  let H := matrixInformation (moments_closed ht hr).posDef
  obtain ⟨δ,hδ,a,ha,haε,htest⟩ := test H hB hR hε
  have hbound : MultiBound false S z :=
    multi_bound_closed false S hz ht hr (.inl rfl)
      (fun j hj ↦ multi_left false hz ht hr j hj (multi_path false hz ht hr j hj))
  obtain ⟨c,hc,hcmp⟩ := hbound (R+1) hR'
  obtain ⟨e,he',A,hA,hcost⟩ := held_cost_closed ht hr f hc hR ha.1
  let l := min e a
  have hl : l ∈ Ioc (0 : ℝ) 1 := ⟨lt_min he'.1 ha.1,(min_le_right _ _).trans ha.2⟩
  have hle : l ≤ e := min_le_left _ _
  have hla : l ≤ a := min_le_right _ _
  have hl₀ := hl.1
  obtain ⟨D,hD,K,hK,hupper⟩ := hcmp l hl₀
  obtain ⟨ρ,hρ,hpen⟩ := penalty S ht hr (by positivity : 0 < A+1)
  let τ := min (1/4) (min D ρ)
  have hτ : 0 < τ := by unfold τ; positivity
  let η := min (l/4) (√(l/K))
  have hη : 0 < η := by unfold η; positivity
  refine ⟨η,hη,?_⟩
  have hlm : Tendsto (fun n : ℕ ↦ (R+2)/√(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hN := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have htop : 0 < (1-z.2.1)/2 := half_pos (sub_pos.mpr ht.2)
  filter_upwards [multi_coordinates_in false s d f hq ht₀ hfit,hfit,hupper,hpen,hstep,
    trial_at false s d f hq ht hr (by simp) hfit (R+1),sample_interior s,sample_interior S]
    with w hconv hw hcw hsw hstep' htw hp hp'
  filter_upwards [hw,hcw,hsw,hstep',htw,hconv.2.1.eventually (ge_mem_nhds hτ),
    hconv.2.2.eventually (ge_mem_nhds hτ),hlm.eventually_lt_const (lt_min hτ htop),
    scaled_trial_closed (f:=f) hz ht hr hR hl,hN.eventually (eventually_ge_atTop (16/l)),
    eventually_gt_atTop 0]
    with n hF hn hs hmove' htrial hm' hx' hsmall htr hN' hn₀ b _ _ _ hb hbn hZ hY hclear hzero href
  let v := orient d (Q n w)
  let m := shift z v
  let x := multiCoord false z v
  let N := √(n : ℝ)
  let Z := central s d q n w
  let Y := projectClosed ht hr f Z
  let p := fun i ↦ S.obs i w
  have hnp : 0 < N := sqrt_pos.mpr (Nat.cast_pos.mpr hn₀)
  have hbR := hb.trans (show R ≤ R+1 by linarith)
  have hbn' : N*|b| ≤ l/4 := hbn.trans (min_le_left _ _)
  have hbk : K*n*b^2 ≤ l := by
    have hb' := pow_le_pow_left₀ (by positivity : 0 ≤ N*|b|)
      (hbn.trans (min_le_right _ _)) 2
    rw [mul_pow,sq_abs,show N^2 = (n : ℝ) from sq_sqrt (by positivity),sq_sqrt (by positivity),
      le_div_iff₀ hK] at hb'
    linarith only [hb']
  have hb' : |b| ≤ (R+2)/N := (le_div_iff₀ hnp).mpr (by rw [mul_comm];linarith [hl.2])
  have hbτ := hb'.trans (lt_min_iff.mp hsmall).1.le
  have hbtop := hb'.trans (lt_min_iff.mp hsmall).2.le
  have hyτ := (div_le_div_of_nonneg_right (show R+1 ≤ R+2 by linarith) hnp.le).trans
    (lt_min_iff.mp hsmall).1.le
  simp only [τ,le_min_iff] at hm' hx' hbτ hyτ
  have hopt : Y ∈ cone z.2.1 z.2.2 f :=
    (argmax_spec (cone_closed z.2.1 z.2.2 f) (cone_zero z.2.1 z.2.2 f) H Z).1
  obtain ⟨y,hyD,hTY,hT,hy'⟩ := htr Y b hopt hY hbτ.1 (by linarith only [hbtop]) hbn' hzero
  have hv : v ∈ domain ∩ multiHolds f z := ⟨orient_domain d hF.1.1,hF.1.2⟩
  obtain ⟨U,hU,hX⟩ := scaled_distance_closed hz ht hnp
    (by rw [mul_comm];exact (div_le_iff₀ hl₀).mp hN') hbn' hv hx'.1 hm'.1
  have hdata : MultiData false z p n m b x y := by
    refine htrial b hbR ?_ y hy' (by simp) hyD
    cases hact : f.active with
    | true =>
      obtain ⟨u,hu,hsum⟩ := href hact
      exact ⟨u,hu,by rw [hsum,mul_zero]⟩
    | false =>
      have h₁ : f.loc = false := by by_contra! h; simp [Free.active,h] at hact
      have h₂ : f.scale = false := by by_contra! h; simp [Free.active,h] at hact
      have h₃ : f.fast = false := by by_contra! h; simp [Free.active,h] at hact
      obtain ⟨hloc,hscale,hfast,_⟩ := multiHolds_iff.mp hv.2
      have hm₀ : m = 0 := by simp [m,shift,lower,hloc h₁,hscale h₂,hfast h₃]
      exact ⟨p,fun i _ ↦ ⟨hp' i,by simp [p,pivotGap,hzero hact,S]⟩,
        by unfold m v z at hm₀; simp [hm₀,pivotFactor,hzero hact]⟩
  obtain ⟨_,_,hdx,hdy,hd,hg,⟨u,hu,hsum⟩,hmax⟩ := hdata
  let W := ∑ i ∈ Finset.range n, charge z.2.1 z.2.2 (p i) m b
  have hW : (A+1)*(N*(m-b))^2 ≤ W := by
    rw [mul_pow,show N^2 = (n : ℝ) from sq_sqrt (by positivity),← mul_assoc]
    exact hs m b hm'.2.2 hbτ.2.2
  let F := criterion (J z.2.1 z.2.2) Z
  have hcmp' (v' : V) (hv' : ‖v'‖ ≤ D) (hvD : multiChart false z m v' ∈ domain)
      (hvP : ∀ i < n, 0 < density (physical z (p i)) (multiChart false z m v')) :
      total z p n m v' - total z p n m x + c*W ≤ F (N • y) - F (N • v') +
        l*(‖N • v'‖^2 + ‖N • y‖^2) + l := by
    have hineq := hn m b v' y hm'.2.1 hbτ.2.1 hv' (hy'.trans hyτ.2.1)
      hbR hT hclear (by simp) (by simp) hvD hdy hvP hg u hu hsum
    have hsc (v : V) : ‖N • v‖^2 = (n : ℝ)*‖v‖^2 := by
      rw [norm_smul,Real.norm_of_nonneg hnp.le,mul_pow,
        show N^2 = (n : ℝ) from sq_sqrt (by positivity)]
    rw [hsc,hsc,← mul_add]
    exact (add_le_add (sub_le_sub_left (show total z p n b y ≤ total z p n m x from hmax) _)
      le_rfl).trans (hineq.trans (add_le_add le_rfl hbk))
  have hcmp₀ := hcmp' x hx'.2.1 hdx hd
  rw [sub_self,zero_add] at hcmp₀
  obtain ⟨hnear,hsmall'⟩ := hcost Z (N • x) U (N • y) W (N*(m-b)) hZ hY hU
    (hTY.trans hle) (hX.trans (add_le_add le_rfl (mul_le_mul_of_nonneg_right hle (by positivity))))
    ((mul_le_mul_of_nonneg_right (le_add_of_nonneg_right zero_le_one) (sq_nonneg _)).trans hW)
    (hcmp₀.trans (add_le_add (add_le_add le_rfl
      (mul_le_mul_of_nonneg_right hle (by positivity))) hle))
  have hN₀ : ‖N • x‖ ≤ R+1 := by
    change ‖N • x - Y‖ < a at hnear
    change ‖Y‖ ≤ R at hY
    linarith only [norm_sub_norm_le (N • x) Y,hnear,hY,ha.2]
  have hdW : (N*(m-b))^2 ≤ W :=
    (le_mul_of_one_le_left (sq_nonneg _) (by linarith : 1 ≤ A+1)).trans hW
  have hmN : |N*m| ≤ R+2 := by
    have hd' : |N*(m-b)| ≤ 1 := by
      rw [abs_le]
      constructor <;> nlinarith only [hdW,hsmall',ha.1,ha.2,sq_nonneg (N*(m-b)+1),
        sq_nonneg (N*(m-b)-1)]
    have hbN : |N*b| ≤ 1 := by rw [abs_mul,abs_of_pos hnp];linarith [hl.2]
    rw [mul_sub,abs_le] at hd'
    rw [abs_le] at hbN ⊢
    constructor <;> linarith
  have ha₀ : 0 < v.2.1 := by
    have hh := (PiLp.norm_apply_le x 1).trans hx'.1
    change |v.2.1-z.2.1| ≤ 1/4 at hh
    linarith only [(abs_le.mp hh).1,ht.1]
  have hmove : multiChart false z m x = v :=
    multiChart_inverse false hz.1 ht₀ hv.1.1 ha₀
      (by linarith only [(abs_le.mp hm'.1).1]) (by simp)
  have hreal : RealMax z p f n (multiChart false z m x) := by
    rw [hmove] at hd ⊢
    exact real_max s d hq hp hF.1 hF.2 hd
  constructor
  · intro hb'
    have hnb : (N • x) 2 = 0 := by
      have heq : v.2.2 = -1 := hb'
      have hze : z.2.2 = -1 := he
      simp [x,multiCoord,heq,hze]
    have hc' : |(N • x-Y) 2| ≤ ε := (PiLp.norm_apply_le _ _).trans (hnear.le.trans haε)
    rw [PiLp.sub_apply,hnb,zero_sub,abs_neg] at hc'
    exact (le_abs_self _).trans hc'
  intro hnb
  obtain ⟨hvD,hvP,hloss⟩ := hmove' m x δ hδ hmN (hN₀.trans (by linarith))
    hreal (by rw [hmove];exact hnb) hg
  let v' := x + (δ/N) • dir
  have hv₀ : N • v' = N • x + δ • dir := by
    unfold v'
    rw [smul_add,smul_smul,mul_div_cancel₀ _ hnp.ne']
  have hv' : ‖v'‖ ≤ D := by
    apply le_trans _ (show (R+2)/N ≤ D from ((lt_min_iff.mp hsmall).1.le.trans
      ((min_le_right _ _).trans (min_le_left _ _))))
    rw [le_div_iff₀ hnp,mul_comm,← Real.norm_of_nonneg hnp.le,← norm_smul,hv₀]
    apply (norm_add_le _ _).trans
    rw [show ‖δ • dir‖ = δ by rw [norm_smul,dir_norm,mul_one,Real.norm_of_nonneg hδ.1.le]]
    linarith only [hN₀,hδ.2]
  have htst := hcmp' v' hv' hvD hvP
  rw [hv₀] at htst
  apply htest Z (N • x) Y (N • y) hZ hY hnear.le (hTY.trans hla)
  change total z p n m x ≤ total z p n m v' + B*δ^2 at hloss
  change F (N • x + δ • dir) ≤ F (N • y) + B*δ^2 + _ + _
  linarith only [hloss,htst,mul_nonneg hc.le ((sq_nonneg _).trans hdW),hla,
    mul_le_mul_of_nonneg_right hla
      (show 0 ≤ ‖N • x + δ • dir‖^2 + ‖N • y‖^2 by positivity)]

end Asymptotics.FKMLMixed.Lower
