module
public import Asymptotics.Families.DoubleParetoBoundaryContrast
import all Asymptotics.Families.DoubleParetoBoundaryContrast
import all UnivariateML.Family.DoublePareto
public import UnivariateML.Family.LocScaleDoublePareto

set_option linter.style.header false

public section
open Real Set
namespace Asymptotics.DoubleParetoFaceCompetition
open UnivariateML.DoublePareto
open Asymptotics.DoubleParetoBoundary

/-- Exact comparison with a left face, expressed without logarithms.
The observations are translated so that their minimum is zero. -/
theorem compare_left_face {L R M c : ℝ} (hL : 0 ≤ L) (hR : 0 ≤ R)
    (hM : 0 < M) (hLR : 0 < L+R) (he : R=M-c+L) :
    height 0 M ≤ height L R ↔
    L ≤ M ∧ 2*sqrt M*sqrt L ≤ c := by
  have hP : 0 < sqrt L+sqrt R := by
    rcases lt_or_eq_of_le hL with h | h
    · exact add_pos_of_pos_of_nonneg (sqrt_pos.mpr h) (sqrt_nonneg _)
    · exact add_pos_of_nonneg_of_pos (sqrt_nonneg _) (sqrt_pos.mpr (by linarith))
  have hm : 0 < sqrt M := sqrt_pos.mpr hM
  have hls := sq_sqrt hL
  have hrs := sq_sqrt hR
  have hms := sq_sqrt hM.le
  have hlog : height 0 M ≤ height L R ↔ sqrt L+sqrt R ≤ sqrt M := by
    unfold height radius
    rw [sqrt_zero,zero_add]
    constructor
    · intro h
      by_contra! hc
      have := log_lt_log hm hc
      linarith
    · intro h
      have := log_le_log hP h
      linarith
  rw [hlog]
  constructor
  · intro h
    have h1 : sqrt L ≤ sqrt M := by linarith [sqrt_nonneg R]
    have h2 : sqrt R ≤ sqrt M-sqrt L := by linarith
    have h3 := pow_le_pow_left₀ (sqrt_nonneg R) h2 2
    have h4 := pow_le_pow_left₀ (sqrt_nonneg L) h1 2
    constructor <;> nlinarith
  · rintro ⟨h1,h2⟩
    have hs := sqrt_le_sqrt h1
    have hd : 0 ≤ sqrt M-sqrt L := sub_nonneg.mpr hs
    have hsq : (sqrt R)^2 ≤ (sqrt M-sqrt L)^2 := by nlinarith
    have h := (sq_le_sq₀ (sqrt_nonneg R) hd).mp hsq
    linarith

/-- Competitive finite fits can only occur at knots with sufficiently
small integrated empirical left counts. This bound is exact, not
a limiting approximation. -/
theorem competitive_knot_bound {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hz : Nonconstant x) (hzero : ∃ i, x i=0) (hx : ∀ i, 0≤x i)
    (p : ℝ×ℝ×ℝ) (hp : p∈domain) (hm : IsMaxOn (jointLik x) domain p) :
    4*mean x*edgeSum x ((n:ℝ)*p.1) ≤ ((n:ℝ)*p.1)^2 := by
  obtain ⟨j,hj⟩ := hzero
  obtain ⟨_,hl,hr,hcomp,_⟩ := (joint_maximizers hz p).mp ⟨hp,hm⟩
  have hL := (left_pos_iff x p.1).mpr hl
  have hR := (right_pos_iff x p.1).mpr hr
  have hleft : left x 0=0 := left_zero_of_bound hx
  have hright : right x 0=mean x := by
    unfold right
    simp only [sub_zero,max_eq_left (hx _)]
  have hM : 0<mean x := by
    rw [←hright]
    obtain ⟨i,hi⟩ := hr
    obtain ⟨k,hk⟩ := hl
    exact (right_pos_iff x 0).mpr ⟨i,by linarith [hx k]⟩
  have h := hcomp j
  rw [hj,profile,hleft,hright] at h
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hlocal := local_right_exact hn x ((n:ℝ)*p.1)
  have hc : (n:ℝ)*p.1/n=p.1 := by field_simp
  rw [hc,←local_left_exact hn x ((n:ℝ)*p.1),hc] at hlocal
  have hb := (compare_left_face hL.le hR.le hM (by positivity) hlocal).mp h
  have hpos : 0≤p.1 := by obtain ⟨i,hi⟩ := hl; linarith [hx i]
  have hs := pow_le_pow_left₀ (mul_nonneg (mul_nonneg (by norm_num) (sqrt_nonneg _)) (sqrt_nonneg _)) hb.2 2
  rw [mul_pow,mul_pow,sq_sqrt hM.le,sq_sqrt hL.le] at hs
  have hE := local_left_exact hn x ((n:ℝ)*p.1)
  rw [hc] at hE
  rw [hE] at hs
  calc
    4*mean x*edgeSum x ((n:ℝ)*p.1) ≤ p.1^2*((n:ℝ)^2) := by
      have ht := hs
      field_simp [hn0.ne'] at ht
      nlinarith
    _ = _ := by ring

/-- An exact sufficient certificate for nonattainment, using only the
integrated empirical counts at interior knots. Strictness is essential:
a finite knot tying an escaping face does attain the supremum. -/
theorem no_finite_fit_of_strict_edge_penalty {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hz : Nonconstant x) (hzero : ∃ i, x i=0) (hx : ∀ i, 0≤x i)
    (hpen : ∀ j : Fin n, (∃ i,x i<x j) → (∃ i,x j<x i) →
      ((n:ℝ)*x j)^2 < 4*mean x*edgeSum x ((n:ℝ)*x j)) :
    ¬ ∃ p∈domain, IsMaxOn (jointLik x) domain p := by
  rintro ⟨p,hp,hm⟩
  obtain ⟨⟨j,hj⟩,hl,hr,_,_⟩ := (joint_maximizers hz p).mp ⟨hp,hm⟩
  have h := competitive_knot_bound hn hz hzero hx p hp hm
  rw [←hj] at h hl hr
  exact (hpen j hl hr).not_ge h

/-- With the surviving rate held, any finite parameter competitive
against the Pareto face satisfies the same integrated-count bound
with the mean replaced by the reciprocal held rate. -/
theorem held_right_competitive_bound {L R M c a b : ℝ} (hL : 0≤L)
    (ha : 0<a) (hb : 0<b) (he : R=M-c+L)
    (hcomp : log b-b*M≤objective L R a b) :
    4*L≤b*c^2 := by
  have hab : 0<a+b := add_pos ha hb
  have hx : 0<a/(a+b) := div_pos ha hab
  have hlog := log_le_sub_one_of_pos hx
  rw [log_div ha.ne' hab.ne'] at hlog
  have hl : log b-log (a*b/(a+b)) ≥ b/(a+b) := by
    rw [log_div (mul_ne_zero ha.ne' hb.ne') hab.ne',log_mul ha.ne' hb.ne']
    have hh : a/(a+b)-1 = -b/(a+b) := by field_simp; ring
    rw [hh,neg_div] at hlog
    linarith
  unfold objective at hcomp
  have hC : (a+b)*L+b/(a+b)≤b*c := by nlinarith
  have hU : 0≤(a+b)*L := mul_nonneg hab.le hL
  have hV : 0≤b/(a+b) := (div_pos hb hab).le
  have hsq := pow_le_pow_left₀ (add_nonneg hU hV) hC 2
  have hprod : (a+b)*L*(b/(a+b))=b*L := by field_simp
  have hAM : 4*b*L ≤ ((a+b)*L+b/(a+b))^2 := by
    nlinarith [sq_nonneg ((a+b)*L-b/(a+b))]
  have h := hAM.trans hsq
  apply (le_of_mul_le_mul_left _ hb)
  nlinarith

/-- No winning finite kink can be arbitrarily close to the winning
edge benchmark: the first observation alone forces a nonzero
separation on the n scale. -/
theorem finite_fit_minimum_separation {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hz : Nonconstant x) (hzero : ∃ i,x i=0) (hx : ∀ i,0≤x i)
    (p : ℝ×ℝ×ℝ) (hp : p∈domain) (hm : IsMaxOn (jointLik x) domain p) :
    4*mean x ≤ (n:ℝ)*p.1 := by
  obtain ⟨j,hj⟩ := hzero
  obtain ⟨_,hl,_,_,_⟩ := (joint_maximizers hz p).mp ⟨hp,hm⟩
  obtain ⟨i,hi⟩ := hl
  have hc : 0<p.1 := lt_of_le_of_lt (hx i) hi
  have hv : 0<(n:ℝ)*p.1 := mul_pos (Nat.cast_pos.mpr hn) hc
  have hE : (n:ℝ)*p.1≤edgeSum x ((n:ℝ)*p.1) := by
    unfold edgeSum
    have hh := Finset.single_le_sum (f:=fun i : Fin n ↦ max ((n:ℝ)*p.1-(n:ℝ)*x i) 0)
      (fun k _ ↦ le_max_right _ _) (Finset.mem_univ j)
    rw [hj,mul_zero,sub_zero,max_eq_left hv.le] at hh
    exact hh
  have hM : 0≤mean x := mean_nonneg hx
  have h := competitive_knot_bound hn hz ⟨j,hj⟩ hx p hp hm
  have hh := (mul_le_mul_of_nonneg_left hE (show 0≤4*mean x by positivity)).trans h
  apply (le_of_mul_le_mul_right _ hv)
  nlinarith

/-- The comparison confines a finite winning threshold to a compact
interval even before invoking a stochastic law of large numbers. -/
theorem finite_fit_upper_location {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hz : Nonconstant x) (hzero : ∃ i,x i=0) (hx : ∀ i,0≤x i)
    (p : ℝ×ℝ×ℝ) (hp : p∈domain) (hm : IsMaxOn (jointLik x) domain p) :
    p.1≤2*mean x := by
  obtain ⟨j,hj⟩ := hzero
  obtain ⟨_,hl,hr,hcomp,_⟩ := (joint_maximizers hz p).mp ⟨hp,hm⟩
  have hL := (left_pos_iff x p.1).mpr hl
  have hR := (right_pos_iff x p.1).mpr hr
  have hleft : left x 0=0 := left_zero_of_bound hx
  have hright : right x 0=mean x := by
    unfold right
    simp only [sub_zero,max_eq_left (hx _)]
  have hM : 0<mean x := by
    rw [←hright]
    obtain ⟨i,hi⟩ := hr
    obtain ⟨k,hk⟩ := hl
    exact (right_pos_iff x 0).mpr ⟨i,by linarith [hx k]⟩
  have h := hcomp j
  rw [hj,profile,hleft,hright] at h
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hlocal := local_right_exact hn x ((n:ℝ)*p.1)
  have hc : (n:ℝ)*p.1/n=p.1 := by field_simp
  rw [hc,←local_left_exact hn x ((n:ℝ)*p.1),hc] at hlocal
  have hb := (compare_left_face hL.le hR.le hM (by positivity) hlocal).mp h
  linarith [hb.1]

/-- The exponential population profile is strictly separated from the
truth face at every positive log threshold. This is the exact
deterministic population comparison needed for global localization. -/
theorem exponential_population_gap {M c : ℝ} (hM : 0<M) (hc : 0<c) :
    height (c-M+M*exp (-c/M)) (M*exp (-c/M)) < height 0 M := by
  let L := c-M+M*exp (-c/M)
  let R := M*exp (-c/M)
  have hR : 0<R := by dsimp [R]; positivity
  have hL : 0≤L := by
    have h := add_one_le_exp (-c/M)
    have hh := mul_le_mul_of_nonneg_left h hM.le
    dsimp [L]
    field_simp [hM.ne'] at hh
    rw [show -(c/M)=-c/M by ring] at hh
    nlinarith
  by_contra! h
  have hcB := (compare_left_face hL hR.le hM (by positivity) (show R=M-c+L by dsimp [L,R];ring)).mp h
  have hc2 : c≤2*M := by dsimp [L,R] at hcB; linarith
  have hZ : 0≤1-c/(2*M) := by apply sub_nonneg.mpr; exact (div_le_one (by positivity)).mpr hc2
  have hexp : 1-c/(2*M)<exp (-c/(2*M)) := by
    have h := add_one_lt_exp (div_ne_zero (neg_ne_zero.mpr hc.ne') (by positivity : 2*M≠0))
    calc
      _ = -c/(2*M)+1 := by ring
      _ < _ := h
  have hsq := pow_lt_pow_left₀ hexp hZ (by decide : (2:ℕ)≠0)
  rw [←exp_nat_mul] at hsq
  have he : (2:ℝ)*(-c/(2*M))= -c/M := by ring
  norm_num at hsq
  rw [he] at hsq
  have hmul := mul_lt_mul_of_pos_left hsq hM
  have hLgt : c^2<4*M*L := by
    dsimp [L]
    field_simp [hM.ne'] at hmul
    rw [show -(c/M)=-c/M by ring] at hmul
    nlinarith
  have hs := pow_le_pow_left₀ (by positivity : 0≤2*sqrt M*sqrt L) hcB.2 2
  rw [mul_pow,mul_pow,sq_sqrt hM.le,sq_sqrt hL] at hs
  nlinarith

/-- The held-rate version uses the actual finite global maximizer
characterization from the existence module, not a selected local
root. The leaking-rate coordinate is required to be finite. -/
theorem held_right_fit_bound {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hzero : ∃ i,x i=0) (hx : ∀ i,0≤x i)
    {a b c : ℝ} (ha : 0<a) (hb : 0<b)
    (hm : ∀ d r,0<r → logLik x d r b≤logLik x c a b) :
    4*edgeSum x ((n:ℝ)*c)≤b*((n:ℝ)*c)^2 := by
  obtain ⟨j,hj⟩ := hzero
  have hmin : ∀ i,x j≤x i := fun i ↦ by rw [hj]; exact hx i
  have h := (UnivariateML.LocScaleDoublePareto.held_right_maximizers hn hb hmin c a).mp ⟨ha,hm⟩
  have hright : right x 0=mean x := by
    unfold right
    simp only [sub_zero,max_eq_left (hx _)]
  have hc := h.2.1
  rw [hj,hright,logLik] at hc
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hlocal := local_right_exact hn x ((n:ℝ)*c)
  have hcancel : (n:ℝ)*c/n=c := by field_simp
  rw [hcancel,←local_left_exact hn x ((n:ℝ)*c),hcancel] at hlocal
  have hbound := held_right_competitive_bound (left_nonneg x c) ha hb hlocal hc
  have hE := local_left_exact hn x ((n:ℝ)*c)
  rw [hcancel] at hE
  rw [hE] at hbound
  field_simp [hn0.ne'] at hbound
  nlinarith

#print axioms compare_left_face
#print axioms competitive_knot_bound
#print axioms no_finite_fit_of_strict_edge_penalty
#print axioms held_right_competitive_bound
#print axioms finite_fit_minimum_separation
#print axioms finite_fit_upper_location
#print axioms exponential_population_gap
#print axioms held_right_fit_bound

end Asymptotics.DoubleParetoFaceCompetition
end
