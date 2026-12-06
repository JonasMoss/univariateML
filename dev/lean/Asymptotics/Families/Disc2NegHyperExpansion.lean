module

public import Asymptotics.Families.RateupHyperFaceScore
public import Asymptotics.Families.Disc2BBinomPoissonExpansion
import all UnivariateML.Family.NegHypergeometric
import all Asymptotics.Families.RateupHyperFaceScore
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.Disc2NegHyperExpansion
open RateupHyperFaceScore (falling falling_nat log_scaled_falling)

noncomputable def logCell (r y : ℕ) (p s : ℝ) :=
  log ((r+y-1).choose (r-1):ℝ) +
    (∑ j∈Finset.range r,log (p-j*s)) +
    (∑ j∈Finset.range y,log (1-p-j*s)) -
    (∑ j∈Finset.range (r+y),log (1-j*s))

/-- Exact normalized stopped-urn log likelihood in the inverse-total
chart. Unlike an adjacent ratio expansion this includes the zero cell. -/
theorem actual {r y m n : ℕ} (hr : r≤m) (hy : y≤n) (hN : 0<m+n) :
    logCell r y ((m:ℝ)/(m+n)) ((m:ℝ)+n)⁻¹ =
      log (UnivariateML.NegHypergeometric.mass r m n y) := by
  have hN' : 0<((m:ℝ)+n) := by exact_mod_cast hN
  have hpos (a k : ℕ) (hk : k≤a) : 0<falling (a:ℝ) k := by
    unfold falling
    exact Finset.prod_pos fun i hi ↦ sub_pos.mpr (by exact_mod_cast ((Finset.mem_range.mp hi).trans_le hk))
  have hc : 0<((r+y-1).choose (r-1):ℝ) := by
    exact_mod_cast Nat.choose_pos (by omega : r-1≤r+y-1)
  unfold logCell UnivariateML.NegHypergeometric.mass UnivariateML.NegHypergeometric.reducedMass
  have he₁ (i : ℕ) : (m:ℝ)/(m+n)-i*((m:ℝ)+n)⁻¹=((m:ℝ)-i)/((m:ℝ)+n) := by ring
  have he₂ (i : ℕ) : 1-(m:ℝ)/(m+n)-i*((m:ℝ)+n)⁻¹=((n:ℝ)-i)/((m:ℝ)+n) := by field_simp <;> ring
  have he₃ (i : ℕ) : 1-i*((m:ℝ)+n)⁻¹=(((m:ℝ)+n)-i)/((m:ℝ)+n) := by field_simp <;> ring
  simp_rw [he₁,he₂,he₃,← Nat.cast_add m n]
  rw [log_scaled_falling hr (by exact_mod_cast hN),
    log_scaled_falling hy (by exact_mod_cast hN),
    log_scaled_falling (Nat.add_le_add hr hy) (by exact_mod_cast hN)]
  rw [← falling_nat,← falling_nat,← falling_nat]
  rw [log_mul hc.ne' (div_ne_zero (mul_ne_zero (hpos m r hr).ne' (hpos n y hy).ne')
    (hpos (m+n) (r+y) (Nat.add_le_add hr hy)).ne'),
    log_div (mul_ne_zero (hpos m r hr).ne' (hpos n y hy).ne')
      (hpos (m+n) (r+y) (Nat.add_le_add hr hy)).ne',
    log_mul (hpos m r hr).ne' (hpos n y hy).ne',Nat.cast_add]
  push_cast <;> ring

theorem face (r y : ℕ) (p : ℝ) :
    logCell r y p 0=log ((r+y-1).choose (r-1):ℝ)+(r:ℝ)*log p+(y:ℝ)*log (1-p) := by
  simp [logCell]

noncomputable def L (k : ℕ) (b : ℝ) (s : ℝ) :=
  ∑ j∈Finset.range k, log (b-j*s)

noncomputable def linear (k : ℕ) (b : ℝ) := ∑ j∈Finset.range k, -(j:ℝ)/b
noncomputable def quadratic (k : ℕ) (b : ℝ) := ∑ j∈Finset.range k, -((j:ℝ)/b)^2/2

/-- One stopped-cell factor has a cubic remainder with a polynomial
count envelope. This bound works on a moving count collar. -/
theorem factorTaylor (k : ℕ) {b s : ℝ} (hb : 0<b)
    (h : (k:ℝ)*|s|/b≤1/2) :
    |L k b s-(k:ℝ)*log b-s*linear k b-s^2*quadratic k b|≤
      2*(k:ℝ)^4*(|s|/b)^3 := by
  have hterm (j : ℕ) (hj : j∈Finset.range k) :
      |log (b-j*s)-log b-s*(-(j:ℝ)/b)-s^2*(-((j:ℝ)/b)^2/2)|
        ≤2*((k:ℝ)*|s|/b)^3 := by
    let x := -(j:ℝ)*s/b
    have hx0 : |x|≤(k:ℝ)*|s|/b := by
      dsimp [x]
      rw [abs_div,abs_mul,abs_neg,abs_of_nonneg (Nat.cast_nonneg _),abs_of_pos hb]
      exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right
        (by exact_mod_cast (Finset.mem_range.mp hj).le) (abs_nonneg _)) hb.le
    have hx : |x|≤1/2 := hx0.trans h
    have H := Disc2BBinomPoissonExpansion.log_remainder hx
    have hpos : 0<1+x := by linarith [(abs_le.mp hx).1]
    have he : b-j*s=b*(1+x) := by dsimp [x]; field_simp; ring
    rw [he,log_mul hb.ne' hpos.ne']
    have he' : log b+log (1+x)-log b-s*(-(j:ℝ)/b)-s^2*(-((j:ℝ)/b)^2/2)
      = log (1+x)-x+x^2/2 := by dsimp [x]; ring
    rw [he']
    exact H.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hx0 3) (by norm_num))
  have he : L k b s-(k:ℝ)*log b-s*linear k b-s^2*quadratic k b =
      ∑ j∈Finset.range k, (log (b-j*s)-log b-s*(-(j:ℝ)/b)-s^2*(-((j:ℝ)/b)^2/2)) := by
    simp [L,linear,quadratic,Finset.sum_sub_distrib,Finset.mul_sum]
  rw [he]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  calc
    _ ≤ ∑ j∈Finset.range k,2*((k:ℝ)*|s|/b)^3 := Finset.sum_le_sum hterm
    _ = _ := by simp; ring

noncomputable def scoreT (r y : ℕ) (p : ℝ) := linear r p+linear y (1-p)-linear (r+y) 1
noncomputable def quadT (r y : ℕ) (p : ℝ) := quadratic r p+quadratic y (1-p)-quadratic (r+y) 1

/-- Full normalized log-cell inverse-population expansion, including
its zero-cell drift, with an explicit fourth-degree count envelope. -/
theorem inverseTaylor (r y : ℕ) {p s : ℝ} (hp : 0<p) (hq : p<1)
    (hr : (r:ℝ)*|s|/p≤1/2) (hy : (y:ℝ)*|s|/(1-p)≤1/2)
    (hN : ((r+y:ℕ):ℝ)*|s|≤1/2) :
    |logCell r y p s-logCell r y p 0-s*scoreT r y p-s^2*quadT r y p|≤
      2*(r:ℝ)^4*(|s|/p)^3+2*(y:ℝ)^4*(|s|/(1-p))^3+
      2*((r+y:ℕ):ℝ)^4*|s|^3 := by
  have h₁ := factorTaylor r hp hr
  have h₂ := factorTaylor y (sub_pos.mpr hq) hy
  have h₃ := factorTaylor (r+y) (show (0:ℝ)<1 by norm_num) (by simpa using hN)
  simp only [log_one,mul_zero,sub_zero,div_one] at h₃
  have he : logCell r y p s-logCell r y p 0-s*scoreT r y p-s^2*quadT r y p =
    ((L r p s-r*log p-s*linear r p-s^2*quadratic r p)+
      (L y (1-p) s-y*log (1-p)-s*linear y (1-p)-s^2*quadratic y (1-p)))-
      (L (r+y) 1 s-s*linear (r+y) 1-s^2*quadratic (r+y) 1) := by
    rw [face]
    unfold logCell scoreT quadT L
    ring
  rw [he]
  exact (abs_sub _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add h₁ h₂)) h₃)


open RateupHyperFaceScore (scoreP scoreT cellQuad cellLinear_eq_sum cellQuad_eq_sum log_sum_remainder)

/-- The chart contrast is exactly the binomial product contrast with
the random stopping length r+y. The two combinatorial factors cancel. -/
theorem contrast_eq (r y : ℕ) (p s q : ℝ) :
    logCell r y p s-logCell r y q 0 =
    RateupHyperFaceScore.logCell (r+y) r (p,s)-
      RateupHyperFaceScore.logCell (r+y) r (q,0) := by
  unfold logCell RateupHyperFaceScore.logCell
  rw [show r+y-r=y by omega]
  ring

/-- Joint local Taylor bound with explicit count-dependent envelope.
This is the finite-design expansion from TASK-680 used at a random
stopping length, not a new independent likelihood model. -/
theorem jointTaylor (r y : ℕ) {p : ℝ} (hp : 0<p) (hq : p<1) (h : ℝ×ℝ)
    (hh : ((r+y+1:ℕ):ℝ)/min p (1-p)*‖h‖≤1/2) :
    |logCell r y (p+h.1) h.2-logCell r y p 0-
       (RateupHyperFaceScore.scoreP (r+y) p r*h.1+RateupHyperFaceScore.scoreT (r+y) p r*h.2)+
       cellQuad (r+y) p r h/2|≤
      6*((r+y:ℕ):ℝ)*((((r+y+1:ℕ):ℝ)/min p (1-p))*‖h‖)^3 := by
  let m := r+y
  let A : ℝ := ((m+1:ℕ):ℝ)/min p (1-p)
  have hmin : 0<min p (1-p) := lt_min hp (sub_pos.mpr hq)
  have hA : 0<A := div_pos (by positivity) hmin
  have hu : |h.1|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _
  have hv : |h.2|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _
  have hb (i : ℕ) (hi : i≤m) (d : ℝ) (hd : |d|≤((m+1:ℕ):ℝ)*‖h‖)
      (a : ℝ) (ha : min p (1-p)≤a) : |d/a|≤A*‖h‖ := by
    have ha' := hmin.trans_le ha
    rw [abs_div,abs_of_pos ha',show A*‖h‖=((m+1:ℕ):ℝ)*‖h‖/min p (1-p) by unfold A; ring]
    exact (div_le_div_of_nonneg_right hd ha'.le).trans
      (div_le_div_of_nonneg_left (by positivity) hmin ha)
  have hmul (i : ℕ) (hi : i≤m) : |(i:ℝ)*h.2|≤(m:ℝ)*‖h‖ := by
    rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg _)]
    exact mul_le_mul (by exact_mod_cast hi) hv (abs_nonneg _) (Nat.cast_nonneg _)
  have h1 := log_sum_remainder r hp hh (fun i ↦ h.1-(i:ℝ)*h.2) (fun i hi ↦
    hb i (by unfold m; omega) _ ((abs_sub _ _).trans (by push_cast; linarith [hmul i (by unfold m; omega)])) p (min_le_left _ _))
  have h2 := log_sum_remainder y (sub_pos.mpr hq) hh (fun i ↦ -h.1-(i:ℝ)*h.2) (fun i hi ↦
    hb i (by unfold m; omega) _ ((abs_sub _ _).trans (by rw [abs_neg]; push_cast; linarith [hmul i (by unfold m; omega)])) (1-p) (min_le_right _ _))
  have h3 := log_sum_remainder m (by norm_num : 0<(1:ℝ)) hh (fun i ↦ -(i:ℝ)*h.2) (fun i hi ↦
    hb i (by omega) _ (by rw [neg_mul,abs_neg]; push_cast; linarith [hmul i (by omega),norm_nonneg h]) 1 ((min_le_left _ _).trans hq.le))
  simp only [div_one] at h3
  have hx : r≤m := by unfold m; omega
  rw [contrast_eq,cellLinear_eq_sum hx hp hq,cellQuad_eq_sum hx hp hq]
  change _≤6*(m:ℝ)*(A*‖h‖)^3
  have he : m-r=y := by unfold m; omega
  rw [he]
  unfold RateupHyperFaceScore.logCell
  simp only [mul_zero,sub_zero,he]
  have he' (i : ℕ) : 1-(p+h.1)-(i:ℝ)*h.2=1-p+(-h.1-(i:ℝ)*h.2) := by ring
  simp_rw [he',show ∀ i : ℕ,p+h.1-(i:ℝ)*h.2=p+(h.1-(i:ℝ)*h.2) by intro i; ring,
    show ∀ i : ℕ,1-(i:ℝ)*h.2=1+(-(i:ℝ)*h.2) by intro i; ring]
  simp only [log_one,Finset.sum_const,Finset.card_range,nsmul_eq_mul,div_one,mul_zero,sub_zero] at *
  have H := abs_le.mp h1
  have H' := abs_le.mp h2
  have H'' := abs_le.mp h3
  have hm : (r:ℝ)+y=m := by unfold m; simp
  have hnn : 0≤(m:ℝ)*(A*‖h‖)^3 := by positivity
  simp only [Nat.add_sub_cancel_left] at *
  dsimp [A,m] at *
  push_cast at *
  apply abs_le.mpr
  constructor <;> nlinarith [mul_nonneg (show 0≤(A*‖h‖)^3 by positivity) (Nat.cast_nonneg (α:=ℝ) m),
    congrArg (fun z : ℝ ↦ z*(A*‖h‖)^3) hm]

noncomputable def rem (x : ℝ) := log (1+x)-x+x^2/2

theorem rem_bound {x : ℝ} (hx : |x|≤1/2) : |rem x|≤2*|x|^3 :=
  Disc2BBinomPoissonExpansion.log_remainder hx

theorem rem_neg_deriv {x : ℝ} (hx : x<1) :
    HasDerivAt (fun x : ℝ ↦ rem (-x)) (-x^2/(1-x)) x := by
  have h : 0<1-x := sub_pos.mpr hx
  have H := (((hasDerivAt_id x).neg.const_add 1).log (by linarith : 1+ -x≠0)).sub
    ((hasDerivAt_id x).neg) |>.add (((hasDerivAt_id x).neg.pow 2).div_const 2)
  unfold rem
  convert H using 1
  · funext z; rfl
  · simp only [id_eq,Pi.neg_apply,neg_neg,Nat.cast_ofNat,show 2-1=1 by norm_num,pow_one]
    rw [show 1+ -x=1-x by ring]
    field_simp [h.ne']
    ring

theorem rem_neg_antitone : AntitoneOn (fun x : ℝ ↦ rem (-x)) (Ico 0 1) := by
  apply antitoneOn_of_deriv_nonpos (convex_Ico _ _)
  · intro x hx
    exact (rem_neg_deriv hx.2).continuousAt.continuousWithinAt
  · intro x hx
    rw [interior_Ico] at hx
    exact (rem_neg_deriv hx.2).differentiableAt.differentiableWithinAt
  · intro x hx
    rw [interior_Ico] at hx
    rw [(rem_neg_deriv hx.2).deriv]
    exact div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sq_nonneg _)) (sub_nonneg.mpr hx.2.le)

/-- Tail-pair remainder bound without a moving count collar. When the
failure numerator is smaller than its paired denominator, the cubic
remainder has the favorable sign even at the finite support endpoint. -/
theorem tail_pair_upper (r j : ℕ) {p : ℝ} (hp : 0<p) (hq : p<1)
    (h : ℝ×ℝ) (hs : 0≤h.2)
    (hsmall : (((r:ℝ)+1)/p+r+1)/(1-p)*‖h‖≤1/2)
    (hx : (h.1+(j:ℝ)*h.2)/(1-p)<1)
    (hy : ((r:ℝ)+j)*h.2<1) :
    rem (-(h.1+(j:ℝ)*h.2)/(1-p))-rem (-((r:ℝ)+j)*h.2)≤
      4*((((r:ℝ)+1)/p+r+1)/(1-p)*‖h‖)^3 := by
  let x := (h.1+(j:ℝ)*h.2)/(1-p)
  let y := ((r:ℝ)+j)*h.2
  let C := (((r:ℝ)+1)/p+r+1)/(1-p)
  have hq0 : 0<1-p := sub_pos.mpr hq
  have hC : 0<C := by unfold C; positivity
  have hB : 0≤C*‖h‖ := by positivity
  have hy0 : 0≤y := by unfold y; positivity
  have hX : x<1 := hx
  have hY : y<1 := hy
  have he : -(h.1+(j:ℝ)*h.2)/(1-p) = -x := by unfold x; ring
  have he' : -((r:ℝ)+j)*h.2 = -y := by unfold y; ring
  rw [he,he']
  change _≤4*(C*‖h‖)^3
  by_cases hxy : y≤x
  · have H := rem_neg_antitone ⟨hy0,hY⟩ ⟨hy0.trans hxy,hX⟩ hxy
    exact (sub_nonpos.mpr H).trans (by positivity)
  · have hu : |h.1|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _
    have hv : |h.2|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _
    have hv' : h.2≤‖h‖ := (le_abs_self _).trans hv
    have hJ : (j:ℝ)*h.2≤((r:ℝ)+1)/p*‖h‖ := by
      have H := (div_lt_iff₀ hq0).mp (lt_of_not_ge hxy)
      dsimp [x,y] at H
      have H1 := mul_le_mul_of_nonneg_left hv' (Nat.cast_nonneg (α:=ℝ) r)
      have H2 : -‖h‖≤h.1 := (neg_le_neg hu).trans (neg_abs_le _)
      have H3 := mul_nonneg hp.le (mul_nonneg (Nat.cast_nonneg (α:=ℝ) r) hs)
      rw [show ((r:ℝ)+1)/p*‖h‖=(((r:ℝ)+1)*‖h‖)/p by ring]
      apply (le_div_iff₀ hp).mpr
      nlinarith
    have hYb : y≤C*‖h‖ := by
      have H : y≤((r:ℝ)+((r:ℝ)+1)/p)*‖h‖ := by
        unfold y
        nlinarith [mul_le_mul_of_nonneg_left hv' (Nat.cast_nonneg (α:=ℝ) r)]
      have hC' : (r:ℝ)+((r:ℝ)+1)/p≤C := by
        unfold C
        apply (le_div_iff₀ hq0).mpr
        nlinarith [mul_nonneg hp.le (show 0≤(r:ℝ)+((r:ℝ)+1)/p by positivity)]
      exact H.trans (mul_le_mul_of_nonneg_right hC' (norm_nonneg _))
    have hXb : |x|≤C*‖h‖ := by
      unfold x C
      rw [abs_div,abs_of_pos hq0]
      have HJ : |(j:ℝ)*h.2|≤((r:ℝ)+1)/p*‖h‖ := by rw [abs_of_nonneg (by positivity)]; exact hJ
      have H := (abs_add_le h.1 ((j:ℝ)*h.2)).trans (add_le_add hu HJ)
      calc
        _ ≤ (‖h‖+((r:ℝ)+1)/p*‖h‖)/(1-p) := div_le_div_of_nonneg_right H hq0.le
        _ ≤ ((((r:ℝ)+1)/p+r+1)*‖h‖)/(1-p) := by
          apply div_le_div_of_nonneg_right _ hq0.le
          nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) r) (norm_nonneg h)]
        _ = _ := by ring
    have hXr := rem_bound (by rw [abs_neg]; exact hXb.trans hsmall)
    have hYr := rem_bound (by rw [abs_neg,abs_of_nonneg hy0]; exact hYb.trans hsmall)
    have hXr' := (abs_le.mp hXr).2
    have hYr' := (abs_le.mp hYr).1
    rw [abs_neg] at hXr'
    rw [abs_neg,abs_of_nonneg hy0] at hYr'
    have hX3 := pow_le_pow_left₀ (abs_nonneg x) hXb 3
    have hY3 := pow_le_pow_left₀ hy0 hYb 3
    linarith

theorem rem_decompose (r y : ℕ) {p : ℝ} (hp : 0<p) (hq : p<1)
    (h : ℝ×ℝ)
    (hleft : ∀ i<r,0<p+h.1-(i:ℝ)*h.2)
    (hright : ∀ i<y,0<1-p-h.1-(i:ℝ)*h.2)
    (hden : ∀ i<r+y,0<1-(i:ℝ)*h.2) :
    logCell r y (p+h.1) h.2-logCell r y p 0-
      (RateupHyperFaceScore.scoreP (r+y) p r*h.1+RateupHyperFaceScore.scoreT (r+y) p r*h.2)+
        cellQuad (r+y) p r h/2 =
    (∑ i∈Finset.range r,(rem ((h.1-(i:ℝ)*h.2)/p)-rem (-(i:ℝ)*h.2)))+
    (∑ i∈Finset.range y,(rem (-(h.1+(i:ℝ)*h.2)/(1-p))-rem (-((r:ℝ)+i)*h.2))) := by
  have he (b d : ℝ) (hb : 0<b) (hd : 0<b+d) :
      rem (d/b)=log (b+d)-log b-d/b+(d/b)^2/2 := by
    unfold rem
    rw [show 1+d/b=(b+d)/b by field_simp,log_div hd.ne' hb.ne']
  have h₁ (i : ℕ) (hi : i∈Finset.range r) :
      rem ((h.1-(i:ℝ)*h.2)/p)=log (p+h.1-(i:ℝ)*h.2)-log p-
        (h.1-(i:ℝ)*h.2)/p+((h.1-(i:ℝ)*h.2)/p)^2/2 := by
    rw [he p _ hp (by linarith [hleft i (Finset.mem_range.mp hi)])]
    congr 2 <;> ring
  have h₂ (i : ℕ) (hi : i∈Finset.range y) :
      rem (-(h.1+(i:ℝ)*h.2)/(1-p))=
        log (1-(p+h.1)-(i:ℝ)*h.2)-log (1-p)-
        (-h.1-(i:ℝ)*h.2)/(1-p)+((-h.1-(i:ℝ)*h.2)/(1-p))^2/2 := by
    rw [he (1-p) _ (sub_pos.mpr hq) (by linarith [hright i (Finset.mem_range.mp hi)])]
    ring_nf
  have h₃ (i : ℕ) (hi : i∈Finset.range (r+y)) :
      rem (-(i:ℝ)*h.2)=log (1-(i:ℝ)*h.2)+ (i:ℝ)*h.2+ (-(i:ℝ)*h.2)^2/2 := by
    have H := he 1 (-(i:ℝ)*h.2) (by norm_num)
      (by linarith [hden i (Finset.mem_range.mp hi)])
    simp only [div_one,log_one,sub_zero] at H
    convert H using 1 <;> ring
  have hpair :
      (∑ i∈Finset.range r,rem (-(i:ℝ)*h.2))+
      (∑ i∈Finset.range y,rem (-((r:ℝ)+i)*h.2)) =
      ∑ i∈Finset.range (r+y),rem (-(i:ℝ)*h.2) := by
    rw [Finset.sum_range_add]
    push_cast
    congr 1
  rw [contrast_eq,cellLinear_eq_sum (by omega : r≤r+y) hp hq,cellQuad_eq_sum (by omega : r≤r+y) hp hq]
  simp only [Nat.add_sub_cancel_left,Finset.sum_sub_distrib]
  rw [show (∑ i∈Finset.range r,rem ((h.1-(i:ℝ)*h.2)/p))-(∑ i∈Finset.range r,rem (-(i:ℝ)*h.2))+
       ((∑ i∈Finset.range y,rem (-(h.1+(i:ℝ)*h.2)/(1-p)))-(∑ i∈Finset.range y,rem (-((r:ℝ)+i)*h.2))) =
       (∑ i∈Finset.range r,rem ((h.1-(i:ℝ)*h.2)/p))+
       (∑ i∈Finset.range y,rem (-(h.1+(i:ℝ)*h.2)/(1-p)))-
       ((∑ i∈Finset.range r,rem (-(i:ℝ)*h.2))+(∑ i∈Finset.range y,rem (-((r:ℝ)+i)*h.2))) by ring,hpair]
  rw [Finset.sum_congr rfl h₁,Finset.sum_congr rfl h₂,Finset.sum_congr rfl h₃]
  unfold RateupHyperFaceScore.logCell
  simp only [Nat.add_sub_cancel_left,mul_zero,sub_zero,log_one,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
    Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.sum_div,Finset.sum_neg_distrib,neg_mul,div_one]
  ring

/-- One-sided quadratic likelihood upper bound with only a fixed
parameter collar. It holds over the entire positive finite support,
even when the sample count is too large for the two-sided Taylor
bound. The cubic envelope is linear in the stopping length. -/
theorem jointUpper (r y : ℕ) {p : ℝ} (hp : 0<p) (hq : p<1)
    (h : ℝ×ℝ) (hs : 0≤h.2)
    (hsmall : (((r:ℝ)+1)/p+r+1)/(1-p)*‖h‖≤1/2)
    (hleft : ∀ i<r,0<p+h.1-(i:ℝ)*h.2)
    (hright : ∀ i<y,0<1-p-h.1-(i:ℝ)*h.2)
    (hden : ∀ i<r+y,0<1-(i:ℝ)*h.2) :
    logCell r y (p+h.1) h.2-logCell r y p 0-
      (RateupHyperFaceScore.scoreP (r+y) p r*h.1+RateupHyperFaceScore.scoreT (r+y) p r*h.2)+
        cellQuad (r+y) p r h/2 ≤
      4*((r+y:ℕ):ℝ)*(((((r:ℝ)+1)/p+r+1)/(1-p))*‖h‖)^3 := by
  let C := (((r:ℝ)+1)/p+r+1)/(1-p)
  have hC : 0<C := by unfold C; positivity
  have hC1 : ((r:ℝ)+1)/p≤C := by
    unfold C
    apply (le_div_iff₀ (sub_pos.mpr hq)).mpr
    have H := mul_nonneg (show 0≤((r:ℝ)+1)/p by positivity) hp.le
    nlinarith
  have hC2 : (r:ℝ)≤C := by
    unfold C
    apply (le_div_iff₀ (sub_pos.mpr hq)).mpr
    nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) r) hp.le,show 0≤((r:ℝ)+1)/p by positivity]
  have hu : |h.1|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _
  have hv : |h.2|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _
  have H₁ (i : ℕ) (hi : i∈Finset.range r) :
      rem ((h.1-(i:ℝ)*h.2)/p)-rem (-(i:ℝ)*h.2)≤4*(C*‖h‖)^3 := by
    have hi' : (i:ℝ)≤r := by exact_mod_cast (Finset.mem_range.mp hi).le
    have hi0 : 0≤(i:ℝ) := Nat.cast_nonneg _
    have H : |(i:ℝ)*h.2|≤(r:ℝ)*‖h‖ := by
      rw [abs_mul,abs_of_nonneg hi0]
      exact mul_le_mul hi' hv (abs_nonneg _) (Nat.cast_nonneg _)
    have hb : |(h.1-(i:ℝ)*h.2)/p|≤C*‖h‖ := by
      rw [abs_div,abs_of_pos hp]
      have HH := (abs_sub h.1 ((i:ℝ)*h.2)).trans (add_le_add hu H)
      calc
        _≤(‖h‖+(r:ℝ)*‖h‖)/p := div_le_div_of_nonneg_right HH hp.le
        _=(((r:ℝ)+1)/p)*‖h‖ := by ring
        _≤_ := mul_le_mul_of_nonneg_right hC1 (norm_nonneg _)
    have hb' : |-(i:ℝ)*h.2|≤C*‖h‖ := by
      rw [neg_mul,abs_neg]
      exact H.trans (mul_le_mul_of_nonneg_right hC2 (norm_nonneg _))
    have h₁ := (abs_le.mp (rem_bound (hb.trans hsmall))).2
    have h₂ := (abs_le.mp (rem_bound (hb'.trans hsmall))).1
    have H₁ := pow_le_pow_left₀ (abs_nonneg _) hb 3
    have H₂ := pow_le_pow_left₀ (abs_nonneg _) hb' 3
    linarith
  have H₂ (i : ℕ) (hi : i∈Finset.range y) :
      rem (-(h.1+(i:ℝ)*h.2)/(1-p))-rem (-((r:ℝ)+i)*h.2)≤4*(C*‖h‖)^3 :=
    tail_pair_upper r i hp hq h hs hsmall ((div_lt_iff₀ (sub_pos.mpr hq)).mpr (by
      linarith [hright i (Finset.mem_range.mp hi)])) (by
      have H := hden (r+i) (by have hh := Finset.mem_range.mp hi; omega)
      push_cast at H
      linarith)
  rw [rem_decompose r y hp hq h hleft hright hden]
  have h₁ := Finset.sum_le_sum H₁
  have h₂ := Finset.sum_le_sum H₂
  simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul] at h₁ h₂
  change _≤4*((r+y:ℕ):ℝ)*(C*‖h‖)^3
  push_cast
  nlinarith


/-- Deterministic coercive root-n localization inequality. The stochastic
score and curvature conditions use the normalized shifted-NB law;
support may vary with the fitted urn. -/
theorem sample_rate_bound {n r : ℕ} (hn : 0<n) (d : Fin n→ℕ) {p : ℝ}
    (hp : 0<p) (hq : p<1) (h : ℝ×ℝ) (hs : 0≤h.2)
    {B c ell : ℝ} (hB : 0<B) (hc : 0≤c) (hell : 0<ell)
    (hsmall : (((r:ℝ)+1)/p+r+1)/(1-p)*‖h‖≤1/2)
    (hleft : ∀ i<r,0<p+h.1-(i:ℝ)*h.2)
    (hright : ∀ j,∀ i<d j,0<1-p-h.1-(i:ℝ)*h.2)
    (hden : ∀ j,∀ i<r+d j,0<1-(i:ℝ)*h.2)
    (hmean : (∑ j : Fin n,((r+d j:ℕ):ℝ))≤(n:ℝ)*B)
    (hquad : (n:ℝ)*ell*‖h‖^2≤∑ j : Fin n,cellQuad (r+d j) p r h)
    (hscore : (∑ j : Fin n,(RateupHyperFaceScore.scoreP (r+d j) p r*h.1+
        RateupHyperFaceScore.scoreT (r+d j) p r*h.2))≤sqrt (n:ℝ)*c*‖h‖)
    (hcollar : 4*B*((((r:ℝ)+1)/p+r+1)/(1-p))^3*‖h‖≤ell/4)
    (hfit : (∑ j : Fin n,logCell r (d j) p 0)≤∑ j : Fin n,logCell r (d j) (p+h.1) h.2) :
    sqrt (n:ℝ)*‖h‖≤4*c/ell := by
  let C := (((r:ℝ)+1)/p+r+1)/(1-p)
  have hC : 0<C := by unfold C; positivity
  have hsqrt := sqrt_pos.mpr (show 0<(n:ℝ) by exact_mod_cast hn)
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun j _ ↦ jointUpper r (d j) hp hq h hs hsmall
    hleft (hright j) (hden j))
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.sum_div,← Finset.sum_mul,← Finset.mul_sum] at H
  have H' : 4*(∑ j : Fin n,((r+d j:ℕ):ℝ))*(C*‖h‖)^3≤
      (n:ℝ)*ell/4*‖h‖^2 := by
    calc
      _ ≤ 4*((n:ℝ)*B)*(C*‖h‖)^3 := by
        exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hmean (by norm_num)) (by positivity)
      _ = (n:ℝ)*(4*B*C^3*‖h‖)*‖h‖^2 := by ring
      _ ≤ (n:ℝ)*(ell/4)*‖h‖^2 := by
        exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hcollar (Nat.cast_nonneg _)) (sq_nonneg _)
      _ = _ := by ring
  have hU : (n:ℝ)*ell/4*‖h‖^2≤sqrt (n:ℝ)*c*‖h‖ := by
    have hS := hscore
    simp only [Finset.sum_add_distrib,← Finset.sum_mul] at hS
    change _≤4*(∑ j : Fin n,((r+d j:ℕ):ℝ))*(C*‖h‖)^3 at H
    linarith [hquad,H',hS,hfit]
  by_cases hz : ‖h‖=0
  · simp only [hz,mul_zero]
    positivity
  · have ht : 0<sqrt (n:ℝ)*‖h‖ := mul_pos hsqrt (lt_of_le_of_ne (norm_nonneg _) (Ne.symm hz))
    apply (le_div_iff₀ hell).mpr
    have he : (n:ℝ)*ell/4*‖h‖^2=(sqrt (n:ℝ)*‖h‖)*(sqrt (n:ℝ)*‖h‖*ell)/4 := by
      calc
        _ = (sqrt (n:ℝ))^2*ell/4*‖h‖^2 := by rw [sq_sqrt (Nat.cast_nonneg _)]
        _ = _ := by ring
    rw [he] at hU
    apply le_of_mul_le_mul_left ?_ ht
    nlinarith

#print axioms sample_rate_bound
#print axioms jointUpper
#print axioms tail_pair_upper
#print axioms jointTaylor
#print axioms actual
#print axioms inverseTaylor
end Asymptotics.Disc2NegHyperExpansion
end
