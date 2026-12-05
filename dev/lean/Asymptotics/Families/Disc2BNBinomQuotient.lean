module

public import Asymptotics.Families.Disc2BNBinomSquared
import all Asymptotics.Families.Disc2BNBinomSquared
import all Asymptotics.Families.BNBinomOrdered
import all UnivariateML.Family.Base8bBNBinom
import Mathlib.Analysis.Calculus.SmoothSeries
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.Disc2BNBinomQuotient
open Disc2BNBinomSquared

noncomputable def logCell (m a t : ℝ) (k : ℕ) :=
  2*log (Gamma (a+m))-log (Gamma a)-log (Gamma (a+2*m))+
    pairNormalizer (a+m) t+
    ∑ j∈Finset.range k, (log ((m+j)^2-t)-log (a+2*m+j)-log ((j:ℝ)+1))

/-- The signed squared-label chart extends the entire normalized log
mass (including its Gamma zero cell) off the feasible half-space. -/
theorem actual {m a t : ℝ} (hm : 0<m) (ha : 0<a) (ht : 0≤t)
    (htm : t<m^2) (htc : t∈collar (a+m)) (k : ℕ) :
    logCell m a t k=BNBinomOrdered.logDensity k (m-sqrt t,a,m+sqrt t) := by
  have hp := (BNBinomSingularChart.chart_domain m a t ht).mpr ⟨ha,hm,htm⟩
  have hL : 0<m-sqrt t := hp.1
  have hR : 0<m+sqrt t := by positivity
  rw [BNBinomOrdered.logDensity_formula hp]
  have hzero : BNBinomOrdered.logDensity 0 (m-sqrt t,a,m+sqrt t)=
      log (Gamma (a+m-sqrt t))+log (Gamma (a+m+sqrt t))-
      log (Gamma a)-log (Gamma (a+2*m)) := by
    unfold BNBinomOrdered.logDensity BNBinomOrdered.mass UnivariateML.Base8bBNBinom.gammaMass
    simp only [Finset.range_zero,Finset.prod_empty,mul_one]
    have hG {z : ℝ} (hz : 0<z) : Gamma z≠0 := (Gamma_pos_of_pos hz).ne'
    rw [log_div (mul_ne_zero (hG (by positivity)) (hG (by positivity)))
      (mul_ne_zero (hG ha) (hG (by positivity))),
      log_mul (hG (by positivity)) (hG (by positivity)),
      log_mul (hG ha) (hG (by positivity))]
    rw [show a+(m-sqrt t)=a+m-sqrt t by ring,show a+(m+sqrt t)=a+m+sqrt t by ring,
      show a+m-sqrt t+(m+sqrt t)=a+2*m by ring]
    ring
  have hstep (j : ℕ) :
      BNBinomOrdered.logStep (m-sqrt t,a,m+sqrt t) j =
        log ((m+j)^2-t)-log (a+2*m+j)-log ((j:ℝ)+1) := by
    unfold BNBinomOrdered.logStep
    dsimp
    have he : (m+(j:ℝ))^2-t=(m-sqrt t+j)*(m+sqrt t+j) := by
      nlinarith [sq_sqrt ht]
    rw [he,log_mul (by positivity : m-sqrt t+j≠0) (by positivity : m+sqrt t+j≠0)]
    rw [show a+(m-sqrt t)+(m+sqrt t)+j=a+2*m+j by ring]
    ring
  simp_rw [hstep,hzero]
  unfold logCell
  rw [pairNormalizer_eq (by positivity : 0<a+m) ht htc]
  ring

/-- Second derivative of the Gamma pair normalizer in the signed
squared coordinate, with absolute summability on the same collar. -/
theorem second_deriv {A t : ℝ} (hA : 0<A) (ht : t∈collar A) :
    HasDerivAt (fun w ↦ ∑' j : ℕ,1/((A+(j:ℝ))^2-w))
      (∑' j : ℕ,1/((A+(j:ℝ))^2-t)^2) t := by
  have hP (w : ℝ) (hw : w∈collar A) (j : ℕ) : 0<(A+(j:ℝ))^2-w := by
    have H := hw.2
    nlinarith [Nat.cast_nonneg (α:=ℝ) j]
  have hD (j : ℕ) (w : ℝ) (hw : w∈collar A) :
      HasDerivAt (fun s ↦ 1/((A+(j:ℝ))^2-s)) (1/((A+(j:ℝ))^2-w)^2) w := by
    have H := ((hasDerivAt_id w).const_sub ((A+(j:ℝ))^2)).inv (hP w hw j).ne'
    convert H using 1 <;> simp [one_div] <;> rfl
  have hSum : Summable (fun j : ℕ ↦ 4/(A+(j:ℝ))^4) := by
    have H := (Real.summable_one_div_nat_add_rpow A 4).mpr (by norm_num)
    convert H.mul_left 4 using 1
    ext j
    rw [abs_of_pos (show 0<(j:ℝ)+A by positivity),show (4:ℝ)=(4:ℕ) by norm_num,Real.rpow_natCast]
    ring
  have hb (j : ℕ) (w : ℝ) (hw : w∈collar A) :
      ‖1/((A+(j:ℝ))^2-w)^2‖≤4/(A+(j:ℝ))^4 := by
    have H := derivative_bound hA hw j
    rw [Real.norm_of_nonneg (div_nonneg (by norm_num) (hP w hw j).le)] at H
    rw [Real.norm_of_nonneg (by positivity)]
    calc
      _ = (1/((A+(j:ℝ))^2-w))^2 := by rw [div_pow,one_pow]
      _ ≤ (2/(A+(j:ℝ))^2)^2 := pow_le_pow_left₀ (by positivity [hP w hw j]) H 2
      _ = _ := by rw [div_pow]; congr 1 <;> ring
  have hz : (0:ℝ)∈collar A := ⟨by change -A^2/2<0; nlinarith,by change 0<A^2/2; positivity⟩
  have hs : Summable (fun j : ℕ ↦ 1/((A+(j:ℝ))^2-0)) := by
    have H := (Real.summable_one_div_nat_add_rpow A 2).mpr (by norm_num)
    convert H using 1
    ext j
    rw [abs_of_pos (show 0<(j:ℝ)+A by positivity),Real.rpow_two,sub_zero]
    ring
  exact hasDerivAt_tsum_of_isPreconnected hSum isOpen_Ioo (convex_Ioo _ _).isPreconnected
    (fun j w hw ↦ hD j w hw) (fun j w hw ↦ hb j w hw) hz hs ht

#print axioms actual
#print axioms second_deriv
end Asymptotics.Disc2BNBinomQuotient
end
