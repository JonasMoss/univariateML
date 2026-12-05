module
public import Asymptotics.Families.Twopiece3SgedUniformChart
public import Asymptotics.Families.Twopiece2MovingUniformBounds
import all UnivariateML.Family.TwoPieceGED
import Mathlib.Analysis.Complex.Exponential

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Twopiece3SgedUniformEndpoints
open Twopiece3SgedUniformChart UnivariateML.TwoPiece2SGED

noncomputable def endpointBound (W B R : ℝ) :=
  let D := max (8*R/W) (16*B^2+B)
  let J := B*log (D+B)
  R+6*W*J+2*W*B

/-- Both physical support endpoints of every competitive SGED fit
are n-rate localized, uniformly over the possibly unidentified join
fraction. No width maximization is required, so the held-mean chart
is included. -/
theorem endpoint_bounds {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {a b B R c s v w : ℝ} (hab : a<b) (hB : 1≤B) (hR : 0≤R)
    (hs : 0<s) (hv : 0<v) (hw : w∈Ioo (0:ℝ) 1) (hτ : (n:ℝ)/v≤B)
    (hL : ∃ i,x i≤a+R/n) (hH : ∃ i,b-R/n≤x i)
    (hcomp : 0≤freeShapeLogLik x w v c s+(n:ℝ)*log (b-a))
    (hnR : 4*R/(b-a)<(n:ℝ))
    (hnJ : max B (B*log (max (8*R/(b-a)) (16*B^2+B)+B))≤(n:ℝ)) :
    (n:ℝ)*|c-w*s-a|≤endpointBound (b-a) B R ∧
      (n:ℝ)*|c+(1-w)*s-b|≤endpointBound (b-a) B R := by
  let W := b-a
  have hW : 0<W := sub_pos.mpr hab
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hBp : 0<B := zero_lt_one.trans_le hB
  let τ := (n:ℝ)/v
  have hτp : 0<τ := div_pos hn' hv
  let d := (n:ℝ)*log (W/s)
  let H := 4*R/W
  have hH0 : 0≤H := by dsimp [H]; positivity
  let D := max (2*H) (16*B^2+B)
  have hD : B≤D := (by nlinarith [sq_nonneg B] : B≤16*B^2+B).trans (le_max_right _ _)
  let J := B*log (D+B)
  have hJ : 0≤J := mul_nonneg hBp.le (log_nonneg (by linarith))
  have hnJ' : max B J≤(n:ℝ) := by
    simpa only [J,D,H,show 2*(4*R/W)=8*R/W by ring] using hnJ
  let y : Fin n→ℝ := fun i ↦ distance w (x i-c)
  have hy (i : Fin n) : 0≤y i := by
    dsimp [y,distance]
    exact add_nonneg (div_nonneg (le_max_right _ _) hw.1.le)
      (div_nonneg (le_max_right _ _) (sub_nonneg.mpr hw.2.le))
  let S := ∑ i,(y i/s)^v
  have hS0 : 0≤S := Finset.sum_nonneg fun i _ ↦ rpow_nonneg (div_nonneg (hy i) hs.le) v
  have hS : S≤d+B := by
    have h := UnivariateML.TwoPieceGED.logGamma_tangent (div_pos one_pos hv)
    have hg := mul_le_mul_of_nonneg_left h hn'.le
    have he : (n:ℝ)*(-eulerMascheroniConstant*(1/v))= -eulerMascheroniConstant*τ := by dsimp [τ]; ring
    rw [he] at hg
    rw [as_ged_eq x hv hw hs,UnivariateML.TwoPieceGED.kernelLogLik,
      log_mul (mul_pos (by norm_num) hs).ne' (Gamma_pos_of_pos (by positivity)).ne',
      log_mul (by norm_num : (2:ℝ)≠0) hs.ne'] at hcomp
    have hAbs (i : Fin n) : |distance w (x i-c)|=y i := abs_of_nonneg (hy i)
    simp only [sub_zero,hAbs] at hcomp
    change 0≤ -(n:ℝ)*(log 2+log s+log (Gamma (1+1/v)))-S+(n:ℝ)*log 2+(n:ℝ)*log W at hcomp
    have hd : d=(n:ℝ)*(log W-log s) := by rw [show d=(n:ℝ)*log (W/s) from rfl,log_div hW.ne' hs.ne']
    have ht := mul_le_mul_of_nonneg_right (show eulerMascheroniConstant≤1 by
      linarith [eulerMascheroniConstant_lt_two_thirds]) hτp.le
    change τ≤B at hτ
    linarith only [hcomp,hg,hd,ht,hτ]
  have hdlo : -B≤d := by linarith
  have hsup : s≤W*exp (B/n) := by
    have h := (le_div_iff₀' hn').2 (show (n:ℝ)*log (s/W)≤B by
      rw [log_div hs.ne' hW.ne']
      have hd : d=(n:ℝ)*(log W-log s) := by rw [show d=(n:ℝ)*log (W/s) from rfl,log_div hW.ne' hs.ne']
      linarith)
    have he := exp_le_exp.mpr h
    rw [exp_log (div_pos hs hW)] at he
    exact (div_le_iff₀ hW).mp he |>.trans_eq (mul_comm _ _)
  obtain ⟨i,hi⟩ := hL
  obtain ⟨j,hj⟩ := hH
  obtain ⟨k,hk⟩ := range_witness x i j (c:=c) hw
  have hrad : W-2*R/n≤y k := by
    change x j-x i≤y k at hk
    change b-a-2*R/n≤y k
    have he : 2*R/n=2*(R/n) := by ring
    rw [he]
    linarith only [hi,hj,hk]
  have hhalf : 2*R/W/(n:ℝ)<1/2 := (div_lt_iff₀ hn').2 (by
    have he : 4*R/(b-a)=2*(2*R/W) := by dsimp [W]; ring
    rw [he] at hnR
    linarith only [hnR])
  let z := 1-2*R/W/(n:ℝ)
  have hz : 0<z := by dsimp [z]; linarith
  have hz1 : z≤1 := sub_le_self _ (by positivity)
  have hlogz : -log z≤H/n := by
    have h := (Twopiece2MovingUniformBounds.log_depth_bound hz hz1).2
    refine h.trans ((div_le_iff₀ hz).2 ?_)
    dsimp [z,H]
    have hnon : 0≤2*R/W/(n:ℝ) := by positivity
    have ht := mul_le_mul_of_nonneg_left (show 1/2≤1-2*R/W/(n:ℝ) by linarith) (show 0≤4*R/W/(n:ℝ) by positivity)
    have he : (4*R/W/(n:ℝ))*(1/2)=2*R/W/(n:ℝ) := by ring
    rw [he] at ht
    linarith only [ht]
  have hy0 : 0<y k := by
    have he : W*z=W-2*R/n := by dsimp [z]; field_simp [hW.ne',hn'.ne']
    exact (mul_pos hW hz).trans_le (he ▸ hrad)
  have hylog : (d-H)/(n:ℝ)≤log (y k/s) := by
    have he : W*z=W-2*R/n := by dsimp [z]; field_simp [hW.ne',hn'.ne']
    have h := log_le_log (div_pos (mul_pos hW hz) hs)
      (div_le_div_of_nonneg_right (he ▸ hrad) hs.le)
    rw [log_div (mul_pos hW hz).ne' hs.ne',log_mul hW.ne' hz.ne',log_div hy0.ne' hs.ne'] at h
    have hd : d/n=log W-log s := by
      dsimp [d]
      rw [log_div hW.ne' hs.ne']
      field_simp [hn'.ne']
    rw [log_div hy0.ne' hs.ne',sub_div,hd]
    linarith only [h,hlogz]
  have hcost : exp ((d-H)/τ)≤S := by
    have he : (d-H)/τ=v*((d-H)/(n:ℝ)) := by dsimp [τ]; field_simp [hn'.ne']
    rw [he]
    have h := exp_le_exp.mpr (mul_le_mul_of_nonneg_left hylog hv.le)
    rw [mul_comm v (log (y k/s)),← rpow_def_of_pos (div_pos hy0 hs)] at h
    exact h.trans (Finset.single_le_sum (fun l _ ↦ rpow_nonneg (div_nonneg (hy l) hs.le) v) (Finset.mem_univ k))
  have hdhi : d≤D := by
    by_contra! h
    have hDH : 2*H<d := (le_max_left _ _).trans_lt h
    have hDB : 16*B^2+B<d := (le_max_right _ _).trans_lt h
    have hdp : 0<d := by linarith
    have h1 : d/(2*B)≤(d-H)/τ := by
      calc
        _ = (d/2)/B := by ring
        _ ≤ (d/2)/τ := div_le_div_of_nonneg_left (by positivity) hτp hτ
        _ ≤ _ := div_le_div_of_nonneg_right (by linarith) hτp.le
    have h2 := quadratic_le_exp_of_nonneg (show 0≤d/(2*B) by positivity)
    have h3 := (exp_le_exp.mpr h1).trans hcost
    have h4 : d+B<(d/(2*B))^2/2 := by
      have ht : 16*B^2<d := by linarith
      have hh := mul_lt_mul_of_pos_right ht hdp
      have hB2 : 0<8*B^2 := by positivity
      have hsq : 2*d<d^2/(8*B^2) := (lt_div_iff₀ hB2).2 (by nlinarith only [hh])
      have he : (d/(2*B))^2/2=d^2/(8*B^2) := by ring
      rw [he]
      linarith
    linarith only [h2,h3,hS,h4,show 0≤d/(2*B) by positivity]
  have hpoint (i : Fin n) : y i≤s*exp (J/n) := by
    have hpen : (y i/s)^v≤D+B := (Finset.single_le_sum (f:=fun l : Fin n ↦ (y l/s)^v)
      (fun l _ ↦ rpow_nonneg (div_nonneg (hy l) hs.le) v) (Finset.mem_univ i)).trans (hS.trans (by linarith))
    have he : D+B≤(exp (J/n))^v := by
      rw [← exp_mul,← exp_log (show 0<D+B by linarith)]
      apply exp_le_exp.mpr
      have ht := mul_le_mul_of_nonneg_right ((div_le_iff₀ hv).mp hτ) (log_nonneg (show 1≤D+B by linarith))
      apply (mul_le_mul_iff_of_pos_right hn').mp
      have he : (J/(n:ℝ))*v*(n:ℝ)=B*v*log (D+B) := by dsimp [J]; field_simp [hn'.ne']
      rw [he]
      nlinarith only [ht]
    have h := (rpow_le_rpow_iff (div_nonneg (hy i) hs.le) (exp_pos _).le hv).mp (hpen.trans he)
    exact (div_le_iff₀ hs).mp h |>.trans_eq (mul_comm _ _)
  have hExp (u : ℝ) (hu : 0≤u) (hun : u≤(n:ℝ)) : exp (u/n)≤1+2*(u/n) := by
    have h := abs_exp_sub_one_le (show |u/(n:ℝ)|≤1 by
      rw [abs_of_nonneg (div_nonneg hu hn'.le)]
      exact (div_le_one hn').2 hun)
    rw [abs_of_nonneg (div_nonneg hu hn'.le)] at h
    linarith [le_abs_self (exp (u/n)-1)]
  have hsupper : s≤W+2*W*(B/n) := hsup.trans (by
    have h := mul_le_mul_of_nonneg_left (hExp B hBp.le ((le_max_left _ _).trans hnJ')) hW.le
    linarith only [h])
  have hs3 : s≤3*W := by
    have h := mul_le_mul_of_nonneg_left ((div_le_one hn').2 ((le_max_left _ _).trans hnJ')) (show 0≤2*W by positivity)
    linarith only [hsupper,h]
  have hsloss : s*exp (J/n)-s≤6*W*(J/n) := by
    have h := mul_le_mul_of_nonneg_left (hExp J hJ ((le_max_right _ _).trans hnJ')) hs.le
    have hh := mul_le_mul_of_nonneg_right hs3 (show 0≤2*(J/n) by positivity)
    nlinarith only [h,hh]
  have hleft : c-w*s≤a+R/n+6*W*(J/n) := by
    have h : (c-x i)/w≤y i := by
      dsimp [y,distance]
      rw [neg_sub]
      exact (div_le_div_of_nonneg_right (le_max_left _ _) hw.1.le).trans
        (le_add_of_nonneg_right (div_nonneg (le_max_right _ _) (sub_nonneg.mpr hw.2.le)))
    have h' := (div_le_iff₀ hw.1).mp (show (c-x i)/w≤s*exp (J/n) from h.trans (hpoint i))
    have h'' := mul_le_mul_of_nonneg_left hsloss hw.1.le
    have h''' := mul_le_mul_of_nonneg_right hw.2.le (show 0≤6*W*(J/n) by positivity)
    nlinarith only [hi,h',h'',h''']
  have hright : b-R/n-6*W*(J/n)≤c+(1-w)*s := by
    have h : (x j-c)/(1-w)≤y j := by
      dsimp [y,distance]
      exact (div_le_div_of_nonneg_right (le_max_left _ _) (sub_nonneg.mpr hw.2.le)).trans
        (le_add_of_nonneg_left (div_nonneg (le_max_right _ _) hw.1.le))
    have h' := (div_le_iff₀ (sub_pos.mpr hw.2)).1 (h.trans (hpoint j))
    have h'' := mul_le_mul_of_nonneg_left hsloss (sub_nonneg.mpr hw.2.le)
    have h''' := mul_le_mul_of_nonneg_right (show 1-w≤1 by linarith [hw.1]) (show 0≤6*W*(J/n) by positivity)
    nlinarith only [hj,h',h'',h''']
  have hL' : |c-w*s-a|≤R/n+6*W*(J/n)+2*W*(B/n) := by
    refine abs_le.mpr ⟨?_,?_⟩
    · dsimp [W] at hsupper
      linarith only [hright,hsupper]
    · linarith only [hleft,mul_nonneg (show 0≤2*W by positivity) (div_nonneg hBp.le hn'.le)]
  have hH' : |c+(1-w)*s-b|≤R/n+6*W*(J/n)+2*W*(B/n) := by
    refine abs_le.mpr ⟨?_,?_⟩
    · linarith only [hright,mul_nonneg (show 0≤2*W by positivity) (div_nonneg hBp.le hn'.le)]
    · dsimp [W] at hsupper
      linarith only [hleft,hsupper]
  have he : (n:ℝ)*(R/n+6*W*(J/n)+2*W*(B/n))=endpointBound W B R := by
    unfold endpointBound
    have hD' : D=max (8*R/W) (16*B^2+B) := by dsimp [D,H]; congr 1; ring
    rw [← hD']
    change _=R+6*W*J+2*W*B
    field_simp [hn'.ne']
  exact ⟨(mul_le_mul_of_nonneg_left hL' hn'.le).trans_eq he,
    (mul_le_mul_of_nonneg_left hH' hn'.le).trans_eq he⟩

#print axioms endpoint_bounds
end Asymptotics.Twopiece3SgedUniformEndpoints
