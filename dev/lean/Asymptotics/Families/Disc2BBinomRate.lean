module

public import Asymptotics.Families.Disc2BBinomPoissonModel
public import Asymptotics.Families.Disc2BBinomInfo
import all Asymptotics.Families.Disc2BBinomPoissonModel
import all Asymptotics.Families.Disc2BBinomInfo
import all Asymptotics.Families.Disc2BBinomCellLAN
import all Asymptotics.Families.Disc2BBinomWeightTaylor
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.Disc2BBinomRate
open Face
open Disc2BBinomPoissonModel (Label Represents valid good cell model effective)
open Disc2BBinomInfo
open BetaBinomialPoissonEffective (effectiveChart C1 C2 C3)
open Disc2BBinomWeightTaylor (H)
local notation "E" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (n:=Fin 3) (𝕜:=ℝ)

noncomputable def X (μ : ℝ) (p : Label) (n : ℕ) : E := scale n • (effective p-truth μ)

noncomputable def smallRadius (μ : ℝ) :=
  let B := μ+1
  let a := 1/(16*(B+1))
  min (min 1 (μ/2)) (min (a/(2*(B+2))) ((a/2)^2))

theorem smallRadius_pos {μ : ℝ} (hμ : 0<μ) : 0<smallRadius μ := by
  unfold smallRadius
  positivity

theorem coord {μ : ℝ} (p : Label) :
    let R := ‖effective p-truth μ‖
    |p.1-μ|≤R ∧ |(effectiveChart p.1 p.2.1 p.2.2).2.1|≤R ∧
      |(effectiveChart p.1 p.2.1 p.2.2).2.2|≤R := by
  intro R
  have h0 := PiLp.norm_apply_le (effective p-truth μ) (0:Fin 3)
  have h1 := PiLp.norm_apply_le (effective p-truth μ) (1:Fin 3)
  have h2 := PiLp.norm_apply_le (effective p-truth μ) (2:Fin 3)
  exact ⟨by simpa [effective,truth,R] using h0,
    by simpa [effective,truth,R] using h1,by simpa [effective,truth,R] using h2⟩


theorem physical_near {μ : ℝ} (hμ : 0<μ) {p : Label} (hp : valid p)
    (hR : ‖effective p-truth μ‖≤smallRadius μ) :
    p.1≤μ+1 ∧ p.2.1≤1 ∧ p.1*p.2.2*(1+p.2.1)≤1/2 ∧ 8*(μ+1)*p.2.1≤1 := by
  let R := ‖effective p-truth μ‖
  let B := μ+1
  let a := 1/(16*(B+1))
  let u := p.2.1
  let t := p.2.2
  obtain ⟨hm,hd,hs⟩ := coord (μ:=μ) p
  have hB : 0<B := by unfold B; positivity
  have ha : 0<a := by unfold a; positivity
  have ha1 : a≤1 := by unfold a; apply (div_le_one (by positivity)).mpr; linarith
  have hbound : R≤1 ∧ R≤a/(2*(B+2)) ∧ R≤(a/2)^2 :=
    ⟨hR.trans ((min_le_left _ _).trans (min_le_left _ _)),
      hR.trans ((min_le_right _ _).trans (min_le_left _ _)),hR.trans ((min_le_right _ _).trans (min_le_right _ _))⟩
  have hM : p.1≤B := by unfold B; linarith [(abs_le.mp hm).2,hbound.1]
  have hm0 := hp.1
  have hU : 0≤u := hp.2.1
  have hT : 0≤t := hp.2.2.1
  have hprod : u*t≤R := by exact (le_abs_self _).trans hs
  have hdiff : |u-t|≤(B+2)*R := by
    let q := effectiveChart p.1 u t
    have he : u-t=q.2.1+(p.1+1)*q.2.2 := by unfold q effectiveChart; ring
    rw [he]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_of_pos (by positivity : 0<p.1+1)]
    have H := mul_le_mul (by linarith : p.1+1≤B+1) hs (abs_nonneg _) (by positivity)
    linarith only [hd,H]
  have hdiff' : |u-t|≤a/2 := by
    have H := (le_div_iff₀ (show 0<2*(B+2) by positivity)).mp hbound.2.1
    linarith
  have hsqrt : sqrt (u*t)≤a/2 := by
    have H := Real.sqrt_le_sqrt (hprod.trans hbound.2.2)
    rwa [sqrt_sq (by positivity : 0≤a/2)] at H
  obtain ⟨ht,hu⟩ := BetaBinomialPoissonEffective.cancelling_size_bound hU hT
  have huA : u≤a := hu.trans (by linarith)
  have htA : t≤a := ht.trans (by linarith)
  have hBa : B*a≤1/16 := by
    unfold a
    rw [mul_one_div]
    apply (div_le_iff₀ (show 0<16*(B+1) by positivity)).mpr
    linarith
  have H : p.1*t*(1+u)≤B*a*2 := by gcongr <;> linarith
  exact ⟨hM,huA.trans ha1,by linarith,by
    have H := mul_le_mul_of_nonneg_left huA (show 0≤8*B by positivity)
    linarith⟩

noncomputable def env (μ C : ℝ) (k : ℕ) :=
  C+Disc2BBinomCellLAN.env (μ+1) k+2*k/μ^3+((k:ℝ)+μ+1)

theorem env_integrable (μ C : ℝ) : Integrable (env μ C) (poissonMeasure μ.toNNReal) := by
  have h : Integrable (fun k : ℕ ↦ (k:ℝ)) (poissonMeasure μ.toNNReal) := by simpa using Face.NBinom.integrable_power μ.toNNReal 1
  have henv : Integrable (Disc2BBinomCellLAN.env (μ+1)) (poissonMeasure μ.toNNReal) := by
    have he : Disc2BBinomCellLAN.env (μ+1)=fun k : ℕ ↦
        4*(8*(μ+2)^2)^3*((k:ℝ)+1)^6*(k:ℝ) := by ext k; unfold Disc2BBinomCellLAN.env H; ring
    rw [he]
    have he' : (fun k : ℕ ↦ ((k:ℝ)+1)^6*k)=fun k : ℕ ↦ (k:ℝ)^7+6*(k:ℝ)^6+15*(k:ℝ)^5+
        20*(k:ℝ)^4+15*(k:ℝ)^3+6*(k:ℝ)^2+k := by ext k; ring
    have H₁ := Face.NBinom.integrable_power μ.toNNReal 7
    have H₂ := poly6_integrable μ.toNNReal 6 15 20 15 6 1 0
    have H₃ : Integrable (fun k : ℕ ↦ (k:ℝ)^7+6*(k:ℝ)^6+15*(k:ℝ)^5+
        20*(k:ℝ)^4+15*(k:ℝ)^3+6*(k:ℝ)^2+k) (poissonMeasure μ.toNNReal) := by
      convert H₁.add H₂ using 1
      funext k; simp; ring
    convert H₃.const_mul (4*(8*(μ+2)^2)^3) using 1
    funext k
    rw [← congrFun he' k]
    ring
  exact (((integrable_const C).add henv).add (h.const_mul (2/μ^3))).add ((h.add (integrable_const μ)).add (integrable_const 1)) |>.congr
    (ae_of_all _ fun k ↦ by unfold env; simp only [Pi.add_apply]; ring)

noncomputable def lin (μ δ d s : ℝ) (k : ℕ) :=
  δ*C1 μ k/μ+d*C2 μ k/2-s*C3 μ k/3
noncomputable def quad (μ δ d s : ℝ) := δ^2/(2*μ)+μ^2*d^2/4+μ^3*s^2/3
noncomputable def extra (μ m δ d s : ℝ) (k : ℕ) :=
  -δ^2*C1 μ k/(2*μ^2)-δ*d*C1 μ k+δ*s*C2 μ k+
    (∑ i : Fin 5,vc m d s i*(S i.val k-Smean m i))+
    (μ^2-m^2)*d^2/4+(μ^3-m^3)*s^2/3

theorem cell_bounds {μ : ℝ} (hμ : 0<μ) :
    ∃ C≥0,∃ ρ>0,ρ≤smallRadius μ ∧ ∀ p Q,Represents p Q →
      ‖effective p-truth μ‖≤ρ → ∀ k : ℕ,0<cell Q k →
      let R := ‖effective p-truth μ‖
      let m := p.1
      let δ := m-μ
      let d := (effectiveChart m p.2.1 p.2.2).2.1
      let s := (effectiveChart m p.2.1 p.2.2).2.2
      let e := log (cell Q k)-((k:ℝ)*log μ-log (k.factorial:ℝ)-μ)-
        lin μ δ d s k+quad μ δ d s-extra μ m δ d s k
      e≤env μ C k*R^3 ∧ (H (μ+1) k*R≤1/2 → |e|≤env μ C k*R^3) := by
  obtain ⟨C,hC,ρ,hρ,HH⟩ := Disc2BBinomCellLAN.normalized_bounds (show 0<μ+1 by positivity)
  refine ⟨C,hC,min ρ (smallRadius μ),lt_min hρ (smallRadius_pos hμ),min_le_right _ _,?_⟩
  intro p Q hp hclose k hk R m δ d s e
  have hR : 0≤R := norm_nonneg _
  have hclose' := hclose.trans (min_le_right _ _)
  have hSmall := physical_near hμ hp.1 hclose'
  have hm : 0<m := hp.1.1
  have hR1 : R≤1 := hclose'.trans ((min_le_left _ _).trans (min_le_left _ _))
  have hRμ : R≤μ/2 := hclose'.trans ((min_le_left _ _).trans (min_le_right _ _))
  obtain ⟨hd,hd',hs⟩ := coord (μ:=μ) p
  have h₀ := HH m p.2.1 p.2.2 R hm hSmall.1 hp.1.2.1 hSmall.2.1 hp.1.2.2.1 hSmall.2.2.1
    hSmall.2.2.2 hR (hclose.trans (min_le_left _ _)) hd' hs k ((hp.2.1 k).mp hk)
  rw [← Disc2BBinomPoissonModel.normalized_rep hp hSmall.2.2.1 k] at h₀
  let A := log (cell Q k)-((k:ℝ)*log m-log (k.factorial:ℝ)-m)-
    (Disc2BBinomWeightTaylor.U m d s k-Disc2BBinomNormalizer.Amean m d s)-
    (Disc2BBinomWeightTaylor.V m d s k-Disc2BBinomNormalizer.Bmean m d s+(Disc2BBinomNormalizer.Amean m d s)^2/2)
  have he : e=A+(k:ℝ)*(log m-log μ-δ/μ+δ^2/(2*μ^2))+
      (d*δ^2/2-s*δ^2*C1 μ k+s*δ^3/3) := by
    have hB := Bmean_eq hm d s
    have hv : Disc2BBinomWeightTaylor.V m d s k-Disc2BBinomNormalizer.Bmean m d s+(Disc2BBinomNormalizer.Amean m d s)^2/2=
        (∑ i : Fin 5,vc m d s i*(S i.val k-Smean m i))-m^2*d^2/4-m^3*s^2/3 := by
      rw [show Disc2BBinomWeightTaylor.V m d s k-Disc2BBinomNormalizer.Bmean m d s+
        (Disc2BBinomNormalizer.Amean m d s)^2/2=
        Disc2BBinomWeightTaylor.V m d s k-(Disc2BBinomNormalizer.Bmean m d s-(Disc2BBinomNormalizer.Amean m d s)^2/2) by ring,hB,V_eq]
      simp_rw [mul_sub,Finset.sum_sub_distrib]
      ring
    unfold e A lin quad extra
    rw [hv,U_eq,Amean_eq hm]
    unfold C1 C2 C3 δ
    field_simp [hμ.ne']
    ring
  have hmean : |(k:ℝ)*(log m-log μ-δ/μ+δ^2/(2*μ^2))|≤2*k/μ^3*R^3 := by
    rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg k)]
    have H := Face.NBinom.mean_log_remainder hμ (hd.trans hRμ)
    have hδ : μ+δ=m := by unfold δ; ring
    rw [hδ] at H
    refine (mul_le_mul_of_nonneg_left H (Nat.cast_nonneg k)).trans ?_
    calc
      _≤(k:ℝ)*(2*R^3/μ^3) := by gcongr
      _=_ := by ring
  have hCubic : |d*δ^2/2-s*δ^2*C1 μ k+s*δ^3/3|≤((k:ℝ)+μ+1)*R^3 := by
    have h1 : |C1 μ k|≤(k:ℝ)+μ := by unfold C1; exact (abs_sub _ _).trans_eq (by rw [abs_of_nonneg (Nat.cast_nonneg k),abs_of_pos hμ])
    have hD4 : R^4≤R^3 := by nlinarith [mul_nonneg (pow_nonneg hR 3) (sub_nonneg.mpr hR1)]
    have H1 : |d*δ^2/2|≤R^3/2 := by
      simp only [abs_div,abs_mul,abs_pow,abs_of_pos (by norm_num : (0:ℝ)<2)]
      calc
        _≤R*R^2/2 := by gcongr
        _=_ := by ring
    have H2 : |s*δ^2*C1 μ k|≤((k:ℝ)+μ)*R^3 := by
      simp only [abs_mul,abs_pow]
      calc
        _≤R*R^2*((k:ℝ)+μ) := by gcongr
        _=_ := by ring
    have H3 : |s*δ^3/3|≤R^3/3 := by
      simp only [abs_div,abs_mul,abs_pow,abs_of_pos (by norm_num : (0:ℝ)<3)]
      calc
        _≤R*R^3/3 := by gcongr
        _≤_ := by linarith [hD4]
    have H := (abs_add_le (d*δ^2/2-s*δ^2*C1 μ k) (s*δ^3/3)).trans
      (add_le_add (abs_sub _ _) le_rfl)
    linarith only [H,H1,H2,H3,pow_nonneg hR 3]
  rw [he]
  constructor
  · have Hup : A≤(C+Disc2BBinomCellLAN.env (μ+1) k)*R^3 := h₀.1
    unfold env
    linarith only [Hup,(le_abs_self _).trans hmean,(le_abs_self _).trans hCubic]
  · intro hc
    have Habs : |A|≤(C+Disc2BBinomCellLAN.env (μ+1) k)*R^3 := h₀.2 hc
    have H := (abs_add_le (A+(k:ℝ)*(log m-log μ-δ/μ+δ^2/(2*μ^2))) (d*δ^2/2-s*δ^2*C1 μ k+s*δ^3/3)).trans
      (add_le_add (abs_add_le _ _) le_rfl)
    unfold env
    linarith only [H,Habs,hmean,hCubic]


noncomputable def K (B : ℝ) := (B+B^2)^2+(B+B^2)*B+B^2+(B+2)^2+(B+2)+1

theorem vc_bound {B m d s R : ℝ} (hm : 0<m) (hmB : m≤B) (hR : 0≤R)
    (hd : |d|≤R) (hs : |s|≤R) (i : Fin 5) : |vc m d s i|≤K B*R^2 := by
  have hB : 0<B := hm.trans_le hmB
  have hA : |m*d+m^2*s|≤(B+B^2)*R := by
    refine (abs_add_le _ _).trans ?_
    simp only [abs_mul,abs_of_pos hm,abs_of_nonneg (sq_nonneg m)]
    have H1 := mul_le_mul hmB hd (abs_nonneg _) hB.le
    have H2 := mul_le_mul (pow_le_pow_left₀ hm.le hmB 2) hs (abs_nonneg _) (sq_nonneg B)
    linarith only [H1,H2]
  have hB' : |m*s|≤B*R := by rw [abs_mul,abs_of_pos hm]; exact mul_le_mul hmB hs (abs_nonneg _) hB.le
  have hC : |d+(m+1)*s|≤(B+2)*R := by
    refine (abs_add_le _ _).trans ?_
    simp only [abs_mul,abs_of_pos (by positivity : 0<m+1)]
    have H := mul_le_mul (by linarith : m+1≤B+1) hs (abs_nonneg _) (by positivity)
    linarith only [H,hd]
  have hA2 := pow_le_pow_left₀ (abs_nonneg _) hA 2
  have hB2 := pow_le_pow_left₀ (abs_nonneg _) hB' 2
  have hC2 := pow_le_pow_left₀ (abs_nonneg _) hC 2
  rw [sq_abs,mul_pow] at hA2 hB2 hC2
  have hK1 : (B+B^2)^2/2≤K B := by unfold K; nlinarith [sq_nonneg (B+B^2),mul_nonneg (show 0≤B+B^2 by positivity) hB.le,sq_nonneg B,sq_nonneg (B+2)]
  have hK2 : (B+B^2)*B≤K B := by unfold K; nlinarith [sq_nonneg (B+B^2),sq_nonneg B,sq_nonneg (B+2)]
  have hK3 : (B^2+(B+2)^2)/2≤K B := by unfold K; nlinarith [sq_nonneg (B+B^2),mul_nonneg (show 0≤B+B^2 by positivity) hB.le,sq_nonneg B,sq_nonneg (B+2)]
  have hK4 : B+2≤K B := by unfold K; nlinarith [sq_nonneg (B+B^2),mul_nonneg (show 0≤B+B^2 by positivity) hB.le,sq_nonneg B,sq_nonneg (B+2)]
  have hK5 : (1:ℝ)/2≤K B := by unfold K; nlinarith [sq_nonneg (B+B^2),mul_nonneg (show 0≤B+B^2 by positivity) hB.le,sq_nonneg B,sq_nonneg (B+2)]
  fin_cases i
  · change |(m*d+m^2*s)^2/2|≤_
    rw [abs_of_nonneg (by positivity)]
    have H := mul_le_mul_of_nonneg_right hK1 (sq_nonneg R)
    linarith only [hA2,H]
  · change |-(m*d+m^2*s)*m*s|≤_
    rw [show -(m*d+m^2*s)*m*s= -((m*d+m^2*s)*(m*s)) by ring,abs_neg,abs_mul]
    exact (mul_le_mul hA hB' (abs_nonneg _) (by positivity)).trans (by
      have H := mul_le_mul_of_nonneg_right hK2 (sq_nonneg R)
      convert H using 1 <;> ring)
  · change |(m*s)^2/2-(d+(m+1)*s)^2/2|≤_
    have H := abs_sub ((m*s)^2/2) ((d+(m+1)*s)^2/2)
    rw [abs_of_nonneg (by positivity : 0≤(m*s)^2/2),abs_of_nonneg (by positivity : 0≤(d+(m+1)*s)^2/2)] at H
    have H' := mul_le_mul_of_nonneg_right hK3 (sq_nonneg R)
    linarith only [H,H',hB2,hC2]
  · change |(d+(m+1)*s)*s|≤_
    rw [abs_mul]
    exact (mul_le_mul hC hs (abs_nonneg _) (by positivity)).trans (by
      have H := mul_le_mul_of_nonneg_right hK4 (sq_nonneg R)
      convert H using 1 <;> ring)
  · change |-s^2/2|≤_
    rw [abs_div,abs_neg,abs_of_nonneg (sq_nonneg _),abs_of_pos (by norm_num : (0:ℝ)<2)]
    have H := pow_le_pow_left₀ (abs_nonneg _) hs 2
    rw [sq_abs] at H
    have H' := mul_le_mul_of_nonneg_right hK5 (sq_nonneg R)
    linarith only [H,H']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def loss {μ : ℝ} (s : IIDSample P (poissonMeasure μ.toNNReal))
    (n : ℕ) (w : Ω) (Q : ProbabilityMeasure ℕ) :=
  ∑ i∈Finset.range n,((s.obs i w:ℝ)*log μ-log ((s.obs i w).factorial:ℝ)-μ-log (cell Q (s.obs i w)))

noncomputable def extraError {μ : ℝ} (s : IIDSample P (poissonMeasure μ.toNNReal)) (n : ℕ) (w : Ω) (m : ℝ) :=
  (1/(2*μ^2)+1)*|empiricalMean s (C1 μ) n w|+|empiricalMean s (C2 μ) n w|+
    K (μ+1)*(∑ i : Fin 5,|empiricalMean s (S i.val) n w-Smean m i|)+
    |μ^2-m^2|/4+|μ^3-m^3|/3

theorem sum_extra_bound {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {n : ℕ} (hn : 0<n) (w : Ω) {m δ d t R : ℝ} (hm : 0<m) (hmB : m≤μ+1) (hR : 0≤R)
    (hδ : |δ|≤R) (hd : |d|≤R) (ht : |t|≤R) :
    |∑ j∈Finset.range n,extra μ m δ d t (s.obs j w)|≤(n:ℝ)*R^2*extraError s n w m := by
  let a := empiricalMean s (C1 μ) n w
  let b := empiricalMean s (C2 μ) n w
  let c (i : Fin 5) := empiricalMean s (S i.val) n w-Smean m i
  let eSum := -δ^2*a/(2*μ^2)-δ*d*a+δ*t*b+(∑ i : Fin 5,vc m d t i*c i)+
    (μ^2-m^2)*d^2/4+(μ^3-m^3)*t^2/3
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hsumS : (∑ j∈Finset.range n,∑ i : Fin 5,vc m d t i*(S i.val (s.obs j w)-Smean m i))=
      (n:ℝ)*∑ i : Fin 5,vc m d t i*c i := by
    rw [Finset.sum_comm,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    unfold c empiricalMean
    rw [smul_eq_mul]
    field_simp [hnR.ne'] <;> ring
  have he : (∑ j∈Finset.range n,extra μ m δ d t (s.obs j w))=(n:ℝ)*eSum := by
    unfold extra eSum a b
    simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,hsumS,← Finset.sum_mul,← Finset.mul_sum,← Finset.sum_div,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul,empiricalMean,smul_eq_mul]
    field_simp [hnR.ne',hμ.ne'] <;> ring
  have hδ2 := pow_le_pow_left₀ (abs_nonneg _) hδ 2
  have hd2 := pow_le_pow_left₀ (abs_nonneg _) hd 2
  have ht2 := pow_le_pow_left₀ (abs_nonneg _) ht 2
  have h1 : |-δ^2*a/(2*μ^2)|≤R^2*(|a|/(2*μ^2)) := by
    simp only [abs_div,abs_mul,abs_neg,abs_pow,abs_of_pos (by positivity : 0<2*μ^2)]
    calc
      _≤ R^2*|a|/(2*μ^2) := by gcongr
      _=_ := by ring
  have h2 : |-δ*d*a|≤R^2*|a| := by
    simp only [abs_mul,abs_neg]
    calc
      _≤R*R*|a| := by gcongr
      _=_ := by ring
  have h3 : |δ*t*b|≤R^2*|b| := by
    simp only [abs_mul]
    calc
      _≤R*R*|b| := by gcongr
      _=_ := by ring
  have h4 : |∑ i : Fin 5,vc m d t i*c i|≤R^2*K (μ+1)*(∑ i : Fin 5,|c i|) := by
    refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_right (by simpa [mul_comm] using vc_bound hm hmB hR hd ht i) (abs_nonneg _)
  have h5 : |(μ^2-m^2)*d^2/4|≤R^2*(|μ^2-m^2|/4) := by
    simp only [abs_div,abs_mul,abs_pow,abs_of_pos (by norm_num : (0:ℝ)<4)]
    calc
      _≤|μ^2-m^2| *R^2/4 := by gcongr
      _=_ := by ring
  have h6 : |(μ^3-m^3)*t^2/3|≤R^2*(|μ^3-m^3|/3) := by
    simp only [abs_div,abs_mul,abs_pow,abs_of_pos (by norm_num : (0:ℝ)<3)]
    calc
      _≤|μ^3-m^3| *R^2/3 := by gcongr
      _=_ := by ring
  have hE : |eSum|≤R^2*extraError s n w m := by
    unfold eSum
    have H := (abs_add_le (-δ^2*a/(2*μ^2)-δ*d*a+δ*t*b+(∑ i : Fin 5,vc m d t i*c i)+(μ^2-m^2)*d^2/4) ((μ^3-m^3)*t^2/3)).trans
      (add_le_add ((abs_add_le _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add
        ((abs_add_le _ _).trans (add_le_add (abs_sub _ _) le_rfl)) le_rfl)) le_rfl)) le_rfl)
    unfold extraError
    change _≤R^2*((1/(2*μ^2)+1)*|a|+|b|+K (μ+1)*(∑ i : Fin 5,|c i|)+|μ^2-m^2|/4+|μ^3-m^3|/3)
    rw [show -δ*d*a= -(δ*d*a) by ring,abs_neg] at h2
    refine H.trans ?_
    have HH := add_le_add (add_le_add (add_le_add (add_le_add (add_le_add h1 h2) h3) h4) h5) h6
    exact HH.trans_eq (by ring)
  rw [he,abs_mul,abs_of_pos hnR]
  exact (mul_le_mul_of_nonneg_left hE hnR.le).trans_eq (by ring)

theorem scaled_poly {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {n : ℕ} (hn : 0<n) (w : Ω) (p : Label) :
    let m := p.1
    let δ := m-μ
    let d := (effectiveChart m p.2.1 p.2.2).2.1
    let t := (effectiveChart m p.2.1 p.2.2).2.2
    ∑ i∈Finset.range n,(lin μ δ d t (s.obs i w)-quad μ δ d t)=
      -criterion (op (Jmat μ)) (normalizedScore s (score μ) n w) (X μ p n) := by
  intro m δ d t
  let h := X μ p n
  let S := scale n
  have hS : 0<S := scale_pos n
  have hS2 : S^2=(n:ℝ) := by unfold S; rw [scale_eq hn,sq_sqrt (by positivity)]
  have h0 : h 0=S*δ := rfl
  have h1 : h 1=S*d := by unfold h X effective truth d m S; simp
  have h2 : h 2=S*t := by unfold h X effective truth t m S; simp
  have hlin (k : ℕ) : lin μ δ d t k=S⁻¹*⟪score μ k,h⟫_ℝ := by
    rw [PiLp.inner_apply,Fin.sum_univ_succ,Fin.sum_univ_two]
    simp [score,lin,h0,h1,h2]
    field_simp [hS.ne',hμ.ne']
    ring
  simp_rw [hlin,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  change _ = -criterion (op (Jmat μ)) (normalizedScore s (score μ) n w) h
  rw [criterion,information_inner,normalizedScore,real_inner_smul_left,sum_inner,← scale_eq hn,h0,h1,h2]
  unfold quad
  rw [← hS2]
  ring



theorem sample_bounds {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal)) :
    ∃ C≥0,∃ ρ>0,ρ≤smallRadius μ ∧ ∀ n w,0<n → ∀ p Q,Represents p Q →
      ‖effective p-truth μ‖≤ρ → (∀ i∈Finset.range n,0<cell Q (s.obs i w)) →
      let R := ‖effective p-truth μ‖
      let h := X μ p n
      let q := criterion (op (Jmat μ)) (normalizedScore s (score μ) n w) h
      let e := extraError s n w p.1+R*empiricalMean s (env μ C) n w
      q-loss s n w Q≤‖h‖^2*e ∧
        ((∀ i∈Finset.range n,H (μ+1) (s.obs i w)*R≤1/2) → |loss s n w Q-q|≤‖h‖^2*e) := by
  obtain ⟨C,hC,ρ,hρ,hρ',HC⟩ := cell_bounds hμ
  refine ⟨C,hC,ρ,hρ,hρ',?_⟩
  intro n w hn p Q hp hnear hpos R h q e
  let m := p.1
  let δ := m-μ
  let d := (effectiveChart m p.2.1 p.2.2).2.1
  let t := (effectiveChart m p.2.1 p.2.2).2.2
  let A (k : ℕ) := log (cell Q k)-((k:ℝ)*log μ-log (k.factorial:ℝ)-μ)-
        lin μ δ d t k+quad μ δ d t-extra μ m δ d t k
  have Hcell (i : ℕ) (hi : i∈Finset.range n) := HC p Q hp hnear (s.obs i w) (hpos i hi)
  have hsum : ∑ i∈Finset.range n,A (s.obs i w)≤R^3*∑ i∈Finset.range n,env μ C (s.obs i w) := by
    rw [Finset.mul_sum]
    exact Finset.sum_le_sum (fun i hi ↦ (Hcell i hi).1.trans_eq (by ring))
  have habs (hc : ∀ i∈Finset.range n,H (μ+1) (s.obs i w)*R≤1/2) :
      |∑ i∈Finset.range n,A (s.obs i w)|≤R^3*∑ i∈Finset.range n,env μ C (s.obs i w) := by
    rw [Finset.mul_sum]
    exact (Finset.abs_sum_le_sum_abs _ _).trans
      (Finset.sum_le_sum (fun i hi ↦ ((Hcell i hi).2 (hc i hi)).trans_eq (by ring)))
  have Hpoly := scaled_poly hμ s hn w p
  have he : q-loss s n w Q=(∑ i∈Finset.range n,A (s.obs i w))+∑ i∈Finset.range n,extra μ m δ d t (s.obs i w) := by
    unfold A loss
    change (∑ i∈Finset.range n,(lin μ δ d t (s.obs i w)-quad μ δ d t))= -q at Hpoly
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib] at Hpoly ⊢
    linarith only [Hpoly]
  have hR : 0≤R := norm_nonneg _
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hsc := scale_pos n
  have hsc2 : (scale n)^2=(n:ℝ) := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have hnorm : ‖h‖^2=(n:ℝ)*R^2 := by
    unfold h X R
    rw [norm_smul,Real.norm_of_nonneg hsc.le,mul_pow,hsc2]
  have hM := (physical_near hμ hp.1 (hnear.trans hρ')).1
  obtain ⟨hd,hd',ht⟩ := coord (μ:=μ) p
  have Hextra := sum_extra_bound hμ s hn w (m:=m) (δ:=δ) (d:=d) (t:=t) (R:=R) hp.1.1 hM hR hd hd' ht
  have herr : ‖h‖^2*e=(n:ℝ)*R^2*extraError s n w m+R^3*∑ i∈Finset.range n,env μ C (s.obs i w) := by
    rw [hnorm]
    unfold e empiricalMean
    rw [smul_eq_mul]
    field_simp [hnR.ne']
    ring
  rw [herr]
  constructor
  · rw [he]
    linarith only [hsum,(le_abs_self _).trans Hextra]
  · intro hc
    rw [show loss s n w Q-q= -(q-loss s n w Q) by ring,abs_neg,he]
    exact (abs_add_le _ _).trans ((add_le_add (habs hc) Hextra).trans_eq (by ring))

theorem C1_integrable (μ : ℝ) : Integrable (C1 μ) (poissonMeasure μ.toNNReal) := by
  convert Face.NBinom.poly_integrable μ.toNNReal 0 0 0 1 (-μ) using 1
  ext k; unfold C1; ring

theorem C2_integrable (μ : ℝ) : Integrable (C2 μ) (poissonMeasure μ.toNNReal) := by
  convert Face.NBinom.poly_integrable μ.toNNReal 0 0 1 (-(2*μ+1)) (μ^2) using 1
  ext k; unfold C2; ring

theorem extraError_lln {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal)) :
    TendstoInMeasure P (fun n w ↦ extraError s n w μ) atTop (fun _ ↦ 0) := by
  have h1 := s.empiricalMean_tendsto_ae Measurable.of_discrete (C1_integrable μ)
  have h2 := s.empiricalMean_tendsto_ae Measurable.of_discrete (C2_integrable μ)
  have he1 := BetaBinomialPoissonEffective.C1_mean μ.toNNReal
  have he2 := BetaBinomialPoissonEffective.C2_mean μ.toNNReal
  rw [Real.coe_toNNReal _ hμ.le] at he1 he2
  rw [he1] at h1
  rw [he2] at h2
  have hS : ∀ i : Fin 5,∀ᵐ w ∂P,Tendsto (fun n ↦ empiricalMean s (S i.val) n w) atTop (𝓝 (Smean μ i)) := by
    intro i
    have hh := s.empiricalMean_tendsto_ae Measurable.of_discrete (S_integrable μ.toNNReal i)
    rwa [Smean_eq hμ i] at hh
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    have ha := Face.NBinom.empirical_aemeasurable s (C1 μ) n
    have hb := Face.NBinom.empirical_aemeasurable s (C2 μ) n
    have hc : AEMeasurable (fun w ↦ ∑ i : Fin 5,|empiricalMean s (S i.val) n w-Smean μ i|) P := by
      have H := Finset.aemeasurable_sum (s:=(Finset.univ:Finset (Fin 5))) (f:=fun i w ↦ |empiricalMean s (S i.val) n w-Smean μ i|) (fun i _ ↦
        continuous_abs.measurable.comp_aemeasurable ((Face.NBinom.empirical_aemeasurable s (S i.val) n).sub_const _))
      convert H using 1
      funext w
      rw [Finset.sum_apply]
    have ha' := continuous_abs.measurable.comp_aemeasurable ha
    have hb' := continuous_abs.measurable.comp_aemeasurable hb
    exact ((((ha'.const_mul _).add hb').add (hc.const_mul _)).add_const _ |>.add_const _).aestronglyMeasurable
  filter_upwards [h1,h2,ae_all_iff.mpr hS] with w hw1 hw2 hwS
  have hh : Tendsto (fun n ↦ ∑ i : Fin 5,|empiricalMean s (S i.val) n w-Smean μ i|) atTop (𝓝 0) := by
    have H := tendsto_finsetSum (s:=Finset.univ) (fun i (_:i∈(Finset.univ:Finset (Fin 5))) ↦ ((hwS i).sub_const (Smean μ i)).abs)
    simpa using H
  have H := ((((hw1.abs.const_mul (1/(2*μ^2)+1)).add hw2.abs).add (hh.const_mul (K (μ+1)))).const_add 0).const_add 0
  simpa [extraError,add_comm] using H

noncomputable def drift (μ m : ℝ) :=
  K (μ+1)*(∑ i : Fin 5,|Smean μ i-Smean m i|)+|μ^2-m^2|/4+|μ^3-m^3|/3

theorem drift_continuous (μ : ℝ) : Continuous (drift μ) := by
  unfold drift Smean
  simp [Fin.sum_univ_succ]
  fun_prop

theorem extra_drift {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal)) (n : ℕ) (w : Ω) (m : ℝ) :
    extraError s n w m≤extraError s n w μ+drift μ m := by
  have H : (∑ i : Fin 5,|empiricalMean s (S i.val) n w-Smean m i|)≤
      (∑ i : Fin 5,|empiricalMean s (S i.val) n w-Smean μ i|)+(∑ i : Fin 5,|Smean μ i-Smean m i|) := by
    rw [← Finset.sum_add_distrib]
    exact Finset.sum_le_sum fun i _ ↦ abs_sub_le _ _ _
  have hK : 0≤K (μ+1) := by unfold K; positivity
  have H' := mul_le_mul_of_nonneg_left H hK
  unfold extraError drift
  simp only [sub_self,abs_zero,zero_div,add_zero]
  linarith only [H']

theorem relative_event {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {ε : ℝ} (hε : 0<ε) :
    ∃ r>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ p Q,Represents p Q → ‖effective p-truth μ‖≤r →
      (∀ i∈Finset.range n,0<cell Q (s.obs i w)) →
      let R := ‖effective p-truth μ‖
      let h := X μ p n
      let q := criterion (op (Jmat μ)) (normalizedScore s (score μ) n w) h
      q-loss s n w Q≤ε*‖h‖^2 ∧
        ((∀ i∈Finset.range n,H (μ+1) (s.obs i w)*R≤1/2) → |loss s n w Q-q|≤ε*‖h‖^2) := by
  obtain ⟨C,hC,ρ,hρ,hρ',Hsample⟩ := sample_bounds hμ s
  let A (n : ℕ) := {w | ε/3≤‖extraError s n w μ-0‖}
  let Emean := ∫ k,env μ C k ∂poissonMeasure μ.toNNReal
  let B := |Emean|+1
  have hB : 0<B := by unfold B; positivity
  let T (n : ℕ) := {w | 1≤‖empiricalMean s (env μ C) n w-Emean‖}
  let G n := (A n∪T n)ᶜ
  have hA := tendstoInMeasure_iff_norm.mp (extraError_lln hμ s) (ε/3) (by positivity)
  have hE := tendstoInMeasure_of_tendsto_ae (fun n ↦ (Face.NBinom.empirical_aemeasurable s _ n).aestronglyMeasurable)
    (s.empiricalMean_tendsto_ae Measurable.of_discrete (env_integrable μ C))
  have hT := tendstoInMeasure_iff_norm.mp hE 1 one_pos
  have hd : drift μ μ=0 := by simp [drift]
  have HD : ContinuousAt (drift μ) μ := (drift_continuous μ).continuousAt
  obtain ⟨r₀,hr₀,Hdrift⟩ := Metric.tendsto_nhds_nhds.mp HD (ε/3) (by positivity)
  let r := min ρ (min (ε/(3*B)) (r₀/2))
  refine ⟨r,lt_min hρ (lt_min (by positivity) (half_pos hr₀)),G,?_,?_⟩
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using hA.add hT) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ ?_)
    unfold G
    rw [compl_compl]
    exact measure_union_le _ _
  intro n w hn hw p Q hp hr hpos R h q
  have hw' : w∉A n∪T n := hw
  simp only [A,T,mem_union,mem_setOf_eq,not_or,not_le,sub_zero,Real.norm_eq_abs] at hw'
  have H₁ : extraError s n w μ≤ε/3 := (le_abs_self _).trans hw'.1.le
  have H₂ : empiricalMean s (env μ C) n w≤B := by unfold B; linarith [(abs_lt.mp hw'.2).2,le_abs_self Emean]
  have hm := (coord (μ:=μ) p).1
  have hm' : |p.1-μ|<r₀ := hm.trans_lt (hr.trans_lt (by unfold r; linarith [min_le_right ρ (min (ε/(3*B)) (r₀/2)),min_le_right (ε/(3*B)) (r₀/2)]))
  have H₃ := Hdrift (show dist p.1 μ<r₀ by rwa [Real.dist_eq])
  rw [hd,Real.dist_eq,sub_zero] at H₃
  have H₄ := extra_drift hμ s n w p.1
  have hrB : R≤ε/(3*B) := hr.trans ((min_le_right _ _).trans (min_le_left _ _))
  have H₅ := mul_le_mul_of_nonneg_left H₂ (norm_nonneg (effective p-truth μ))
  have H₆ := (le_div_iff₀ (show 0<3*B by positivity)).mp hrB
  have Herr : extraError s n w p.1+R*empiricalMean s (env μ C) n w≤ε := by
    nlinarith only [H₁,H₃.le,le_abs_self (drift μ p.1),H₄,H₅,H₆]
  have H' := Hsample n w hn p Q hp (hr.trans (min_le_left _ _)) hpos
  have H'' := mul_le_mul_of_nonneg_left Herr (sq_nonneg ‖h‖)
  exact ⟨H'.1.trans (by simpa [mul_comm] using H''),fun hc ↦ (H'.2 hc).trans (by simpa [mul_comm] using H'')⟩


theorem effective_consistent {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→Label)
    (hz : ∀ n w,Represents (z n w) (fit n w) ∨ ¬good (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ effective (z n w)) (truth μ) := by
  have H := Disc2BBinomPoissonModel.effective_consistent (show 0<μ.toNNReal by positivity) s fit z hz hfit
  rw [Real.coe_toNNReal _ hμ.le] at H
  let f (x : ℝ×ℝ×ℝ) : E := WithLp.toLp 2 ![x.1,x.2.1,x.2.2]
  have hc : Continuous f := by
    unfold f
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
    apply continuous_pi
    intro i; fin_cases i <;> simp <;> fun_prop
  have := PoissonCornerCellConsistency.continuous_consistent hc.continuousAt H
  have he : f (μ,0,0)=truth μ := by
    unfold f truth
    simp
  rw [he] at this
  exact this

theorem max_positive {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {n : ℕ} {ω : Ω} {Q : ProbabilityMeasure ℕ}
    (hmax : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) model Q) :
    ∀ i∈Finset.range n,0<(Q:Measure ℕ).real {s.obs i ω} := by
  let T := Disc2HyperPoissonModel.truth μ.toNNReal
  have hT : T∈model := by
    exact ⟨_,Disc2BBinomPoissonModel.poisson_rep (by positivity)⟩
  have H := hmax hT
  change (∏ i : Fin n,(T:Measure ℕ).real {s.obs i ω})≤∏ i : Fin n,(Q:Measure ℕ).real {s.obs i ω} at H
  have hTpos (i : Fin n) : 0<(T:Measure ℕ).real {s.obs i ω} := by
    change 0<(poissonMeasure μ.toNNReal).real {s.obs i ω}
    rw [poissonMeasure_real_singleton]
    positivity
  have H' := (Finset.prod_pos (fun i (_:i∈(Finset.univ:Finset (Fin n))) ↦ hTpos i)).trans_le H
  intro i hi
  by_contra! hh
  let j : Fin n := ⟨i,Finset.mem_range.mp hi⟩
  have he : (Q:Measure ℕ).real {s.obs j ω}=0 := le_antisymm hh measureReal_nonneg
  rw [Finset.prod_eq_zero (Finset.mem_univ j) he] at H'
  exact (lt_irrefl _ H')

theorem loss_max {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {n : ℕ} {ω : Ω} {Q T : ProbabilityMeasure ℕ}
    (hmax : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) model Q)
    (hT : T∈model) (hpos : ∀ i∈Finset.range n,0<(T:Measure ℕ).real {s.obs i ω}) :
    loss s n ω Q≤loss s n ω T := by
  have H := hmax hT
  change (∏ i : Fin n,(T:Measure ℕ).real {s.obs i ω})≤∏ i : Fin n,(Q:Measure ℕ).real {s.obs i ω} at H
  rw [Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (T:Measure ℕ).real {s.obs i ω}),
      Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (Q:Measure ℕ).real {s.obs i ω})] at H
  have hlog := Real.log_le_log (Finset.prod_pos hpos) H
  rw [Real.log_prod (fun i hi ↦ (hpos i hi).ne'),
      Real.log_prod (fun i hi ↦ (max_positive hμ s hmax i hi).ne')] at hlog
  unfold loss cell
  simp only [Finset.sum_sub_distrib]
  linarith

theorem loss_nonpos {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {n : ℕ} {ω : Ω} {Q : ProbabilityMeasure ℕ}
    (hmax : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) model Q) :
    loss s n ω Q≤0 := by
  let T := Disc2HyperPoissonModel.truth μ.toNNReal
  have hT : T∈model := ⟨_,Disc2BBinomPoissonModel.poisson_rep (by positivity)⟩
  have hTpos (i : ℕ) : 0<(T:Measure ℕ).real {s.obs i ω} := by
    change 0<(poissonMeasure μ.toNNReal).real {s.obs i ω}
    rw [poissonMeasure_real_singleton]; positivity
  have H := loss_max hμ s hmax hT (fun i _ ↦ hTpos i)
  have h0 : loss s n ω T=0 := by
    unfold loss cell
    simp_rw [show ∀ k : ℕ,(k:ℝ)*log μ-log (k.factorial:ℝ)-μ=log ((poissonMeasure μ.toNNReal).real {k}) from fun k ↦ by
      have H := Disc2HyperPoissonRate.truth_log hμ k
      simpa [Face.NBinom.logDensity,Face.NBinom.truth] using H]
    change (∑ i∈Finset.range n,(log ((poissonMeasure μ.toNNReal).real {s.obs i ω})-
      log ((poissonMeasure μ.toNNReal).real {s.obs i ω})))=0
    simp
  simpa [h0] using H

theorem rootN_tight {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→Label)
    (hz : ∀ n w,Represents (z n w) (fit n w) ∨ ¬good (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    BoundedInProbability P (rootNError (fun n w ↦ effective (z n w)) (truth μ)) := by
  let κ := (matrixInformation (posDef hμ)).curvature
  have hκ : 0<κ := (matrixInformation (posDef hμ)).positive
  let U := normalizedScore s (score μ)
  let Y := rootNError (fun n w ↦ effective (z n w)) (truth μ)
  have ht := boundedInProbability_of_limit (score_clt hμ s)
  obtain ⟨r,hr,G,hG,hrel⟩ := relative_event hμ s (show 0<κ/4 by positivity)
  have hcons := tendstoInMeasure_iff_norm.mp (effective_consistent hμ s fit z hz hfit) r hr
  have hgood := Disc2BBinomPoissonModel.good_event (show 0<μ.toNNReal by positivity) s fit hfit
  let C (n : ℕ) := {w | r≤‖effective (z n w)-truth μ‖}
  let F (n : ℕ) := {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) model (fit n w)}
  let B (n : ℕ) := {w | ¬good (fit n w)}
  have hbad : Tendsto (fun n ↦ P (G n)ᶜ+P (C n)+(P (F n)+P (B n))) atTop (𝓝 0) := by
    simpa only [add_zero] using (hG.add hcons).add (hfit.add hgood)
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K,hK,hKt⟩ := ht (η/2) hη2
  refine ⟨4*K/κ,by positivity,?_⟩
  filter_upwards [hKt,hbad.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ)] with n htail hbad' hn
  let A := {w | K<‖U n w‖}
  have hU : P (A∪(((G n)ᶜ∪C n)∪(F n∪B n)))<η := by
    calc
      _≤P A+(P (G n)ᶜ+P (C n)+(P (F n)+P (B n))) :=
        (measure_union_le _ _).trans (add_le_add_right
          ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) (measure_union_le _ _))) _)
      _<η/2+η/2 := ENNReal.add_lt_add htail hbad'
      _=η := ENNReal.add_halves _
  refine (measure_mono (t:=A∪(((G n)ᶜ∪C n)∪(F n∪B n))) ?_).trans_lt hU
  intro w hw
  by_contra hnot
  simp only [mem_union,mem_compl_iff,not_or,not_not,A,C,F,B,mem_setOf_eq,not_lt,not_le] at hnot
  let p := z n w
  have he : X μ p n=Y n w := by unfold X Y rootNError; rw [scale_eq hn]
  have H := (hrel n w hn hnot.2.1.1 p (fit n w) ((hz n w).resolve_right (not_not_intro hnot.2.2.2))
    hnot.2.1.2.le (max_positive hμ s hnot.2.2.1)).1
  rw [he] at H
  have hmax := loss_nonpos hμ s hnot.2.2.1
  have hquad := (matrixInformation (posDef hμ)).lower (Y n w)
  have hlin := (real_inner_le_norm (U n w) (Y n w)).trans
    (mul_le_mul_of_nonneg_right hnot.1 (norm_nonneg _))
  have hpos : 0<‖Y n w‖ := (show 0≤4*K/κ by positivity).trans_lt hw
  have H' := mul_lt_mul_of_pos_right ((div_lt_iff₀ hκ).mp hw) hpos
  change κ*‖Y n w‖^2≤_ at hquad
  unfold criterion at H
  change ⟪op (Jmat μ) (Y n w),Y n w⟫_ℝ/2-⟪U n w,Y n w⟫_ℝ-loss s n w (fit n w)≤_ at H
  nlinarith only [hmax,hquad,hlin,H,H']



#print axioms rootN_tight
#print axioms relative_event
#print axioms sum_extra_bound
#print axioms scaled_poly
#print axioms cell_bounds
end Asymptotics.Disc2BBinomRate
end
