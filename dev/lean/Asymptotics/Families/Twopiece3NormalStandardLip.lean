module
public import Asymptotics.Families.Twopiece3NormalMovingArg
public import Asymptotics.Families.Twopiece3StudentPartials
public import Asymptotics.Families.Twopiece2NormalSeam

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Twopiece3NormalStandardLip
open SkewStudentNormalCDF Twopiece3StudentMills Twopiece3StudentPartials Twopiece3NormalMovingArg
open Twopiece2NormalSeam

theorem shape_arg_mem {t : ℝ} (ht : t∈Icc (0:ℝ) (1/32)) :
    t/(1+t)∈Icc (0:ℝ) (1/32) := by
  have ht0 : 0≤t := ht.1
  exact ⟨by positivity,(div_le_self ht0 (by linarith)).trans ht.2⟩

theorem shape_arg_lip {t s : ℝ} (ht : 0≤t) (hs : 0≤s) :
    |t/(1+t)-s/(1+s)|≤|t-s| := by
  have ht' : 0<1+t := by positivity
  have hs' : 0<1+s := by positivity
  rw [show t/(1+t)-s/(1+s)=(t-s)/((1+t)*(1+s)) by field_simp [ht'.ne',hs'.ne']; ring,
    abs_div,abs_of_pos (mul_pos ht' hs')]
  exact (div_le_iff₀ (mul_pos ht' hs')).2
    (le_mul_of_one_le_right (abs_nonneg _) (one_le_mul_of_one_le_of_one_le (by linarith) (by linarith)))

theorem extension_decomp {t : ℝ} (ht : t∈Icc (0:ℝ) (1/32)) (a z : ℝ) :
    extension (t,(a,z))=kernelLog t z+log 2+cdfLog (t/(1+t)) (movingArg a z t) := by
  have hpos : 0<ordinaryCDFExt (t/(1+t)) (movingArg a z t) :=
    (mills_linear ⟨(shape_arg_mem ht).1,(shape_arg_mem ht).2.trans (by norm_num)⟩ _).1
  unfold extension kernelLog cdfLog movingCDFExt
  dsimp only
  rw [log_mul (show kernelExt t z≠0 from (exp_pos _).ne') (mul_pos (by norm_num) hpos).ne',log_mul (by norm_num : (2:ℝ)≠0) hpos.ne']
  ring

/-- Actual joint standardized log likelihood has an integrable
polynomial Lipschitz envelope uniform through the normal seam. -/
theorem extension_lipschitz {A : ℝ} (hA : 1≤A) :
    ∃ C≥0,∀ Z≥1,∀ t∈Icc (0:ℝ) (1/32),∀ s∈Icc (0:ℝ) (1/32),
      ∀ a b x y : ℝ, |a|≤A → |b|≤A → |x|≤Z → |y|≤Z →
      |extension (t,(a,x))-extension (s,(b,y))|≤
        C*(1+Z^2)^12*(|t-s|+|a-b|+|x-y|) := by
  obtain ⟨L,hL,hLip⟩ := shape_lipschitz
  let C := L+2+L*(1+4*A^2)^12+10*A*exp 3*(1+2*A)
  have hA0 : 0≤A := zero_le_one.trans hA
  refine ⟨C,by dsimp [C]; positivity,fun Z hZ t ht s hs a b x y ha hb hx hy ↦ ?_⟩
  have hZ0 : 0≤Z := zero_le_one.trans hZ
  let W := 1+Z^2
  have hW : 1≤W := by dsimp [W]; linarith only [sq_nonneg Z]
  have hW0 : 0≤W := zero_le_one.trans hW
  let T := |t-s|+|a-b|+|x-y|
  have hT : 0≤T := by dsimp [T]; positivity
  have hts : |t-s|≤T := by dsimp [T]; linarith [abs_nonneg (a-b),abs_nonneg (x-y)]
  have hxy : |x-y|≤T := by dsimp [T]; linarith [abs_nonneg (a-b),abs_nonneg (t-s)]
  have ht1 : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  have hs1 : s∈Icc (0:ℝ) 1 := ⟨hs.1,hs.2.trans (by norm_num)⟩
  let u := movingArg a x t
  let v := movingArg b y s
  have hu : |u|≤2*A*Z := movingArg_abs ht1 ha hx
  have hv : |v|≤2*A*Z := movingArg_abs hs1 hb hy
  have huv : |u-v|≤10*A*W^2*T := movingArg_lipschitz hA hZ ht1 hs1 ha hb hx hy
  have hx2 : x^2≤Z^2 := by have h := pow_le_pow_left₀ (abs_nonneg x) hx 2; simpa [sq_abs] using h
  have hK1 : |kernelLog t x-kernelLog s x|≤L*W^12*T := by
    refine ((hLip t ht s hs x).1).trans ?_
    exact mul_le_mul (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) (by dsimp [W]; linarith only [hx2]) 12) hL)
      hts (abs_nonneg _) (by positivity)
  have hK2 : |kernelLog s x-kernelLog s y|≤2*W^12*T := by
    refine (observation_lipschitz hs1 hZ0 hx hy).1.trans ?_
    have hZW : Z≤W^12 := (show Z≤W by dsimp [W]; nlinarith only [sq_nonneg (Z-1),sq_nonneg Z]).trans
      (le_self_pow₀ hW (by norm_num : (12:ℕ)≠0))
    exact mul_le_mul (mul_le_mul_of_nonneg_left hZW (by norm_num : (0:ℝ)≤2)) hxy (abs_nonneg _) (by positivity)
  have hK : |kernelLog t x-kernelLog s y|≤(L+2)*W^12*T := by
    refine (abs_sub_le _ (kernelLog s x) _).trans ?_
    calc
      _ ≤ L*W^12*T+2*W^12*T := add_le_add hK1 hK2
      _ = _ := by rw [add_mul,add_mul]
  have hu2 : u^2≤(2*A*Z)^2 := by
    have h := pow_le_pow_left₀ (abs_nonneg u) hu 2
    rwa [sq_abs] at h
  have hU : 1+u^2≤(1+4*A^2)*W := by
    dsimp [W]
    nlinarith only [hu2,sq_nonneg A,sq_nonneg Z]
  let p := t/(1+t)
  let q := s/(1+s)
  have hp : p∈Icc (0:ℝ) (1/32) := shape_arg_mem ht
  have hq : q∈Icc (0:ℝ) (1/32) := shape_arg_mem hs
  have hpq : |p-q|≤T := (shape_arg_lip ht.1 hs.1).trans hts
  have hC1 : |cdfLog p u-cdfLog q u|≤L*(1+4*A^2)^12*W^12*T := by
    refine (hLip p hp q hq u).2.trans ?_
    have h := pow_le_pow_left₀ (by positivity : 0≤1+u^2) hU 12
    rw [mul_pow] at h
    exact (mul_le_mul (mul_le_mul_of_nonneg_left h hL) hpq (abs_nonneg _) (by positivity)).trans_eq
      (by ac_rfl)
  have hC2 : |cdfLog q u-cdfLog q v|≤10*A*exp 3*(1+2*A)*W^12*T := by
    refine (observation_lipschitz ⟨hq.1,hq.2.trans (by norm_num)⟩ (by positivity : 0≤2*A*Z) hu hv).2.trans ?_
    have h1 : 1+2*A*Z≤(1+2*A)*W := by
      have hZW : Z≤W := by dsimp [W]; nlinarith only [sq_nonneg (Z-1),sq_nonneg Z]
      nlinarith only [hW,mul_le_mul_of_nonneg_left hZW (show 0≤2*A by positivity)]
    have h2 := mul_le_mul (mul_le_mul_of_nonneg_left h1 (exp_pos 3).le) huv (abs_nonneg _) (by positivity)
    have h3 : W^3≤W^12 := pow_le_pow_right₀ hW (by norm_num)
    have h4 := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left h3 (show 0≤10*A*exp 3*(1+2*A) by positivity)) hT
    calc
      _ ≤ _ := h2
      _ = (10*A*exp 3*(1+2*A))*W^3*T := by ring
      _ ≤ _ := h4
  have hcdf : |cdfLog p u-cdfLog q v|≤(L*(1+4*A^2)^12+10*A*exp 3*(1+2*A))*W^12*T := by
    refine (abs_sub_le _ (cdfLog q u) _).trans ?_
    calc
      _ ≤ L*(1+4*A^2)^12*W^12*T+10*A*exp 3*(1+2*A)*W^12*T := add_le_add hC1 hC2
      _ = _ := by rw [add_mul,add_mul]
  rw [extension_decomp ht,extension_decomp hs]
  change |kernelLog t x+log 2+cdfLog p u-(kernelLog s y+log 2+cdfLog q v)|≤C*W^12*T
  rw [show kernelLog t x+log 2+cdfLog p u-(kernelLog s y+log 2+cdfLog q v)=
      (kernelLog t x-kernelLog s y)+(cdfLog p u-cdfLog q v) by ring]
  refine (abs_add_le _ _).trans ?_
  calc
    _ ≤ (L+2)*W^12*T+(L*(1+4*A^2)^12+10*A*exp 3*(1+2*A))*W^12*T := add_le_add hK hcdf
    _ = C*W^12*T := by
      rw [← add_mul,← add_mul]
      congr 2
      dsimp [C]
      rw [add_assoc (L+2)]

#print axioms extension_lipschitz
end Asymptotics.Twopiece3NormalStandardLip
