! AUTO-GENERATED FILE — DO NOT EDIT BY HAND
! User equations (funcv_user)
module gtperf_funcv_user_mod
  use, intrinsic :: iso_c_binding, only: C_INT, C_DOUBLE
  implicit none
  private
  public :: funcv_user
contains
  subroutine funcv_user(n, x, fvec)
    integer(C_INT), intent(in) :: n
    real(C_DOUBLE), intent(in) :: x(n)
    real(C_DOUBLE)             :: fvec(n)
    ! Independent variables (registry order)
    !   1: PR_COMP
    !   2: PWR_SUPP_HP
    !   3: W7

    ! Stations used by expressions
    real(C_DOUBLE) :: COMP_out1(17)
    real(C_DOUBLE) :: NZ_in1(17)
    
    COMP_out1 = 0.0_C_DOUBLE
    NZ_in1 = 0.0_C_DOUBLE

    fvec(:) = 0.0_C_DOUBLE

    ! --- Minimal component models (no native calls) ---
    real(C_DOUBLE) :: cp_air, gamma_air
    cp_air   = 1006.0_C_DOUBLE
    gamma_air = 1.4_C_DOUBLE

    ! COMP.in1 seeds
    COMP_in1(1) = 10.0_C_DOUBLE
    COMP_in1(2) = 288.15_C_DOUBLE
    COMP_in1(4) = 101325.0_C_DOUBLE
    COMP_in1(16) = 0.0_C_DOUBLE
    COMP_in1(17) = 0.0_C_DOUBLE

    ! COMP: CompressorDP minimal model
    COMP_out1(1) = COMP_in1(1)
    COMP_out1(2) = COMP_in1(2) * ( 1.0_C_DOUBLE + ( x(1)**((gamma_air-1.0_C_DOUBLE)/gamma_air) - 1.0_C_DOUBLE ) / (0.85_C_DOUBLE) )
    COMP_out1(4) = COMP_in1(4) * (x(1))
    COMP_out1(16) = COMP_in1(16)
    COMP_out1(17) = COMP_in1(17)
    COMP_pwr_dmd = COMP_in1(1) * cp_air * COMP_in1(2) * (( x(1)**((gamma_air-1.0_C_DOUBLE)/gamma_air) - 1.0_C_DOUBLE)/(0.85_C_DOUBLE))

    ! NZ.in1 seeds
    NZ_in1(2) = COMP_out1(2)
    NZ_in1(4) = COMP_out1(4)
    NZ_in1(16) = COMP_out1(16)
    NZ_in1(17) = COMP_out1(17)

    ! NZ: CDNozzleDP minimal model (mass pass-through)
    NZ_in1(1) = x(3)
    NZ_out1(1) = NZ_in1(1)
    NZ_out1(16) = NZ_in1(16)
    NZ_out1(17) = NZ_in1(17)

    ! --- Residual equations ---
    if (1 <= n) fvec(1) = ((x(2)) - (COMP_pwr_dmd + COMP_pwr_dmd))
    if (2 <= n) fvec(2) = flowmatch(COMP_out1, NZ_in1)
    if (3 <= n) fvec(3) = (x(1) - 1.60_C_DOUBLE)/(1e-3_C_DOUBLE)
  end subroutine funcv_user
end module gtperf_funcv_user_mod
