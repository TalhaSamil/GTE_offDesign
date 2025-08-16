module gtperf_intrinsics
  use iso_c_binding
  implicit none
  private
  public :: mbalance, shaft_sum
contains

  pure function mbalance(wa, wb) result(r)
    real(C_DOUBLE), intent(in) :: wa, wb
    real(C_DOUBLE) :: r
    r = wa - wb
  end function mbalance

  pure function shaft_sum(p_sup, p_dmd) result(r)
    real(C_DOUBLE), intent(in) :: p_sup(:), p_dmd(:)
    real(C_DOUBLE) :: r
    r = sum(p_sup) - sum(p_dmd)
  end function shaft_sum

end module gtperf_intrinsics

