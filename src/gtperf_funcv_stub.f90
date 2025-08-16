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
    fvec(:) = 0.0_C_DOUBLE
  end subroutine funcv_user
end module gtperf_funcv_user_mod

