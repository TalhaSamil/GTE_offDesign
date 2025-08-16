module gtperf_funcv_dispatch
  use, intrinsic :: iso_c_binding
  implicit none
  private
! Phase 4 session said that erasing the bind in the below line may be considered. But it is optional. I want to keep it as is.
  integer(C_INT), bind(C, name="current_system_id") :: current_system_id = 0
  public :: current_system_id
  public :: set_system_id_c, set_funcv_c, get_last_error_c, broydn_c, funcv_eval_c

  interface
     subroutine BROYDN(x, n, check)
       use, intrinsic :: iso_c_binding
       integer(C_INT) :: n, check
       real(C_DOUBLE) :: x(n)
     end subroutine BROYDN
  end interface

  abstract interface
     subroutine funcv_sig(n, x, fvec) bind(C)
       use, intrinsic :: iso_c_binding
       integer(C_INT), value :: n
       real(C_DOUBLE) :: x(*), fvec(*)
     end subroutine funcv_sig
  end interface

  procedure(funcv_sig), pointer, public :: current_funcv => null()

contains

  subroutine set_system_id_c(id) bind(C, name="set_system_id_c")
    use, intrinsic :: iso_c_binding
    integer(C_INT), value :: id
    current_system_id = id
  end subroutine set_system_id_c

  subroutine set_funcv_c(fp) bind(C, name="set_funcv_c")
    use, intrinsic :: iso_c_binding
    type(C_FUNPTR), value :: fp
    if (c_associated(fp)) then
       call c_f_procpointer(fp, current_funcv)
    else
       nullify(current_funcv)
    end if
  end subroutine set_funcv_c

  integer(C_INT) function get_last_error_c() bind(C, name="get_last_error_c")
    use, intrinsic :: iso_c_binding
    get_last_error_c = 0_C_INT
  end function get_last_error_c

  integer(C_INT) function broydn_c(x, n, check) bind(C, name="broydn_c")
    use, intrinsic :: iso_c_binding
    integer(C_INT), value :: n
    real(C_DOUBLE) :: x(*)     ! in/out
    integer(C_INT) :: check    ! out
    integer(C_INT) :: n_local
    n_local = n
    call BROYDN(x, n_local, check)
    broydn_c = 0_C_INT
  end function broydn_c

  ! Dev helper: call current FUNCV once (no solver)
  integer(C_INT) function funcv_eval_c(n, x, fvec) bind(C, name="funcv_eval_c")
    use, intrinsic :: iso_c_binding
    integer(C_INT), value :: n
    real(C_DOUBLE) :: x(*), fvec(*)
    call FUNCV(n, x, fvec)
    funcv_eval_c = 0_C_INT
  end function funcv_eval_c

  subroutine FUNCV(n, x, fvec)
    use, intrinsic :: iso_c_binding
    use gtperf_funcv_user_mod, only: funcv_user 
    integer(C_INT), intent(in) :: n
    real(C_DOUBLE), intent(in)  :: x(n)
    real(C_DOUBLE), intent(out) :: fvec(n)

    select case (current_system_id)
    case (1_C_INT)
       call funcv_cycle_default(n, x, fvec); return
    case (2_C_INT)
      call funcv_mixer_local(n, x, fvec); return
    case (10_C_INT)
      call funcv_user(n, x, fvec); return
    end select

    if (associated(current_funcv)) then
       call current_funcv(n, x, fvec)
    else
       fvec = 0.0_C_DOUBLE
    end if
  end subroutine FUNCV

  subroutine funcv_cycle_default(n, x, fvec)
    use, intrinsic :: iso_c_binding
    integer(C_INT), intent(in) :: n
    real(C_DOUBLE), intent(in)  :: x(n)
    real(C_DOUBLE), intent(out) :: fvec(n)
    fvec = 0.0_C_DOUBLE
  end subroutine funcv_cycle_default

  subroutine funcv_mixer_local(n, x, fvec)
    use, intrinsic :: iso_c_binding
    integer(C_INT), intent(in) :: n
    real(C_DOUBLE), intent(in)  :: x(n)
    real(C_DOUBLE), intent(out) :: fvec(n)
    fvec = x - 1.0_C_DOUBLE
  end subroutine funcv_mixer_local

end module gtperf_funcv_dispatch

