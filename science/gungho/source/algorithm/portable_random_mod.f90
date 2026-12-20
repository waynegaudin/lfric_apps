!-----------------------------------------------------------------------------
! The file LICENCE, distributed with this code, contains details of the terms
! under which the code may be used.
!-----------------------------------------------------------------------------
!> @brief Random numbers that are the same with every compiler.
!> @details The intrinsics random_number and random_seed use a different
!>          generator, and a different seed size, in each compiler. This module
!>          has the same interface but always uses MRG31k3p (P. L'Ecuyer and
!>          R. Touzin, Proc. 2000 Winter Simulation Conference, 683-689;
!>          period about 2**185). All arithmetic is on integers below 2**55, so
!>          nothing overflows or depends on rounding.
!>          Not thread safe: call it outside OpenMP parallel regions.
module portable_random_mod

  use, intrinsic :: iso_fortran_env, only : int64, real64
  use constants_mod,                 only : i_def, r_def

  implicit none

  private
  public :: portable_random_number, portable_random_seed

  !> Number of integers in the seed
  integer(i_def), parameter :: seed_size = 6

  ! Moduli and multipliers of the two component generators
  integer(int64), parameter :: m1  = 2147483647_int64
  integer(int64), parameter :: m2  = 2147462579_int64
  integer(int64), parameter :: a12 = 4194304_int64   ! 2**22
  integer(int64), parameter :: a13 = 129_int64       ! 2**7 + 1
  integer(int64), parameter :: a21 = 32768_int64     ! 2**15
  integer(int64), parameter :: a23 = 32769_int64     ! 2**15 + 1

  !> 2**(-31), exact in floating point
  real(real64), parameter :: scaling = 1.0_real64 / 2147483648.0_real64

  integer(int64), parameter :: default_state(3) = 12345_int64

  ! Last three values of each component, newest first
  integer(int64) :: x(3) = default_state
  integer(int64) :: y(3) = default_state

contains

  !> @brief Fill an array with random numbers, uniform between 0 and 1
  !> @param[out] harvest Random numbers (never exactly 0 or 1)
  subroutine portable_random_number( harvest )

    implicit none

    real(r_def), intent(out) :: harvest(:)

    integer(int64) :: x_new, y_new, z
    integer        :: i

    do i = 1, size(harvest)
      x_new = mod( a12 * x(2) + a13 * x(3), m1 )
      y_new = mod( a21 * y(1) + a23 * y(3), m2 )
      x(3) = x(2)
      x(2) = x(1)
      x(1) = x_new
      y(3) = y(2)
      y(2) = y(1)
      y(1) = y_new
      z = x_new - y_new
      if ( z <= 0_int64 ) z = z + m1
      harvest(i) = real( real( z, real64 ) * scaling, r_def )
    end do

  end subroutine portable_random_number

  !> @brief Get the size of the seed, set the seed or get the current state
  !> @param[out] size Number of integers in the seed
  !> @param[in]  put  New seed
  !> @param[out] get  Current state: putting it back continues the sequence
  subroutine portable_random_seed( size, put, get )

    implicit none

    integer(i_def), optional, intent(out) :: size
    integer(i_def), optional, intent(in)  :: put(:)
    integer(i_def), optional, intent(out) :: get(:)

    if ( present(size) ) size = seed_size

    if ( present(put) ) then
      x = modulo( int( put(1:3), int64 ), m1 )
      y = modulo( int( put(4:6), int64 ), m2 )
      ! All zeros would give nothing but zeros
      if ( all( x == 0_int64 ) ) x = default_state
      if ( all( y == 0_int64 ) ) y = default_state
    end if

    if ( present(get) ) then
      get(1:3) = int( x, i_def )
      get(4:6) = int( y, i_def )
    end if

  end subroutine portable_random_seed

end module portable_random_mod
