!> Forward-mode automatic differentiation with dual numbers.
!>
!> A value of type ad carries two numbers:
!>   v   the value of a quantity,
!>   dv  its derivative with respect to one chosen input variable.
!> Every overloaded operator and intrinsic function below computes the value
!> and, alongside it, applies the matching differentiation rule to dv.
!>
!> Usage:
!>   x = variable(2.0_dp)   ! input variable:  v = 2, dv = 1
!>   c = constant(3.0_dp)   ! fixed number:    v = 3, dv = 0
!>   y = x**2 + c/x         ! y%v = f(2), y%dv = f'(2)
module autoderiv
    use, intrinsic :: iso_fortran_env, only: dp => real64
    implicit none
    private

    public :: dp, ad, variable, constant
    public :: operator(+), operator(-), operator(*), operator(/), operator(**)
    public :: assignment(=)
    public :: exp, log, sqrt, sin, cos, tan

    !> Dual number: value and derivative.
    type :: ad
        real(dp) :: v = 0.0_dp   !! value
        real(dp) :: dv = 0.0_dp  !! derivative with respect to the input variable
    end type ad

    interface operator(+)
        module procedure plus_ad, add_ad_ad, add_ad_real, add_real_ad
    end interface operator(+)

    interface operator(-)
        module procedure minus_ad, sub_ad_ad, sub_ad_real, sub_real_ad
    end interface operator(-)

    interface operator(*)
        module procedure mul_ad_ad, mul_ad_real, mul_real_ad
    end interface operator(*)

    interface operator(/)
        module procedure div_ad_ad, div_ad_real, div_real_ad
    end interface operator(/)

    interface operator(**)
        module procedure pow_ad_ad, pow_ad_real, pow_ad_int, pow_real_ad
    end interface operator(**)

    !> Assigning a plain number to an ad variable makes it a constant (dv = 0).
    interface assignment(=)
        module procedure assign_real
    end interface assignment(=)

    interface exp
        module procedure exp_ad
    end interface exp

    interface log
        module procedure log_ad
    end interface log

    interface sqrt
        module procedure sqrt_ad
    end interface sqrt

    interface sin
        module procedure sin_ad
    end interface sin

    interface cos
        module procedure cos_ad
    end interface cos

    interface tan
        module procedure tan_ad
    end interface tan

contains

    ! ------------------------------------------------------------------
    ! Constructors
    ! ------------------------------------------------------------------

    !> Input variable: derivative seeded with 1 (d x / d x = 1).
    elemental function variable(x) result(z)
        real(dp), intent(in) :: x
        type(ad) :: z
        z = ad(x, 1.0_dp)
    end function variable

    !> Constant: derivative 0.
    elemental function constant(c) result(z)
        real(dp), intent(in) :: c
        type(ad) :: z
        z = ad(c, 0.0_dp)
    end function constant

    elemental subroutine assign_real(z, c)
        type(ad), intent(out) :: z
        real(dp), intent(in) :: c
        z = ad(c, 0.0_dp)
    end subroutine assign_real

    ! ------------------------------------------------------------------
    ! Addition and subtraction: (u +- w)' = u' +- w'
    ! ------------------------------------------------------------------

    elemental function plus_ad(u) result(z)
        type(ad), intent(in) :: u
        type(ad) :: z
        z = u
    end function plus_ad

    elemental function add_ad_ad(u, w) result(z)
        type(ad), intent(in) :: u, w
        type(ad) :: z
        z = ad(u%v + w%v, u%dv + w%dv)
    end function add_ad_ad

    elemental function add_ad_real(u, c) result(z)
        type(ad), intent(in) :: u
        real(dp), intent(in) :: c
        type(ad) :: z
        z = ad(u%v + c, u%dv)
    end function add_ad_real

    elemental function add_real_ad(c, u) result(z)
        real(dp), intent(in) :: c
        type(ad), intent(in) :: u
        type(ad) :: z
        z = ad(c + u%v, u%dv)
    end function add_real_ad

    elemental function minus_ad(u) result(z)
        type(ad), intent(in) :: u
        type(ad) :: z
        z = ad(-u%v, -u%dv)
    end function minus_ad

    elemental function sub_ad_ad(u, w) result(z)
        type(ad), intent(in) :: u, w
        type(ad) :: z
        z = ad(u%v - w%v, u%dv - w%dv)
    end function sub_ad_ad

    elemental function sub_ad_real(u, c) result(z)
        type(ad), intent(in) :: u
        real(dp), intent(in) :: c
        type(ad) :: z
        z = ad(u%v - c, u%dv)
    end function sub_ad_real

    elemental function sub_real_ad(c, u) result(z)
        real(dp), intent(in) :: c
        type(ad), intent(in) :: u
        type(ad) :: z
        z = ad(c - u%v, -u%dv)
    end function sub_real_ad

    ! ------------------------------------------------------------------
    ! Multiplication: (u w)' = u' w + u w'
    ! ------------------------------------------------------------------

    elemental function mul_ad_ad(u, w) result(z)
        type(ad), intent(in) :: u, w
        type(ad) :: z
        z = ad(u%v*w%v, u%dv*w%v + u%v*w%dv)
    end function mul_ad_ad

    elemental function mul_ad_real(u, c) result(z)
        type(ad), intent(in) :: u
        real(dp), intent(in) :: c
        type(ad) :: z
        z = ad(u%v*c, u%dv*c)
    end function mul_ad_real

    elemental function mul_real_ad(c, u) result(z)
        real(dp), intent(in) :: c
        type(ad), intent(in) :: u
        type(ad) :: z
        z = ad(c*u%v, c*u%dv)
    end function mul_real_ad

    ! ------------------------------------------------------------------
    ! Division: (u / w)' = (u' w - u w') / w**2
    ! ------------------------------------------------------------------

    elemental function div_ad_ad(u, w) result(z)
        type(ad), intent(in) :: u, w
        type(ad) :: z
        z = ad(u%v/w%v, (u%dv*w%v - u%v*w%dv)/w%v**2)
    end function div_ad_ad

    elemental function div_ad_real(u, c) result(z)
        type(ad), intent(in) :: u
        real(dp), intent(in) :: c
        type(ad) :: z
        z = ad(u%v/c, u%dv/c)
    end function div_ad_real

    elemental function div_real_ad(c, w) result(z)
        real(dp), intent(in) :: c
        type(ad), intent(in) :: w
        type(ad) :: z
        z = ad(c/w%v, -c*w%dv/w%v**2)
    end function div_real_ad

    ! ------------------------------------------------------------------
    ! Powers
    ! ------------------------------------------------------------------

    !> (u**w)' = u**w * (w' log(u) + w u'/u), valid for u > 0.
    elemental function pow_ad_ad(u, w) result(z)
        type(ad), intent(in) :: u, w
        type(ad) :: z
        real(dp) :: p
        p = u%v**w%v
        z = ad(p, p*(w%dv*log(u%v) + w%v*u%dv/u%v))
    end function pow_ad_ad

    !> (u**c)' = c u**(c-1) u'
    elemental function pow_ad_real(u, c) result(z)
        type(ad), intent(in) :: u
        real(dp), intent(in) :: c
        type(ad) :: z
        z = ad(u%v**c, c*u%v**(c - 1.0_dp)*u%dv)
    end function pow_ad_real

    !> (u**n)' = n u**(n-1) u', so x**2 can be written with an integer exponent.
    elemental function pow_ad_int(u, n) result(z)
        type(ad), intent(in) :: u
        integer, intent(in) :: n
        type(ad) :: z
        if (n == 0) then
            z = ad(1.0_dp, 0.0_dp)
        else
            z = ad(u%v**n, real(n, dp)*u%v**(n - 1)*u%dv)
        end if
    end function pow_ad_int

    !> (c**w)' = c**w log(c) w', valid for c > 0.
    elemental function pow_real_ad(c, w) result(z)
        real(dp), intent(in) :: c
        type(ad), intent(in) :: w
        type(ad) :: z
        real(dp) :: p
        p = c**w%v
        z = ad(p, p*log(c)*w%dv)
    end function pow_real_ad

    ! ------------------------------------------------------------------
    ! Elementary functions (chain rule: f(u)' = f'(u) u')
    ! ------------------------------------------------------------------

    elemental function exp_ad(u) result(z)
        type(ad), intent(in) :: u
        type(ad) :: z
        real(dp) :: e
        e = exp(u%v)
        z = ad(e, e*u%dv)
    end function exp_ad

    elemental function log_ad(u) result(z)
        type(ad), intent(in) :: u
        type(ad) :: z
        z = ad(log(u%v), u%dv/u%v)
    end function log_ad

    elemental function sqrt_ad(u) result(z)
        type(ad), intent(in) :: u
        type(ad) :: z
        real(dp) :: s
        s = sqrt(u%v)
        z = ad(s, u%dv/(2.0_dp*s))
    end function sqrt_ad

    elemental function sin_ad(u) result(z)
        type(ad), intent(in) :: u
        type(ad) :: z
        z = ad(sin(u%v), cos(u%v)*u%dv)
    end function sin_ad

    elemental function cos_ad(u) result(z)
        type(ad), intent(in) :: u
        type(ad) :: z
        z = ad(cos(u%v), -sin(u%v)*u%dv)
    end function cos_ad

    elemental function tan_ad(u) result(z)
        type(ad), intent(in) :: u
        type(ad) :: z
        z = ad(tan(u%v), u%dv/cos(u%v)**2)
    end function tan_ad

end module autoderiv
