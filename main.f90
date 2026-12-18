!> Demonstration of forward-mode automatic differentiation.
!>
!> Evaluates f(x) = x**2 + 3/x and its derivative at a few points, and
!> compares the derivative from AD with the exact one, f'(x) = 2x - 3/x**2.
program main
    use autoderiv, only: dp, ad, variable, operator(+), operator(/), operator(**)
    implicit none

    real(dp), parameter :: points(*) = [1.0_dp, 2.0_dp, 3.0_dp]
    type(ad) :: x, y
    integer :: i

    write(*, '(a)') 'f(x) = x**2 + 3/x'
    do i = 1, size(points)
        x = variable(points(i))
        y = f(x)
        write(*, '(a, f0.1, a, f0.7)') 'f(', x%v, ')  = ', y%v
        write(*, '(a, f0.1, a, f0.7, a, f0.7, a)') "f'(", x%v, ') = ', y%dv, &
            '   (exact: ', exact_derivative(x%v), ')'
    end do

contains

    elemental function f(x) result(y)
        type(ad), intent(in) :: x
        type(ad) :: y
        y = x**2 + 3.0_dp/x
    end function f

    elemental function exact_derivative(x) result(dfdx)
        real(dp), intent(in) :: x
        real(dp) :: dfdx
        dfdx = 2.0_dp*x - 3.0_dp/x**2
    end function exact_derivative

end program main
