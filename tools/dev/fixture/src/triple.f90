subroutine triple_it(x, n)
  implicit none
  integer, intent(in) :: n
  double precision, intent(inout) :: x(n)
  x = 3.0d0 * x
end subroutine triple_it
