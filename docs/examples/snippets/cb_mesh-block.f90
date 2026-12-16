subroutine give_block(lo, d, level)
! Give the block nb and its fields, one ghost layer around its cells.
real(R8P), intent(in)    :: lo(2), d
integer(I4P), intent(in) :: level
real(R8P)                :: u(0:NC+1, 0:NC+1, 1), v(0:NC+1, 0:NC+1, 1), x, y, r2
integer(I4P)             :: i, j
character(len=12)        :: name

do j = 0, NC + 1
   do i = 0, NC + 1
      x = lo(1) + (i - 0.5_R8P) * d
      y = lo(2) + (j - 0.5_R8P) * d
      r2 = max(x**2 + y**2, (0.6_R8P * A)**2)
      u(i, j, 1) = 1 - A**2 * (x**2 - y**2) / r2**2
      v(i, j, 1) = -2 * A**2 * x * y / r2**2
   enddo
enddo
write(name, '(A,I0)') 'block', nb
call mesh%set_block(nb, name, lo=[lo, 0._R8P], spacing=[d, d, 1._R8P], cells=[NC, NC, 1_I4P], &
                    ghosts=reshape([1_I4P, 1_I4P, 1_I4P, 1_I4P, 0_I4P, 0_I4P], [2, 3]), level=level, &
                    iostat=iostat, iomsg=iomsg)
call mesh%set_field(nb, 'u', u, iostat, iomsg)
call mesh%set_field(nb, 'v', v, iostat, iomsg)
endsubroutine give_block
