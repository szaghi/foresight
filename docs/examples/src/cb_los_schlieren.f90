program cb_los_schlieren
! 3D AMR line-of-sight schlieren |grad(rho)| integrated along z and mirrored evenly across y = 0.
!run cb_los_schlieren cb_los_schlieren
use foresight, only : figure_object, los_field, mesh_object, mesh_plane, I4P, R8P
implicit none
type(mesh_object)             :: mesh
type(mesh_plane)              :: plane
type(figure_object)           :: fig
integer(I4P), parameter       :: NC = 12_I4P, NG = 2_I4P, NT = NC + 2_I4P * NG
real(R8P)                     :: rho(NT, NT, NT), lo(3), h, x, y, z, r2
integer(I4P)                  :: b, ib, jb, kb, ci, cj, ck, i, j, k, g(2, 3), iostat
character(len=16)             :: bname
character(len=:), allocatable :: iomsg

!region los
! 2-level 3D half-domain AMR mesh on [0, 1] x [0, 0.5] x [-0.5, 0.5] (y >= 0 symmetry domain):
! 4x2x2 coarse blocks with the central 2 blocks near (0.5, 0, 0) refined by 2x (14 + 16 = 30 blocks)
g = NG
call mesh%init(30_I4P, ['rho'])
b = 0_I4P
do kb = 0, 1
   do jb = 0, 1
      do ib = 0, 3
         if (jb == 0 .and. (ib == 1 .or. ib == 2)) then
            h = 0.125_R8P / real(NC, R8P)
            do ck = 0, 1
               do cj = 0, 1
                  do ci = 0, 1
                     b = b + 1_I4P
                     lo = [ib * 0.25_R8P + ci * 0.125_R8P, cj * 0.125_R8P, -0.5_R8P + kb * 0.5_R8P + ck * 0.25_R8P]
                     write(bname, '(A,I0)') 'f', b
                     call mesh%set_block(b, trim(bname), lo, [h, h, 2.0_R8P * h], [NC, NC, NC], g, level=1_I4P, &
                                         iostat=iostat, iomsg=iomsg)
                     call fill_blob(b)
                  enddo
               enddo
            enddo
         else
            b = b + 1_I4P
            h = 0.25_R8P / real(NC, R8P)
            lo = [ib * 0.25_R8P, jb * 0.25_R8P, -0.5_R8P + kb * 0.5_R8P]
            write(bname, '(A,I0)') 'c', b
            call mesh%set_block(b, trim(bname), lo, [h, h, 2.0_R8P * h], [NC, NC, NC], g, level=0_I4P, &
                                iostat=iostat, iomsg=iomsg)
            call fill_blob(b)
         endif
      enddo
   enddo
enddo

! Integrate |grad(rho)| along z across all 30 AMR blocks and mirror evenly about y = 0
call los_field(mesh, 'grad(rho)', plane, axis=3_I4P, mirror_axis=2_I4P, iostat=iostat, iomsg=iomsg)
if (iostat /= 0_I4P) error stop 'cb_los_schlieren: los_field failed'

call fig%init(width=620_I4P, height=520_I4P)
call fig%set_title('3D AMR line-of-sight schlieren (z-integrated, y-mirrored)')
call fig%set_palette('magma')
call fig%set_cblabel('int |grad(rho)| dz')
call fig%set_size(ratio=-1.0_R8P)
call fig%image(plane%values, plane%x(1_I4P), plane%x(2_I4P))
call fig%save('cb_los_schlieren.svg')
!endregion los
contains
   subroutine fill_blob(blk)
   integer(I4P), intent(in) :: blk
   do k = 1, NT
      z = mesh%blocks(blk)%center(3_I4P, k)
      do j = 1, NT
         y = mesh%blocks(blk)%center(2_I4P, j)
         do i = 1, NT
            x = mesh%blocks(blk)%center(1_I4P, i)
            r2 = (x - 0.5_R8P)**2 + y**2 + z**2
            rho(i, j, k) = 1.0_R8P + 0.8_R8P * exp(-r2 / 0.035_R8P)
         enddo
      enddo
   enddo
   call mesh%set_field(blk, 'rho', rho, iostat, iomsg)
   endsubroutine fill_blob
endprogram cb_los_schlieren
