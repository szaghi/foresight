!< mesh_dump, what foresight reads of a checkpoint and computes from it, as raw binary for scripts/check_mesh.py.
program mesh_dump
!< mesh_dump, what foresight reads of a checkpoint and computes from it, as raw binary for scripts/check_mesh.py.
!<
!< Usage: mesh_dump blocks FILE GHOSTS NULL OUT     every block: name, geometry, the interior of its fields
!<        mesh_dump slice FILE GHOSTS NULL OUT FIELD [AXIS POSITION]   a field, or an expression, on a plane
!<        mesh_dump point FILE GHOSTS NULL OUT FIELD X Y Z             the same at a point (the middle of a short line)
!<
!< GHOSTS the ghost layers on every side, NULL the axes not varied (`z`, `none`). Not a test of the suite: built by hand
!< with the objects of a tests mode, see check_mesh.py.
use foresight_mesh, only : mesh_object
use foresight_mesh_fields, only : line_field, los_field, slice_field
use foresight_mesh_slice, only : mesh_line, mesh_plane
use foresight_mesh_xh5f, only : xh5f_object
use penf, only : I4P, R8P

implicit none
type(xh5f_object)             :: files        !< Checkpoint.
type(mesh_object)             :: mesh         !< Mesh.
type(mesh_plane)              :: plane        !< Slice.
type(mesh_line)               :: line         !< Line.
real(R8P)                     :: p(3)         !< Point, or position.
character(len=1024)           :: arg(9)       !< Arguments.
character(len=:), allocatable :: iomsg        !< Message.
logical, allocatable          :: all_blocks(:) !< Every block.
integer(I4P)                  :: ghosts(2, 3) !< Ghost layers.
integer(I4P)                  :: iostat       !< Status.
integer(I4P)                  :: unit         !< Output.
integer(I4P)                  :: lo(3), hi(3) !< Interior cells.
integer(I4P)                  :: b, f, k, g   !< Counters.

do k = 1_I4P, 9_I4P
   call get_command_argument(k, arg(k))
enddo
read(arg(3), *) g
if (g < 0_I4P) then
   call files%open(trim(arg(2)), mesh, iostat=iostat, iomsg=iomsg)
else
   ghosts = g
   call files%open(trim(arg(2)), mesh, ghosts, [index(arg(4), 'x') > 0, index(arg(4), 'y') > 0, index(arg(4), 'z') > 0], &
                   iostat, iomsg)
endif
if (iostat /= 0_I4P) call stop_on(iomsg)
open(newunit=unit, file=trim(arg(5)), access='stream', form='unformatted', status='replace')
allocate(all_blocks(size(mesh%blocks)))
all_blocks = .true.
call mesh%set_constant('gamma', 1.4_R8P)
call files%load(mesh, [(k, k = 1_I4P, size(mesh%field_names, kind=I4P))], all_blocks, iostat, iomsg)
if (iostat /= 0_I4P) call stop_on(iomsg)
select case (trim(arg(1)))
case ('blocks')
   write(unit) size(mesh%blocks, kind=I4P), size(mesh%field_names, kind=I4P), mesh%field_names, mesh%time, mesh%iteration
   do b = 1_I4P, size(mesh%blocks, kind=I4P)
      associate(block => mesh%blocks(b))
         lo = block%ghosts(1, :) + 1_I4P
         hi = block%ghosts(1, :) + block%cells
         write(unit) block%name, block%cells, block%lo, block%spacing
         do f = 1_I4P, size(block%fields, kind=I4P)
            write(unit) block%fields(f)%v(lo(1):hi(1), lo(2):hi(2), lo(3):hi(3))
         enddo
      endassociate
   enddo
case ('slice')
   if (arg(7) == '') then
      call slice_field(mesh, trim(arg(6)), plane, iostat=iostat, iomsg=iomsg)
   else
      read(arg(8), *) p(1)
      call slice_field(mesh, trim(arg(6)), plane, index('xyz', trim(arg(7)), kind=I4P), p(1), iostat=iostat, iomsg=iomsg)
   endif
   if (iostat /= 0_I4P) call stop_on(iomsg)
   write(unit) plane%n, plane%lo, plane%spacing, plane%values
case ('los')
   if (arg(7) == '') then
      call los_field(mesh, trim(arg(6)), plane, iostat=iostat, iomsg=iomsg)
   else
      if (arg(8) /= '') then
         call los_field(mesh, trim(arg(6)), plane, axis=index('xyz', trim(arg(7)), kind=I4P), &
                        mirror_axis=index('xyz', trim(arg(8)), kind=I4P), &
                        mirror_odd=(trim(arg(9)) == 'odd'), iostat=iostat, iomsg=iomsg)
      else
         call los_field(mesh, trim(arg(6)), plane, axis=index('xyz', trim(arg(7)), kind=I4P), &
                        iostat=iostat, iomsg=iomsg)
      endif
   endif
   if (iostat /= 0_I4P) call stop_on(iomsg)
   write(unit) plane%n, plane%lo, plane%spacing, plane%values
case ('point')
   read(arg(7:9), *) p
   call line_field(mesh, trim(arg(6)), line, p - 1.0e-3_R8P, p + 1.0e-3_R8P, 3_I4P, iostat, iomsg)
   if (iostat /= 0_I4P) call stop_on(iomsg)
   write(unit) line%values(2)
case default
   call stop_on('unknown request '//trim(arg(1)))
endselect
close(unit)
contains
   subroutine stop_on(message)
   !< Stop with a message.
   character(len=*), intent(in) :: message !< Message.

   write(*, '(A)') 'mesh_dump: '//message
   error stop 1
   endsubroutine stop_on
endprogram mesh_dump
