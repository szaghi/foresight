!< foresight_vtk_io_test: round-trip VTK XML (.vti, .vtr, .vts, .pvti, .vtm, .pvd) and VTKHDF
!< (ImageData, RectilinearGrid, StructuredGrid, OverlappingAMR, HyperTreeGrid, time series) + script auto-dispatch.
program foresight_vtk_io_test
!< foresight_vtk_io_test: verifies lossless round-trips (max |diff| == 0) across all VTK XML and VTKHDF adapters.
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight_io_vtk, only : is_vtk_file, read_vtk, write_pvd, write_vtk
use foresight_mesh, only : BLOCK_CURVILINEAR, BLOCK_RECTILINEAR, BLOCK_UNIFORM, mesh_object
use foresight_script, only : script_object
use hdfor, only : hdf5_error, hdf5_file
use penf, only : I1P, I4P, I8P, R8P
use vtk_fortran, only : pvtk_file, vtk_file
use vtk_fortran_hdf5, only : is_hdf5_enabled

implicit none
logical                       :: ok(10)
integer(I4P)                  :: i

ok = .false.
ok(1)  = test_extension_dispatch()
ok(2)  = test_vti_roundtrip()
ok(3)  = test_vtr_roundtrip()
ok(4)  = test_vts_roundtrip()
ok(5)  = test_vtm_roundtrip()
ok(6)  = test_pvd_timeseries()
ok(7)  = test_pvti_parallel()
ok(8)  = test_vtkhdf_amr_roundtrip()
ok(9)  = test_vtkhdf_htg_and_series()
ok(10) = test_script_vtk_dispatch()

do i = 1_I4P, size(ok, kind=I4P)
   if (.not. ok(i)) write(output_unit, '(A,I0,A)') 'foresight_vtk_io_test: check ', i, ' failed'
enddo
write(output_unit, '(A,10L2)') 'foresight_vtk_io checks:', ok
write(output_unit, '(A,L1)') 'Are all tests passed? ', all(ok)
if (.not. all(ok)) error stop 'foresight_vtk_io_test failed'

contains
   subroutine delete_file(path)
   character(len=*), intent(in) :: path
   integer(I4P)                 :: u, ios

   open(newunit=u, file=path, status='old', iostat=ios)
   if (ios == 0_I4P) close(u, status='delete')
   endsubroutine delete_file

   logical function test_extension_dispatch()
   test_extension_dispatch = is_vtk_file('a.vti') .and. is_vtk_file('a.VTR') .and. is_vtk_file('dir/b.vts') .and. &
                             is_vtk_file('c.pvti') .and. is_vtk_file('d.vtm') .and. is_vtk_file('e.pvd') .and. &
                             is_vtk_file('f.vtkhdf') .and. .not. is_vtk_file('run-000000001-proc000000.h5')
   endfunction test_extension_dispatch

   logical function test_vti_roundtrip()
   type(mesh_object)             :: m, r
   real(R8P)                     :: v(4, 3, 2)
   integer(I4P)                  :: ios, i, j, k
   character(len=:), allocatable :: msg

   test_vti_roundtrip = .false.
   call m%init(1_I4P, ['rho'], time=1.25_R8P)
   call m%set_block(1_I4P, 'u0', [1.0_R8P, -2.0_R8P, 0.5_R8P], [0.25_R8P, 0.5_R8P, 1.0_R8P], [4_I4P, 3_I4P, 2_I4P], &
                    iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   do k = 1_I4P, 2_I4P
      do j = 1_I4P, 3_I4P
         do i = 1_I4P, 4_I4P
            v(i, j, k) = real(i + 10_I4P * j + 100_I4P * k, R8P) * 0.125_R8P
         enddo
      enddo
   enddo
   call m%set_field(1_I4P, 'rho', v, ios, msg)
   if (ios /= 0_I4P) return

   call write_vtk('vtk_io_u.vti', m, ios, msg, format='binary')
   if (ios /= 0_I4P) return
   call read_vtk('vtk_io_u.vti', r, ios, msg)
   if (ios == 0_I4P) then
      test_vti_roundtrip = size(r%blocks) == 1 .and. r%blocks(1)%kind == BLOCK_UNIFORM .and. &
                           all(r%blocks(1)%cells == [4_I4P, 3_I4P, 2_I4P]) .and. &
                           maxval(abs(r%blocks(1)%lo - m%blocks(1)%lo)) == 0.0_R8P .and. &
                           maxval(abs(r%blocks(1)%spacing - m%blocks(1)%spacing)) == 0.0_R8P .and. &
                           maxval(abs(r%blocks(1)%fields(1)%v - v)) == 0.0_R8P
   endif
   call delete_file('vtk_io_u.vti')

   ! Also test single-block VTKHDF ImageData roundtrip (when VTKFortran is built with HDFor/HDF5)
   if (is_hdf5_enabled) then
      call write_vtk('vtk_io_u.vtkhdf', m, ios, msg)
      if (ios /= 0_I4P) then
         test_vti_roundtrip = .false.
         return
      endif
      call read_vtk('vtk_io_u.vtkhdf', r, ios, msg)
      if (ios == 0_I4P) then
         test_vti_roundtrip = test_vti_roundtrip .and. maxval(abs(r%blocks(1)%fields(1)%v - v)) == 0.0_R8P
      else
         test_vti_roundtrip = .false.
      endif
      call delete_file('vtk_io_u.vtkhdf')
   endif
   endfunction test_vti_roundtrip

   logical function test_vtr_roundtrip()
   type(mesh_object)             :: m, r
   real(R8P)                     :: x(4), y(3), z(2), v(3, 2, 1)
   integer(I4P)                  :: ios, i, j
   character(len=:), allocatable :: msg

   test_vtr_roundtrip = .false.
   x = [0.0_R8P, 0.25_R8P, 1.0_R8P, 2.5_R8P]
   y = [-1.0_R8P, 0.0_R8P, 2.0_R8P]
   z = [0.0_R8P, 1.0_R8P]
   call m%init(1_I4P, ['p'])
   call m%set_rectilinear(1_I4P, 'r0', x, y, z, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   do j = 1_I4P, 2_I4P
      do i = 1_I4P, 3_I4P
         v(i, j, 1) = real(i * 7_I4P + j, R8P)
      enddo
   enddo
   call m%set_field(1_I4P, 'p', v, ios, msg)
   call write_vtk('vtk_io_r.vtr', m, ios, msg)
   if (ios /= 0_I4P) return
   call read_vtk('vtk_io_r.vtr', r, ios, msg)
   if (ios == 0_I4P) then
      test_vtr_roundtrip = r%blocks(1)%kind == BLOCK_RECTILINEAR .and. &
                           maxval(abs(r%blocks(1)%nodes(1:4, 1) - x)) == 0.0_R8P .and. &
                           maxval(abs(r%blocks(1)%nodes(1:3, 2) - y)) == 0.0_R8P .and. &
                           maxval(abs(r%blocks(1)%nodes(1:2, 3) - z)) == 0.0_R8P .and. &
                           maxval(abs(r%blocks(1)%fields(1)%v - v)) == 0.0_R8P
   endif
   call delete_file('vtk_io_r.vtr')

   if (is_hdf5_enabled) then
      call write_vtk('vtk_io_r.vtkhdf', m, ios, msg)
      if (ios /= 0_I4P) then
         test_vtr_roundtrip = .false.
         return
      endif
      call read_vtk('vtk_io_r.vtkhdf', r, ios, msg)
      if (ios == 0_I4P) then
         test_vtr_roundtrip = test_vtr_roundtrip .and. maxval(abs(r%blocks(1)%fields(1)%v - v)) == 0.0_R8P
      else
         test_vtr_roundtrip = .false.
      endif
      call delete_file('vtk_io_r.vtkhdf')
   endif
   endfunction test_vtr_roundtrip

   logical function test_vts_roundtrip()
   type(mesh_object)             :: m, r
   real(R8P)                     :: xyz(3, 4, 3, 2), v(3, 2, 1), xi, eta, zeta
   integer(I4P)                  :: ios, i, j, k
   character(len=:), allocatable :: msg

   test_vts_roundtrip = .false.
   do k = 1_I4P, 2_I4P
      zeta = real(k - 1_I4P, R8P)
      do j = 1_I4P, 3_I4P
         eta = real(j - 1_I4P, R8P) * 0.5_R8P
         do i = 1_I4P, 4_I4P
            xi = real(i - 1_I4P, R8P) / 3.0_R8P
            xyz(1, i, j, k) = xi + 0.1_R8P * eta
            xyz(2, i, j, k) = eta + 0.05_R8P * xi * xi
            xyz(3, i, j, k) = zeta
         enddo
      enddo
   enddo
   do j = 1_I4P, 2_I4P
      do i = 1_I4P, 3_I4P
         v(i, j, 1) = real(i, R8P) * 2.0_R8P + real(j, R8P) * 0.5_R8P
      enddo
   enddo
   call m%init(1_I4P, ['T'])
   call m%set_curvilinear(1_I4P, 'c0', [3_I4P, 2_I4P, 1_I4P], xyz, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) return
   call m%set_field(1_I4P, 'T', v, ios, msg)

   call write_vtk('vtk_io_c.vts', m, ios, msg)
   if (ios /= 0_I4P) return
   call read_vtk('vtk_io_c.vts', r, ios, msg)
   if (ios == 0_I4P) then
      test_vts_roundtrip = r%blocks(1)%kind == BLOCK_CURVILINEAR .and. allocated(r%blocks(1)%xyz) .and. &
                           maxval(abs(r%blocks(1)%xyz - xyz)) == 0.0_R8P .and. &
                           maxval(abs(r%blocks(1)%fields(1)%v - v)) == 0.0_R8P
   endif
   call delete_file('vtk_io_c.vts')

   if (is_hdf5_enabled) then
      call write_vtk('vtk_io_c.vtkhdf', m, ios, msg)
      if (ios /= 0_I4P) then
         test_vts_roundtrip = .false.
         return
      endif
      call read_vtk('vtk_io_c.vtkhdf', r, ios, msg)
      if (ios == 0_I4P) then
         test_vts_roundtrip = test_vts_roundtrip .and. maxval(abs(r%blocks(1)%xyz - xyz)) == 0.0_R8P .and. &
                              maxval(abs(r%blocks(1)%fields(1)%v - v)) == 0.0_R8P
      else
         test_vts_roundtrip = .false.
      endif
      call delete_file('vtk_io_c.vtkhdf')
   endif
   endfunction test_vts_roundtrip

   logical function test_vtm_roundtrip()
   type(mesh_object)             :: m, r
   real(R8P)                     :: v1(2, 2, 2), v2(2, 2, 2)
   integer(I4P)                  :: ios
   character(len=:), allocatable :: msg

   test_vtm_roundtrip = .false.
   call m%init(2_I4P, ['f'])
   call m%set_block(1_I4P, 'left',  [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.5_R8P, 0.5_R8P, 0.5_R8P], [2_I4P, 2_I4P, 2_I4P], &
                    iostat=ios, iomsg=msg)
   call m%set_block(2_I4P, 'right', [1.0_R8P, 0.0_R8P, 0.0_R8P], [0.5_R8P, 0.5_R8P, 0.5_R8P], [2_I4P, 2_I4P, 2_I4P], &
                    iostat=ios, iomsg=msg)
   v1 = 1.5_R8P
   v2 = 3.75_R8P
   call m%set_field(1_I4P, 'f', v1, ios, msg)
   call m%set_field(2_I4P, 'f', v2, ios, msg)

   call write_vtk('vtk_io_mb.vtm', m, ios, msg)
   if (ios /= 0_I4P) return
   call read_vtk('vtk_io_mb.vtm', r, ios, msg)
   if (ios == 0_I4P) then
      test_vtm_roundtrip = size(r%blocks) == 2 .and. &
                           maxval(abs(r%blocks(1)%fields(1)%v - v1)) == 0.0_R8P .and. &
                           maxval(abs(r%blocks(2)%fields(1)%v - v2)) == 0.0_R8P
   endif
   call delete_file('vtk_io_mb.vtm')
   call delete_file('vtk_io_mb_b0001.vti')
   call delete_file('vtk_io_mb_b0002.vti')
   endfunction test_vtm_roundtrip

   logical function test_pvd_timeseries()
   type(mesh_object)             :: m, r1, r2
   real(R8P)                     :: v(2, 2, 1)
   integer(I4P)                  :: ios
   character(len=:), allocatable :: msg

   test_pvd_timeseries = .false.
   call m%init(1_I4P, ['rho'])
   call m%set_block(1_I4P, 'b', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [2_I4P, 2_I4P, 1_I4P], &
                    iostat=ios, iomsg=msg)
   v = 1.0_R8P
   call m%set_field(1_I4P, 'rho', v, ios, msg)
   call write_vtk('vtk_io_t0.vti', m, ios, msg)
   v = 2.5_R8P
   call m%set_field(1_I4P, 'rho', v, ios, msg)
   call write_vtk('vtk_io_t1.vti', m, ios, msg)
   call write_pvd('vtk_io_run.pvd', [0.25_R8P, 0.75_R8P], ['vtk_io_t0.vti', 'vtk_io_t1.vti'], ios, msg)
   if (ios /= 0_I4P) return

   call read_vtk('vtk_io_run.pvd', r1, ios, msg, step=1_I4P)
   if (ios /= 0_I4P) return
   call read_vtk('vtk_io_run.pvd', r2, ios, msg) ! default: last step
   if (ios == 0_I4P) then
      test_pvd_timeseries = abs(r1%time - 0.25_R8P) == 0.0_R8P .and. &
                            maxval(abs(r1%blocks(1)%fields(1)%v - 1.0_R8P)) == 0.0_R8P .and. &
                            abs(r2%time - 0.75_R8P) == 0.0_R8P .and. &
                            maxval(abs(r2%blocks(1)%fields(1)%v - 2.5_R8P)) == 0.0_R8P
   endif
   call delete_file('vtk_io_run.pvd')
   call delete_file('vtk_io_t0.vti')
   call delete_file('vtk_io_t1.vti')
   endfunction test_pvd_timeseries

   logical function test_pvti_parallel()
   type(mesh_object)             :: m1, m2, r
   type(pvtk_file)               :: pvtk
   real(R8P)                     :: v1(2, 2, 1), v2(2, 2, 1)
   integer(I4P)                  :: ios, err
   character(len=:), allocatable :: msg

   test_pvti_parallel = .false.
   call m1%init(1_I4P, ['q'])
   call m1%set_block(1_I4P, 'p0', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [2_I4P, 2_I4P, 1_I4P], &
                     iostat=ios, iomsg=msg)
   v1 = 4.0_R8P
   call m1%set_field(1_I4P, 'q', v1, ios, msg)
   call write_vtk('vtk_io_p0.vti', m1, ios, msg)

   call m2%init(1_I4P, ['q'])
   call m2%set_block(1_I4P, 'p1', [2.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [2_I4P, 2_I4P, 1_I4P], &
                     iostat=ios, iomsg=msg)
   v2 = 9.0_R8P
   call m2%set_field(1_I4P, 'q', v2, ios, msg)
   call write_vtk('vtk_io_p1.vti', m2, ios, msg)

   err = pvtk%initialize(filename='vtk_io_par.pvti', mesh_topology='PImageData', &
                         nx1=0_I4P, nx2=4_I4P, ny1=0_I4P, ny2=2_I4P, nz1=0_I4P, nz2=1_I4P, &
                         origin=[0.0_R8P, 0.0_R8P, 0.0_R8P], spacing=[1.0_R8P, 1.0_R8P, 1.0_R8P])
   err = err + abs(pvtk%xml_writer%write_dataarray(location='cell', action='open'))
   err = err + abs(pvtk%xml_writer%write_dataarray(data_name='q', x=[0.0_R8P]))
   err = err + abs(pvtk%xml_writer%write_dataarray(location='cell', action='close'))
   err = err + abs(pvtk%xml_writer%write_parallel_geo(nx1=0_I4P, nx2=2_I4P, ny1=0_I4P, ny2=2_I4P, nz1=0_I4P, nz2=1_I4P, &
                                                      source='vtk_io_p0.vti'))
   err = err + abs(pvtk%xml_writer%write_parallel_geo(nx1=2_I4P, nx2=4_I4P, ny1=0_I4P, ny2=2_I4P, nz1=0_I4P, nz2=1_I4P, &
                                                      source='vtk_io_p1.vti'))
   err = err + abs(pvtk%finalize())
   if (err == 0_I4P) then
      call read_vtk('vtk_io_par.pvti', r, ios, msg)
      if (ios == 0_I4P) then
         test_pvti_parallel = size(r%blocks) == 2 .and. &
                              maxval(abs(r%blocks(1)%fields(1)%v - v1)) == 0.0_R8P .and. &
                              maxval(abs(r%blocks(2)%fields(1)%v - v2)) == 0.0_R8P
      endif
   endif
   call delete_file('vtk_io_par.pvti')
   call delete_file('vtk_io_p0.vti')
   call delete_file('vtk_io_p1.vti')
   endfunction test_pvti_parallel

   logical function test_vtkhdf_amr_roundtrip()
   type(mesh_object)             :: m, r
   real(R8P)                     :: v0(4, 4, 2), v1(4, 4, 2)
   integer(I4P)                  :: ios, i, j, k
   character(len=:), allocatable :: msg

   test_vtkhdf_amr_roundtrip = .false.
   if (.not. is_hdf5_enabled) then
      test_vtkhdf_amr_roundtrip = .true.
      return
   endif
   call m%init(2_I4P, ['rho'])
   ! Level 0 coarse box: [0,4] x [0,4] x [0,2], spacing 1
   call m%set_block(1_I4P, 'coarse', [0.0_R8P, 0.0_R8P, 0.0_R8P], [1.0_R8P, 1.0_R8P, 1.0_R8P], [4_I4P, 4_I4P, 2_I4P], &
                    level=0_I4P, iostat=ios, iomsg=msg)
   ! Level 1 refined box: [1,3] x [1,3] x [0,1], spacing 0.5
   call m%set_block(2_I4P, 'fine',   [1.0_R8P, 1.0_R8P, 0.0_R8P], [0.5_R8P, 0.5_R8P, 0.5_R8P], [4_I4P, 4_I4P, 2_I4P], &
                    level=1_I4P, iostat=ios, iomsg=msg)
   do k = 1_I4P, 2_I4P
      do j = 1_I4P, 4_I4P
         do i = 1_I4P, 4_I4P
            v0(i, j, k) = real(i + j * 5_I4P + k * 25_I4P, R8P)
            v1(i, j, k) = real(100_I4P + i + j * 5_I4P + k * 25_I4P, R8P) * 0.5_R8P
         enddo
      enddo
   enddo
   call m%set_field(1_I4P, 'rho', v0, ios, msg)
   call m%set_field(2_I4P, 'rho', v1, ios, msg)

   call write_vtk('vtk_io_amr.vtkhdf', m, ios, msg)
   if (ios /= 0_I4P) return
   call read_vtk('vtk_io_amr.vtkhdf', r, ios, msg)
   if (ios == 0_I4P) then
      test_vtkhdf_amr_roundtrip = size(r%blocks) == 2 .and. &
                                  r%blocks(1)%level == 0_I4P .and. r%blocks(2)%level == 1_I4P .and. &
                                  maxval(abs(r%blocks(1)%lo - [0.0_R8P, 0.0_R8P, 0.0_R8P])) == 0.0_R8P .and. &
                                  maxval(abs(r%blocks(2)%lo - [1.0_R8P, 1.0_R8P, 0.0_R8P])) == 0.0_R8P .and. &
                                  maxval(abs(r%blocks(1)%spacing - 1.0_R8P)) == 0.0_R8P .and. &
                                  maxval(abs(r%blocks(2)%spacing - 0.5_R8P)) == 0.0_R8P .and. &
                                  maxval(abs(r%blocks(1)%fields(1)%v - v0)) == 0.0_R8P .and. &
                                  maxval(abs(r%blocks(2)%fields(1)%v - v1)) == 0.0_R8P
   endif
   call delete_file('vtk_io_amr.vtkhdf')
   endfunction test_vtkhdf_amr_roundtrip

   logical function test_vtkhdf_htg_and_series()
   type(hdf5_file)               :: h5
   type(hdf5_error)              :: herr
   type(mesh_object)             :: r1, r2
   integer(I4P)                  :: ios, s, i
   character(len=:), allocatable :: msg

   test_vtkhdf_htg_and_series = .false.
   if (.not. is_hdf5_enabled) then
      test_vtkhdf_htg_and_series = .true.
      return
   endif
   ! 1. HyperTreeGrid (VTKHDF 2.4): 2x2 root grid, tree 0 refined once (4 leaves), tree 1 unrefined (1 leaf),
   !    tree 3 masked -> 5 unmasked leaves. Written directly via HDFor with exact MSB-first bit-packed Descriptors
   !    (0x80 = -128_I1P) and Mask (0x02 = 2_I1P) so the test verifies foresight_io_vtk independently of compiler
   !    codegen in VTKFortran's pack_bits.
   call h5%create('vtk_io_htg.vtkhdf', herr)
   if (herr%failed()) return
   call h5%create_group('/VTKHDF', herr)
   call h5%write('/VTKHDF', 'HyperTreeGrid', herr, attribute='Type')
   call h5%write('/VTKHDF', [2_I8P, 4_I8P], herr, attribute='Version')
   call h5%write('/VTKHDF', 2_I8P, herr, attribute='BranchFactor')
   call h5%write('/VTKHDF', [3_I8P, 3_I8P, 1_I8P], herr, attribute='Dimensions')
   call h5%write('/VTKHDF/XCoordinates', [0.0_R8P, 1.0_R8P, 2.0_R8P], herr)
   call h5%write('/VTKHDF/YCoordinates', [0.0_R8P, 1.0_R8P, 2.0_R8P], herr)
   call h5%write('/VTKHDF/ZCoordinates', [0.0_R8P], herr)
   call h5%write('/VTKHDF/Descriptors', [int(-128, I1P)], herr)
   call h5%write('/VTKHDF/DescriptorsSize', [1_I8P], herr)
   call h5%write('/VTKHDF/Mask', [2_I1P], herr)
   call h5%write('/VTKHDF/TreeIds', [0_I8P, 1_I8P, 3_I8P], herr)
   call h5%write('/VTKHDF/DepthPerTree', [2_I8P, 1_I8P, 1_I8P], herr)
   call h5%write('/VTKHDF/NumberOfCellsPerTreeDepth', [1_I8P, 4_I8P, 1_I8P, 1_I8P], herr)
   call h5%write('/VTKHDF/NumberOfTrees', [3_I8P], herr)
   call h5%write('/VTKHDF/NumberOfDepths', [4_I8P], herr)
   call h5%write('/VTKHDF/NumberOfCells', [7_I8P], herr)
   call h5%write('/VTKHDF/CellData/cd', [10.0_R8P, 11.0_R8P, 12.0_R8P, 13.0_R8P, 14.0_R8P, 20.0_R8P, 30.0_R8P], herr)
   call h5%close(herr)
   if (herr%failed()) return
   call read_vtk('vtk_io_htg.vtkhdf', r1, ios, msg)
   call delete_file('vtk_io_htg.vtkhdf')
   if (ios /= 0_I4P) then
      write(output_unit, '(A)') 'check 9: htg read msg='//msg
      return
   endif
   if (size(r1%blocks) /= 5) then
      write(output_unit, '(A,I0)') 'check 9: htg blocks=', size(r1%blocks)
      return
   endif
   if (abs(r1%blocks(1)%fields(1)%v(1, 1, 1) - 11.0_R8P) /= 0.0_R8P .or. &
       abs(r1%blocks(5)%fields(1)%v(1, 1, 1) - 20.0_R8P) /= 0.0_R8P) then
      write(output_unit, '(A,2F10.3)') 'check 9: htg vals=', r1%blocks(1)%fields(1)%v(1, 1, 1), r1%blocks(5)%fields(1)%v(1, 1, 1)
      return
   endif

   ! 2. VTKHDF 2.1 ImageData time series (2 steps) written via HDFor
   block
      real(R8P) :: u4(2, 2, 2, 2)
      integer(I4P) :: j, k, idx
      do s = 1_I4P, 2_I4P
         idx = 0_I4P
         do k = 1_I4P, 2_I4P
            do j = 1_I4P, 2_I4P
               do i = 1_I4P, 2_I4P
                  idx = idx + 1_I4P
                  u4(i, j, k, s) = real(10_I4P * s + idx, R8P)
               enddo
            enddo
         enddo
      enddo
      call h5%create('vtk_io_ser.vtkhdf', herr)
      if (herr%failed()) return
      call h5%create_group('/VTKHDF', herr, track_order=.true.)
      call h5%write('/VTKHDF', 'ImageData', herr, attribute='Type')
      call h5%write('/VTKHDF', [2_I8P, 1_I8P], herr, attribute='Version')
      call h5%write('/VTKHDF', [0_I8P, 2_I8P, 0_I8P, 2_I8P, 0_I8P, 2_I8P], herr, attribute='WholeExtent')
      call h5%write('/VTKHDF', [0.0_R8P, 0.0_R8P, 0.0_R8P], herr, attribute='Origin')
      call h5%write('/VTKHDF', [1.0_R8P, 1.0_R8P, 1.0_R8P], herr, attribute='Spacing')
      call h5%write('/VTKHDF', [1.0_R8P, 0.0_R8P, 0.0_R8P, 0.0_R8P, 1.0_R8P, 0.0_R8P, 0.0_R8P, 0.0_R8P, 1.0_R8P], &
                    herr, attribute='Direction')
      call h5%create_group('/VTKHDF/CellData', herr, track_order=.true.)
      call h5%write('/VTKHDF/CellData/u', u4, herr)
      call h5%create_group('/VTKHDF/Steps', herr, track_order=.true.)
      call h5%write('/VTKHDF/Steps', 2_I8P, herr, attribute='NSteps')
      call h5%write('/VTKHDF/Steps/Values', [0.5_R8P, 1.0_R8P], herr)
      call h5%create_group('/VTKHDF/Steps/CellDataOffsets', herr, track_order=.true.)
      call h5%write('/VTKHDF/Steps/CellDataOffsets/u', [0_I8P, 1_I8P], herr)
      call h5%close(herr)
      if (herr%failed()) return
   endblock
   call read_vtk('vtk_io_ser.vtkhdf', r1, ios, msg, step=1_I4P)
   if (ios /= 0_I4P) then
      write(output_unit, '(A)') 'check 9: ser read1 msg='//msg
      return
   endif
   call read_vtk('vtk_io_ser.vtkhdf', r2, ios, msg, step=2_I4P)
   call delete_file('vtk_io_ser.vtkhdf')
   if (ios == 0_I4P) then
      test_vtkhdf_htg_and_series = abs(r1%time - 0.5_R8P) == 0.0_R8P .and. &
                                   abs(r1%blocks(1)%fields(1)%v(1, 1, 1) - 11.0_R8P) == 0.0_R8P .and. &
                                   abs(r2%time - 1.0_R8P) == 0.0_R8P .and. &
                                   abs(r2%blocks(1)%fields(1)%v(1, 1, 1) - 21.0_R8P) == 0.0_R8P
   else
      write(output_unit, '(A)') 'check 9: ser read2 msg='//msg
   endif
   endfunction test_vtkhdf_htg_and_series

   logical function test_script_vtk_dispatch()
   type(mesh_object)             :: m
   type(script_object)           :: scr
   real(R8P)                     :: v(4, 4, 2)
   integer(I4P)                  :: ios, i, j, k
   character(len=:), allocatable :: msg
   logical                       :: exists

   test_script_vtk_dispatch = .false.
   call m%init(1_I4P, ['rho'])
   call m%set_block(1_I4P, 'b0', [0.0_R8P, 0.0_R8P, 0.0_R8P], [0.25_R8P, 0.25_R8P, 0.5_R8P], [4_I4P, 4_I4P, 2_I4P], &
                    iostat=ios, iomsg=msg)
   do k = 1_I4P, 2_I4P
      do j = 1_I4P, 4_I4P
         do i = 1_I4P, 4_I4P
            v(i, j, k) = real(i + j, R8P)
         enddo
      enddo
   enddo
   call m%set_field(1_I4P, 'rho', v, ios, msg)
   call write_vtk('vtk_io_scr.vti', m, ios, msg)
   if (ios /= 0_I4P) return

   call scr%init('vtk_io_scr.svg')
   call scr%run_text("set terminal svg size 320,240" // new_line('a') // &
                     "set output 'vtk_io_scr.svg'" // new_line('a') // &
                     "plot 'vtk_io_scr.vti' mesh field rho slice z 0.5", iostat=ios, iomsg=msg)
   inquire(file='vtk_io_scr.svg', exist=exists)
   test_script_vtk_dispatch = ios == 0_I4P .and. exists
   if (.not. test_script_vtk_dispatch) write(output_unit, '(A)') 'test_script_vtk_dispatch(vti): '//msg
   call delete_file('vtk_io_scr.vti')
   call delete_file('vtk_io_scr.svg')

   if (is_hdf5_enabled .and. test_script_vtk_dispatch) then
      call write_vtk('vtk_io_scr.vtkhdf', m, ios, msg)
      if (ios /= 0_I4P) then
         test_script_vtk_dispatch = .false.
         return
      endif
      call scr%init('vtk_io_scr.svg')
      call scr%run_text("set terminal svg size 320,240" // new_line('a') // &
                        "set output 'vtk_io_scr.svg'" // new_line('a') // &
                        "plot 'vtk_io_scr.vtkhdf' mesh field rho slice z 0.5", iostat=ios, iomsg=msg)
      inquire(file='vtk_io_scr.svg', exist=exists)
      test_script_vtk_dispatch = ios == 0_I4P .and. exists
      if (.not. test_script_vtk_dispatch) write(output_unit, '(A)') 'test_script_vtk_dispatch(vtkhdf): '//msg
      call delete_file('vtk_io_scr.vtkhdf')
      call delete_file('vtk_io_scr.svg')
   endif
   endfunction test_script_vtk_dispatch
endprogram foresight_vtk_io_test
