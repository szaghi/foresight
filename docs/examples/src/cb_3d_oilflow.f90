!< Cookbook example: 3D aerodynamic wall Cp distribution and manifold-constrained surface oil-flow ribbons on a body.
!run cb_3d_oilflow cb_3d_oilflow
program cb_3d_oilflow
use foresight, only : I4P, R8P, isosurface_object, scene3d_object, streamline3d_set, &
                      surface_aero_loads_t, surface_cp_cf, trace_surface_streamlines

implicit none
real(R8P), parameter        :: PI = acos(-1.0_R8P), AX = 1.6_R8P, AY = 0.85_R8P, AZ = 0.85_R8P
integer(I4P), parameter     :: NLAT = 56_I4P, NLON = 112_I4P, NSEEDS = 28_I4P
real(R8P),    allocatable   :: verts(:,:), p_vert(:), u_off(:,:), seeds(:,:)
integer(I4P), allocatable   :: tris(:,:)
type(surface_aero_loads_t)  :: loads
type(isosurface_object)     :: wall_cp, ribbons
type(streamline3d_set)      :: oil_lines
type(scene3d_object)        :: sc
real(R8P)                   :: th, phi, ct, st, nrm(3), un(3), swirl(3), s2, p_inf, q_inf, mu, dn, alpha
integer(I4P)                :: nv, nt, i, j, idx, t, r0, r1, jn, ios
character(len=:), allocatable :: msg

! Build a streamlined prolate spheroid aligned along x (nose at -AX, tail at +AX)
nv = 2_I4P + (NLAT - 1_I4P) * NLON
nt = 2_I4P * NLON + 2_I4P * (NLAT - 2_I4P) * NLON
allocate(verts(3, nv), tris(3, nt), p_vert(nv), u_off(3, nv))
verts(:, 1)  = [-AX, 0.0_R8P, 0.0_R8P]
verts(:, nv) = [ AX, 0.0_R8P, 0.0_R8P]
idx = 1_I4P
do i = 1_I4P, NLAT - 1_I4P
   th = PI * real(i, R8P) / real(NLAT, R8P) ; ct = cos(th) ; st = sin(th)
   do j = 0_I4P, NLON - 1_I4P
      phi = 2.0_R8P * PI * real(j, R8P) / real(NLON, R8P) ; idx = idx + 1_I4P
      verts(:, idx) = [-AX * ct, AY * st * cos(phi), AZ * st * sin(phi)]
   enddo
enddo
t = 0_I4P
do j = 0_I4P, NLON - 1_I4P
   jn = mod(j + 1_I4P, NLON) ; t = t + 1_I4P ; tris(:, t) = [1_I4P, 2_I4P + jn, 2_I4P + j]
enddo
do i = 1_I4P, NLAT - 2_I4P
   r0 = 2_I4P + (i - 1_I4P) * NLON ; r1 = 2_I4P + i * NLON
   do j = 0_I4P, NLON - 1_I4P
      jn = mod(j + 1_I4P, NLON)
      t = t + 1_I4P ; tris(:, t) = [r0 + j, r0 + jn, r1 + jn]
      t = t + 1_I4P ; tris(:, t) = [r0 + j, r1 + jn, r1 + j]
   enddo
enddo
r0 = 2_I4P + (NLAT - 2_I4P) * NLON
do j = 0_I4P, NLON - 1_I4P
   jn = mod(j + 1_I4P, NLON) ; t = t + 1_I4P ; tris(:, t) = [r0 + j, r0 + jn, nv]
enddo

! Freestream at 12 deg angle of attack + leeward vortex-induced crossflow swirl
p_inf = 0.0_R8P ; q_inf = 0.5_R8P ; mu = 1.8e-5_R8P ; dn = 2.0e-3_R8P ; alpha = 12.0_R8P * PI / 180.0_R8P
un = [cos(alpha), 0.0_R8P, sin(alpha)]
do i = 1_I4P, nv
   nrm = [verts(1, i) / (AX * AX), verts(2, i) / (AY * AY), verts(3, i) / (AZ * AZ)]
   nrm = nrm / max(sqrt(sum(nrm * nrm)), 1.0e-30_R8P)
   swirl = 0.35_R8P * exp(-((verts(1, i) - 0.35_R8P) / 0.75_R8P)**2) * &
           [0.0_R8P, -verts(3, i), verts(2, i)] / max(AY, 1.0e-12_R8P)
   u_off(:, i) = 1.35_R8P * (un - dot_product(un, nrm) * nrm) + swirl
   s2 = sum((u_off(:, i) - dot_product(u_off(:, i), nrm) * nrm)**2)
   p_vert(i) = p_inf + q_inf * (1.0_R8P - s2)
enddo

! Seed oil-flow ribbons around the nose & mid-body
allocate(seeds(3, NSEEDS))
do i = 1_I4P, NSEEDS
   phi = 2.0_R8P * PI * (real(i, R8P) - 0.5_R8P) / real(NSEEDS, R8P)
   th = 0.22_R8P + 0.08_R8P * real(mod(i, 2_I4P), R8P)
   seeds(:, i) = [-AX * cos(th), AY * sin(th) * cos(phi), AZ * sin(th) * sin(phi)]
enddo

!region oilflow
call surface_cp_cf(verts, tris, p_vert, u_off, dn, p_inf, q_inf, mu, loads, &
                   order=3_I4P, s_ref=PI * AY * AZ, l_ref=2.0_R8P * AX, iso_cp=wall_cp)
call trace_surface_streamlines(verts, tris, loads%tau_vert, seeds, oil_lines, ribbons=ribbons, &
                               step=0.05_R8P, max_steps=120_I4P, direction='forward', &
                               ribbon_width=0.011_R8P, normal_offset=0.006_R8P)
!endregion oilflow

call sc%init(width=960_I4P, height=600_I4P, background='#0d131a', ssao=.true., ssaa=.true.)
call sc%set_shadows(on=.true.)
call sc%set_camera([2.6_R8P, -3.5_R8P, 1.55_R8P], [0.05_R8P, 0.0_R8P, 0.0_R8P], fov_deg=34.0_R8P)
call sc%add_isosurface(wall_cp, palette='vik', clim=[-1.2_R8P, 1.0_R8P], specular=0.28_R8P, shininess=36.0_R8P)
call sc%add_isosurface(ribbons, color='#f7f3e3', ambient=0.45_R8P, diffuse=0.55_R8P, specular=0.15_R8P)
call sc%set_title('Prolate Spheroid (AoA = 12 deg): Wall Cp & Oil-Flow')
call sc%add_colorbar(palette='vik', clim=[-1.2_R8P, 1.0_R8P], label='Cp', position='right')
call sc%set_triad(on=.true., corner='bottom-left', size_px=46.0_R8P)
call sc%save('cb_3d_oilflow.png', ios, msg)
call sc%free()
if (ios /= 0_I4P) error stop msg
endprogram cb_3d_oilflow
