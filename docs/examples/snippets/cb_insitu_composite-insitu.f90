! 1. ADAM-layout direct device/CPU block slicing (|grad(rho)| schlieren floor, zero 3D D2H copy on GPU)
allocate(s2d(128, 128), v2d(128, 128))
call slice_adam_device_blocks(NB, NI, NJ, NK, NGC, NV, q, bmin_t, dxyz, normal=3_I4P, position=0.18_R8P, &
                              lo2=[0.0_R8P, 0.0_R8P], hi2=[2.0_R8P * PI, 2.0_R8P * PI], nu=128_I4P, nv_pix=128_I4P, &
                              vals_2d=s2d, valid_2d=v2d, var_id=4_I4P, op_id=INSITU_OP_GRAD, q_on_device=.false.)
floor_pl%normal = 3_I4P ; floor_pl%axes = [1_I4P, 2_I4P] ; floor_pl%position = 0.08_R8P ; floor_pl%flat = .false.
floor_pl%lo = [0.0_R8P, 0.0_R8P] ; floor_pl%spacing = [2.0_R8P * PI / 128.0_R8P, 2.0_R8P * PI / 128.0_R8P]
floor_pl%n = [128_I4P, 128_I4P] ; floor_pl%values = s2d

! 2. Sort-last Z-buffer compositing across 4 rank-owned partitions (zero-copy set_field_view per rank)
call sc_g%init(width=W, height=H, background='#f6f8fa', ssao=.true., ssao_strength=0.35_R8P)
call sc_g%set_camera([14.2_R8P, -12.6_R8P, 9.2_R8P], [PI, PI, PI], fov_deg=34.0_R8P)
call sc_g%add_plane(floor_pl, palette='cividis', clim=[0.0_R8P, 1.8_R8P])
call sc_g%set_axes_box(.true., xlabel='x [m]', ylabel='y [m]', zlabel='z [m]')
call sc_g%set_triad(.true., corner='bottom-left', size_px=44.0_R8P)
call sc_g%set_scalebar(.true., length=2.0_R8P, unit='m', corner='bottom-right')
call sc_g%render_opaque(W, H, grgb, gzbuf)

do b = 1_I4P, NB
   call m_view%init(1_I4P, ['u', 'v', 'w'])
   write(bname, '(A,I0)') 'rank', b - 1_I4P
   call m_view%set_block(1_I4P, trim(bname), BMIN(:, b), [dx, dy, dz], [NI, NJ, NK], &
                         ghosts=reshape([NGC, NGC, NGC, NGC, NGC, NGC], [2, 3]), iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) error stop msg
   ! Zero-copy pointer views directly into the solver's block-structured 5D array q(b, :, :, :, v)
   call m_view%set_field_view(1_I4P, 'u', q(b, :, :, :, 1), iostat=ios, iomsg=msg)
   call m_view%set_field_view(1_I4P, 'v', q(b, :, :, :, 2), iostat=ios, iomsg=msg)
   call m_view%set_field_view(1_I4P, 'w', q(b, :, :, :, 3), iostat=ios, iomsg=msg)
   call iso%extract_mesh(m_view, 'q_criterion(u,v,w)', level=0.22_R8P, iostat=ios, iomsg=msg)
   if (ios /= 0_I4P) error stop msg

   call sc_r%init(width=W, height=H, background='#f6f8fa', ssao=.true., ssao_strength=0.35_R8P)
   call sc_r%set_camera([14.2_R8P, -12.6_R8P, 9.2_R8P], [PI, PI, PI], fov_deg=34.0_R8P)
   call sc_r%add_isosurface(iso, color=RANK_COL(b), specular=0.35_R8P)
   call sc_r%render_opaque(W, H, lrgb, lzbuf)
   do py = 1_I4P, H
      do px = 1_I4P, W
         if (lzbuf(px, py) < gzbuf(px, py)) then
            gzbuf(px, py) = lzbuf(px, py)
            grgb(:, px, py) = lrgb(:, px, py)
         endif
      enddo
   enddo
   call sc_r%free()
enddo
