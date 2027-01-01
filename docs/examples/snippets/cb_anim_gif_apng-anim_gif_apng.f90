call sc%init(width=W, height=H, background='#0f172a', ssao=.true.)
call sc%add_isosurface(iso, palette='plasma', clim=[0.0_R8P, 1.0_R8P], specular=0.35_R8P)
call sc%set_title('Pure-Fortran GIF89a & APNG Orbit', font_size=14.0_R8P)
call sc%add_colorbar(palette='plasma', clim=[0.0_R8P, 1.0_R8P], label='u / U_inf', position='right')
call orb%init(focal=[0.0_R8P, 0.0_R8P, 0.0_R8P], radius=5.0_R8P, elevation_deg=22.0_R8P, n_frames=NF)

allocate(frames(4, W, H, NF))
do f = 1_I4P, NF
   call orb%camera_at(f, pos)
   call sc%set_camera(pos, orb%focal, up=orb%up, fov_deg=orb%fov_deg)
   call sc%set_timestamp(text='az = '//trim(adjustl(itoa_deg(orb%azimuth_at(f))))//' deg', corner='bottom-left')
   call sc%render(rgba, ios, msg)
   if (ios /= 0_I4P) error stop msg
   frames(:, :, :, f) = rgba
enddo

! Zero external executables (no ffmpeg required)
call gif_write_animation('cb_anim_gif_apng.gif', frames, fps=12_I4P, iostat=ios, iomsg=msg)
if (ios /= 0_I4P) error stop msg
call apng_write_animation('cb_anim_gif_apng.apng', frames, fps=12_I4P, iostat=ios, iomsg=msg)
