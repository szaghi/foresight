call lic_2d(u, v, lic, length=16_I4P, step=0.5_R8P, contrast=1.15_R8P, dx=dx, dy=dy)
call color_lic(lic, speed, rgb, palette='inferno', clim=[0.0_R8P, 2.2_R8P], blend=0.72_R8P)
