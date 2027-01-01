# Tutorial 8.3: direct FP32 volume raycasting with gradient opacity, self-shadows, and scattering
scene {
   size 860 540
   background '#0b1120'
   ssao off
   key_light -0.6 0.5 0.65
   camera pos 12.5,-10.5,7.5 focal 3.1416,3.1416,3.1416 up 0,0,1 fov 32
   volume mesh 'tut8_tgv.vti' field 'grad(r)' palette 'inferno' spacing 0.16 step 0.45 fp32 range 0,0.22 grad_opacity 0.45 vol_shadows on shadow_strength 0.55 scattering 0.42
   title 'FP32 Volume Raycasting via scene { ... } DSL'
   colorbar palette 'inferno' clim 0,0.22 label '|grad(r)|' position right
   triad on corner bottom-left size 42
   output 'tut8_03_script.png'
}
