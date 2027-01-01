# Tutorial 8.2: composite 3D scene with floor slice, oblique cut, shadows, and HUD
scene {
   size 860 540
   background '#f8fafc'
   ssao on
   shadows on size 1024 strength 0.60
   camera pos 13.5,-10.5,8.5 focal 3.1416,3.1416,3.1416 up 0,0,1 fov 32
   slice mesh 'tut8_tgv.vti' field 'vorticity(u,v,w)' axis z pos 0.15 palette 'cividis' clim 0,2.2
   oblique mesh 'tut8_tgv.vti' field 'r' origin 3.1416,3.1416,3.1416 normal 0.7,0.7,0.1 palette 'vik' clim 1.0,1.5 opacity 0.45
   isosurface mesh 'tut8_tgv.vti' field 'q_criterion(u,v,w)' level 0.25 color_field 'vorticity(u,v,w)' palette 'plasma' clim 0.5,2.0 opacity 0.72
   axes on xlabel 'x' ylabel 'y' zlabel 'z'
   triad on corner bottom-left size 42
   title 'Composite 3D Scene via scene { ... } DSL'
   colorbar palette 'plasma' clim 0.5,2.0 label '|omega|' position right
   output 'tut8_02_script.png'
}
