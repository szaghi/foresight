# Tutorial 8.5: export a self-contained zero-CDN WebGL interactive 3D HTML page from the DSL
scene {
   size 900 560
   background '#0f172a'
   camera pos 12.8,-11.0,8.2 focal 3.1416,3.1416,3.1416 up 0,0,1 fov 34
   isosurface mesh 'tut8_tgv.vti' field 'q_criterion(u,v,w)' level 0.25 color_field 'sqrt(u**2+v**2+w**2)' palette 'plasma' clim 0,1.0
   slice mesh 'tut8_tgv.vti' field 'vorticity(u,v,w)' axis z pos 0.15 palette 'cividis' clim 0,2.2
   title 'Interactive 3D Taylor-Green Vortex (WebGL)'
   colorbar palette 'plasma' clim 0,1.0 label '|u|' position right
   output 'tut8_05_interactive.html'
}
