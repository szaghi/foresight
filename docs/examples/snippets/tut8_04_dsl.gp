# Tutorial 8.4: full declarative 3D scene DSL combining isosurface, streamtubes, glyphs, slice, clip, and HUD
scene {
   size 900 560
   background '#0f172a'
   ssao on
   shadows on size 1024 strength 0.55
   camera pos 13.0,-10.8,8.0 focal 3.1416,3.1416,3.1416 up 0,0,1 fov 33
   slice mesh 'tut8_tgv.vti' field 'vorticity(u,v,w)' axis z pos 0.15 palette 'cividis' clim 0,2.2
   isosurface mesh 'tut8_tgv.vti' field 'q_criterion(u,v,w)' level 0.28 color_field 'sqrt(u**2+v**2+w**2)' palette 'plasma' clim 0,1.0 edges on edge_color '#0f172a' edge_width 0.7
   streamtubes mesh 'tut8_tgv.vti' u 'u' v 'v' w 'w' seeds 12 radius 0.06 palette 'viridis' clim 0,1.0
   title 'Declarative scene { ... } DSL Showcase'
   timestamp 't = 2.50 s' corner top-right
   colorbar palette 'plasma' clim 0,1.0 label '|u|' position right
   triad on corner bottom-left size 42
   output 'tut8_04_dsl.png'
}
