# Tutorial 8.1: Q-isosurface with edges, clip plane, glyphs, and native 3D HUD
scene {
   size 860 540
   background '#0f172a'
   ssao on
   camera pos 12.8,-11.0,8.2 focal 3.1416,3.1416,3.1416 up 0,0,1 fov 34
   clip origin 3.1416,3.1416,3.1416 normal -1.0,0.3,0.0
   isosurface mesh 'tut8_tgv.vti' field 'q_criterion(u,v,w)' level 0.22 color_field 'sqrt(u**2+v**2+w**2)' palette 'plasma' clim 0,1 edges on edge_color '#0b1220' edge_width 0.8
   glyphs mesh 'tut8_tgv.vti' u 'u' v 'v' w 'w' stride 6 kind arrow scale 0.6 palette 'plasma' clim 0,1
   title 'Declarative 3D Scene: Clipped Q + Edges + Glyphs'
   colorbar palette 'plasma' clim 0,1 label '|u|' position right
   triad on corner bottom-left size 42
   output 'tut8_01_script.png'
}
