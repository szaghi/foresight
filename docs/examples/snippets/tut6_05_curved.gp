# Tutorial 6.5: oblique curved-ray Gladstone-Dale optical raytracing via scene DSL
scene {
   optical_raytrace mesh 'tut6_flow.vti' field 'r' mode schlieren palette 'gray' origin -0.2,0.1,-1.8 dir 0.12,-0.08,1.0 up 0,1,0 width 3.6 height 2.4 nu 200 nv 140 gd 0.04 ref 1.0 step 0.5 output 'tut6_05_script.png'
}
