call shadowgraph_filter(lap, sh_tanh, tone='tanh',  gain=1.8_R8P, blur_sigma=0.8_R8P, mask=mask)
call shadowgraph_filter(lap, sh_log,  tone='log1p', gain=10.0_R8P, blur_sigma=0.6_R8P, mask=mask)
call interferogram_filter(rho, fringe=0.14_R8P, rho_ref=1.0_R8P, out=if_inf, contrast=0.95_R8P, mask=mask)
call interferogram_finite(rho, xax, yax, fringe=0.18_R8P, rho_ref=1.0_R8P, carrier_spacing=0.22_R8P, &
                          out=if_fin, carrier_angle=90.0_R8P, contrast=0.95_R8P, mask=mask)
