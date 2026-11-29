! a table written by the program: statistics of the last 60 iterations
r = stats(cd(61:))
call md%heading(2, 'Statistics')
call md%paragraph('The last 60 iterations, after the restart.')
row = [character(len=32) :: 'quantity', 'mean', 'standard deviation', 'min', 'max']
call md%begin_table(row, align=[GFM_ALIGN_NONE, GFM_ALIGN_RIGHT, GFM_ALIGN_RIGHT, GFM_ALIGN_RIGHT, GFM_ALIGN_RIGHT])
row(1) = 'drag coefficient'
write(row(2:5), '(F8.5)') r%y%mean, r%y%stddev, r%y%min, r%y%max
call md%table_row(row)
r = stats(log10(rho(61:)))
row(1) = 'log10 continuity residual'
write(row(2:5), '(F8.3)') r%y%mean, r%y%stddev, r%y%min, r%y%max
call md%table_row(row)
call md%end_table
