! a table written by a script into the page: the history every 20 iterations, its header from the CSV's
call md%heading(2, 'History')
call md%paragraph('Every 20 iterations, from '//md%md_code('run.csv')//'.', raw=.true.)
call md%finish
! the blank line that ends the paragraph before the script's table (a table right after it would be read as its text)
open(newunit=unit, file=page, position='append', action='write')
write(unit, '(A)') ''
close(unit)
call gp%run_text("set datafile separator comma; set datafile columnheaders"//nl// &
                 "set table '"//page//"' append markdown"//nl// &
                 "plot 'run.csv' every 20 using 1:""continuity"":""momentum"":""cd"" with table"//nl// &
                 "unset table", iostat, iomsg)
if (iostat /= 0_I4P) error stop iomsg
