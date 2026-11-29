subroutine add_figure(info)
!< The figure in the page: an image with its alternative text, its caption numbered below it.
type(figure_info), intent(in) :: info   !< The figure's information.
character(len=:), allocatable :: name   !< The file, relative to the page.
character(len=12)             :: number !< Figure number.

figures = figures + 1_I4P
write(number, '(I0)') figures
name = info%file(index(info%file, '/', back=.true.) + 1:)
call md%paragraph('!'//md%md_link(info%alt, name), raw=.true.)
call md%paragraph(md%md_emph('Figure '//trim(number)//'. '//info%caption), raw=.true.)
endsubroutine add_figure
