!run pf01 pf01_figure
program pf01_figure
!< A figure and what a report needs of it: `save(file, info=meta)`, then the Markdown of the figure, written by
!< BARUCH's streaming writer (the alternative text and the caption escaped as Markdown needs).
use, intrinsic :: iso_fortran_env, only : output_unit
use foresight, only : figure_info, figure_object, I4P, R8P
use baruch, only : markdown_writer
implicit none
type(figure_object)   :: fig     !< Figure.
type(figure_info)     :: meta    !< What the report needs of it.
type(markdown_writer) :: md      !< The Markdown, on the standard output.
real(R8P)           :: t(50)   !< Time.
integer(I4P)        :: k       !< Counter.

t = [(0.2_R8P * k, k = 1, 50)]
call fig%init(width=600_I4P, height=320_I4P)
call fig%set_title('Decay')
call fig%set_xlabel('time [s]')
call fig%set_ylabel('amplitude')
call fig%plot(t, exp(-t / 3.0_R8P) * cos(2.0_R8P * t), title='measured')
call fig%plot(t, exp(-t / 3.0_R8P), title='envelope')
call fig%set_caption('A damped oscillation and its envelope, exp(-t/3).')
call fig%save('pf01.svg', info=meta)

print '(A)', 'file:    '//meta%file
print '(A)', 'format:  '//meta%format
print '(A,F0.1,A,F0.1,A,F0.2,A,F0.2,A)', 'size:    ', meta%width_px, ' x ', meta%height_px, ' px, ', &
                                         meta%width_cm, ' x ', meta%height_cm, ' cm'
print '(A)', 'alt:     '//meta%alt
print '(A)', 'caption: '//meta%caption
print '(A)', ''
!region markdown
call md%open(output_unit)
call md%paragraph('!'//md%md_link(meta%alt, meta%file), raw=.true.)
call md%paragraph(md%md_emph('Figure 1. '//meta%caption), raw=.true.)
call md%finish
!endregion markdown
endprogram pf01_figure
