call md%open(output_unit)
call md%paragraph('!'//md%md_link(meta%alt, meta%file), raw=.true.)
call md%paragraph(md%md_emph('Figure 1. '//meta%caption), raw=.true.)
call md%finish
