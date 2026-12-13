DATA LIST FREE /x (F2.0).
BEGIN DATA
1
END DATA.

DATAFILE ATTRIBUTE
  ATTRIBUTE=Quoted('decl ''aration''') Umlaut('n'+'1'+'0'+'r'+'d'+'uE'+'n'+'1'+'0'+'r'+'d').

SAVE OUTFILE='attrs2.sav'.
