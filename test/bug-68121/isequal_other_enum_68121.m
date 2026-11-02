classdef isequal_other_enum_68121 < double
  enumeration
    One (1)
    Bad (NaN)
  endenumeration

  methods
    function tf = eq (a, b)
      error ("isequal_other_enum_68121: unexpected call to eq");
    endfunction
  endmethods
endclassdef
