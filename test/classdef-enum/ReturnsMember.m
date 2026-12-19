classdef ReturnsMember
  methods
    function obj = ReturnsMember (k)
      if (k == 1)
        obj = ReturnsMember.B;
      endif
    endfunction
  endmethods

  enumeration
    A (1)
    B (2)
  endenumeration
endclassdef
