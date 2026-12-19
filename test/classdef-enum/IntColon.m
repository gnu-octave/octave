classdef IntColon < int32
  methods
    function r = colon (a, b)
      r = "own colon";
    endfunction
  endmethods

  enumeration
    A (1)
    B (3)
  endenumeration
endclassdef
