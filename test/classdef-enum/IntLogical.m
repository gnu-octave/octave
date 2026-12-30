classdef IntLogical < int32
  enumeration
    Zero (0)
    One (1)
  endenumeration
  methods
    function r = logical (obj)
      r = (int32 (obj) == 0);
    endfunction
  endmethods
endclassdef
