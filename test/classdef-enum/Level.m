classdef Level < int32
  enumeration
    Low (1)
    High (10)
  endenumeration

  methods
    function r = twice (obj)
      r = obj * 2;
    endfunction
  endmethods
endclassdef
