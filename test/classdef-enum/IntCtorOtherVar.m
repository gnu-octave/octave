classdef IntCtorOtherVar < int32
  methods
    function obj = IntCtorOtherVar (x)
      y = obj;
      y@int32 (x);
    endfunction
  endmethods

  enumeration
    A (1)
  endenumeration
endclassdef
