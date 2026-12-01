classdef CtorSum < int32
  methods
    function obj = CtorSum (x, y)
      obj@int32 (x + y);
    endfunction
  endmethods

  enumeration
    A (1, 1)
    B (1, 3)
    C (2, 2)
  endenumeration
endclassdef
