classdef IntCtorTwice < int32
  methods
    function obj = IntCtorTwice (x)
      obj@int32 (x);
      obj@int32 (x + 1);
    endfunction
  endmethods

  enumeration
    A (1)
  endenumeration
endclassdef
