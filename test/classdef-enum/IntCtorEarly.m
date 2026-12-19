classdef IntCtorEarly < int32
  methods
    function obj = IntCtorEarly (x)
      tf = (obj == 1);
      obj@int32 (x);
    endfunction
  endmethods

  enumeration
    A (1)
  endenumeration
endclassdef
