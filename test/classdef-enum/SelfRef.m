classdef SelfRef
  properties
    P
  endproperties

  methods
    function obj = SelfRef ()
      obj.P = SelfRef.A;
    endfunction
  endmethods

  enumeration
    A
  endenumeration
endclassdef
