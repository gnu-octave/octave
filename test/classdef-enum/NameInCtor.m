classdef NameInCtor
  properties
    P
  endproperties

  methods
    function obj = NameInCtor (k)
      obj.P = k;
      if (k == 1)
        obj.P = NameInCtor ("B");
      endif
    endfunction
  endmethods

  enumeration
    A (1)
    B (2)
  endenumeration
endclassdef
