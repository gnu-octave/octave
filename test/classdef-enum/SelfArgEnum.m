classdef SelfArgEnum
  properties
    V
  endproperties

  methods
    function obj = SelfArgEnum (x)
      if (isnumeric (x) && x < 0)
        error ("negative value");
      endif
      obj.V = x;
    endfunction
  endmethods

  enumeration
    B (1)
    A (SelfArgEnum.B)
    C (-1)
  endenumeration
endclassdef
