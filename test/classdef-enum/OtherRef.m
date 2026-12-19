classdef OtherRef
  properties
    P
  endproperties

  methods
    function obj = OtherRef (k)
      obj.P = k;
      if (k == 2)
        obj.P = OtherRef.X;
      elseif (k == 3)
        obj.P = OtherRef.W;
      endif
    endfunction
  endmethods

  enumeration
    X (1)
    Y (2)
    Z (3)
    W (4)
  endenumeration
endclassdef
