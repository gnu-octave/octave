classdef wrap_bug64739
  properties
    v = 0;
  endproperties
  methods
    function obj = wrap_bug64739 (v)
      if (nargin > 0)
        obj.v = v;
      endif
    endfunction
  endmethods
endclassdef
