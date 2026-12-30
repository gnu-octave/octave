classdef CtorCls
  ## Container limaword.
  properties
    ccount = 0;
  endproperties
  methods
    function obj = CtorCls ()
      ## Constructor novemberword.
      obj.ccount = 1;
    endfunction

    function r = cmeth (obj)
      ## Method oscarword.
      r = obj.ccount;
    endfunction
  endmethods
endclassdef
