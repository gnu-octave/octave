classdef LazyFail
  methods
    function obj = LazyFail (k)
      if (k == 2)
        error ("member two fails");
      endif
    endfunction
  endmethods

  enumeration
    Good (1)
    Bad (2)
  endenumeration
endclassdef
