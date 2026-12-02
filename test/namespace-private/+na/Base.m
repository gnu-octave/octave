classdef Base
  methods
    function retval = basepriv (obj)
      ## Resolved against the directory of this file, not the objects class.
      retval = napriv ();
    endfunction
  endmethods
endclassdef
