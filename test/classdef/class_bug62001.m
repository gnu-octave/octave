classdef class_bug62001
  methods (Static)
    function retval = ls ()
      retval = 1;
    endfunction
  endmethods
  methods (Static, Access = private)
    function retval = hidden ()
      retval = 2;
    endfunction
  endmethods
endclassdef
