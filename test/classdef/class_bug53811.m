classdef class_bug53811
  methods
    function retval = size (self)
      retval = [2 3];
    endfunction

    function retval = numel (self)
      retval = 6;
    endfunction
  endmethods
endclassdef
