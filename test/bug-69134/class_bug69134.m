## Unless noted, an operator method returns, in each output, the number of
## outputs that it is called for, and nothing if there are none.

classdef class_bug69134

  methods

    function varargout = plus (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = minus (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = times (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = rdivide (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = ldivide (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = mldivide (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = power (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    ## The number of outputs, then whether the first output is used.
    function [n, wanted] = mpower (varargin)
      n = nargout;
      wanted = isargout (1);
    endfunction

    function varargout = lt (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = le (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = gt (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = ge (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = eq (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = ne (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = and (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = or (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = not (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = uplus (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = uminus (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    ## Whether the first output is used, then the number of outputs.
    function [wanted, n] = transpose (varargin)
      wanted = isargout (1);
      n = nargout;
    endfunction

    function varargout = ctranspose (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = colon (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    function varargout = horzcat (varargin)
      varargout(1:nargout) = {nargout};
    endfunction

    ## The number of outputs, then the operand that is not an object.
    function [n, val] = mtimes (a, b)
      n = nargout;
      if (isobject (a))
        val = b;
      else
        val = a;
      endif
    endfunction

    ## A method with one output.
    function r = mrdivide (a, b)
      r = nargout;
    endfunction

  endmethods

endclassdef
