function tf = isequaln (lhs, rhs)
  tf = isnumeric (lhs) && isscalar (lhs) && lhs == 5 ...
       && isa (rhs, "isequal_order_oldstyle_68121");
endfunction
