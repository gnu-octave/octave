function tf = isequaln (lhs, rhs)
  tf = isa (lhs, "isequal_order_oldstyle_68121") ...
       && isa (rhs, "isequal_superior_oldstyle_68121");
endfunction
