function retval = callabove ()
  ## A nested namespace must not see the enclosing namespace private directory.
  retval = false;
  try
    ns1priv ();
  catch
    retval = true;
  end_try_catch
endfunction
