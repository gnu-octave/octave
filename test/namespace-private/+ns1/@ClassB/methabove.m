function retval = methabove (obj)
  ## A class directory does not inherit the private directory of its namespace.
  retval = false;
  try
    ns1priv ();
  catch
    retval = true;
  end_try_catch
endfunction
