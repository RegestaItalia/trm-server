"! @parameter tabname | <p class="shorttext synchronized" lang="en">Buffered table</p>
FUNCTION /ATRM/RESET_TABLE_BUFFER.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(TABNAME) TYPE  TABNAME
*"  EXCEPTIONS
*"      TRM_RFC_UNAUTHORIZED
*"      GENERIC
*"----------------------------------------------------------------------
  PERFORM check_auth.

  TRY.
      /atrm/cl_utilities=>reset_table_buffer( tabname ).
    CATCH /atrm/cx_exception INTO go_exc.
      PERFORM handle_exception.
  ENDTRY.

ENDFUNCTION.
