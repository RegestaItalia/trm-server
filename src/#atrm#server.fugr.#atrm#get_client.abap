FUNCTION /atrm/get_client.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  EXPORTING
*"     VALUE(CLIENT) TYPE  MANDT
*"     VALUE(CCCORACTIV) TYPE  CCCORACTIV
*"  EXCEPTIONS
*"      TRM_RFC_UNAUTHORIZED
*"----------------------------------------------------------------------
  PERFORM check_auth.

  CALL METHOD /atrm/cl_utilities=>get_client
    IMPORTING client     = client
              cccoractiv = cccoractiv.
ENDFUNCTION.
