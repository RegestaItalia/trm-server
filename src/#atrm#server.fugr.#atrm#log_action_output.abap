FUNCTION /atrm/log_action_output.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(ACTION_ID) TYPE  /ATRM/LOG_ACTION_ID
*"     VALUE(LINES) TYPE  /ATRM/LOG_OUT_T
*"  EXCEPTIONS
*"      TRM_RFC_UNAUTHORIZED
*"      INVALID_INPUT
*"      ENQUEUE_ERROR
*"      NOT_FOUND
*"      INSERT_ERROR
*"      GENERIC
*"----------------------------------------------------------------------
  PERFORM check_auth.
  TRY.
      CALL METHOD ('/ATRM/CL_ACTION_OUTPUT')=>('ADD_LINES')
        EXPORTING iv_action_id = action_id
                  it_lines     = lines.
    CATCH /atrm/cx_exception INTO go_exc.
      PERFORM handle_exception.
  ENDTRY.
ENDFUNCTION.
