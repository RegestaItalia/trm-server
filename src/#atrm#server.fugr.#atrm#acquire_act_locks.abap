FUNCTION /atrm/acquire_act_locks.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(OWNER_TOKEN) TYPE  /ATRM/ACT_LOCK_OWNER_TOKEN
*"     VALUE(ACTION_NAME) TYPE  CHAR40
*"     VALUE(KEYS) TYPE  /ATRM/ACT_LOCK_T
*"  EXCEPTIONS
*"      TRM_RFC_UNAUTHORIZED
*"      INVALID_INPUT
*"      GENERIC
*"----------------------------------------------------------------------
  PERFORM check_auth.
  TRY.
      CALL METHOD ('/ATRM/CL_ACTION_LOCK')=>('ACQUIRE')
        EXPORTING it_keys        = keys
                  iv_owner_token = owner_token
                  iv_action_name = action_name.
    CATCH /atrm/cx_exception INTO go_exc.
      PERFORM handle_exception.
  ENDTRY.
ENDFUNCTION.
