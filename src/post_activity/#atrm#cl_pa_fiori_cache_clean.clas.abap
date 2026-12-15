"! <p>
"! Post activity: cleans the Fiori caches and recalculates the UI5
"! application index, so that users get the new version of the Fiori
"! applications and OData services installed with the package.
"! </p>
"! <p>
"! Parameters: UI5_REPOSITORY (optional) is the UI5 repository (BSP
"! application) whose application index is recalculated; when empty, the
"! whole index is recalculated, which can take long and returns a warning.
"! </p>
"! <p>
"! PRE: none, EXECUTE always runs.
"! </p>
"! <p>
"! EXECUTE: deletes the UI2 cache in all clients (the work of report
"! /UI2/DELETE_CACHE_AFTER_IMP, which cannot be submitted because it opens a
"! popup), then submits /UI2/INVALIDATE_CLIENT_CACHES,
"! /UI5/APP_INDEX_CALCULATE, /UI5/DEL_ODATA_METADATA_CACHE,
"! /IWFND/R_MED_CACHE_CLEANUP and /IWBEP/R_MGW_MED_CACHE_CLEANUP, and returns
"! their messages.
"! </p>
"! <p>
"! Notes: /UI2/CL_CACHE_HANDLER is called dynamically. On a system without
"! the UI2, UI5 or Gateway components the activity fails at the first
"! missing step.
"! </p>
CLASS /atrm/cl_pa_fiori_cache_clean DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPE-POOLS abap.

    CONSTANTS trm_pa TYPE flag VALUE 'X'. "#EC NOTEXT

    TYPES: ty_ui5_repository_ui TYPE c LENGTH 30.

    "! Cleans the caches and recalculates the UI5 application index.
    "! @parameter ui5_repository     | UI5 repository to restrict the index calculation to (default: all)
    "! @parameter messages           | Messages for the install log
    "! @raising   /atrm/cx_exception | Raised when a cleanup step cannot run
    CLASS-METHODS execute
      IMPORTING !ui5_repository TYPE ty_ui5_repository_ui OPTIONAL
      EXPORTING !messages       TYPE /atrm/symsg_tab
      RAISING   /atrm/cx_exception.

  PROTECTED SECTION.

  PRIVATE SECTION.
    CLASS-METHODS submit
      IMPORTING report    TYPE raldb_repo
                selection TYPE rsparams_tt OPTIONAL
      CHANGING  messages  TYPE /atrm/symsg_tab
      RAISING   /atrm/cx_exception.
ENDCLASS.


CLASS /atrm/cl_pa_fiori_cache_clean IMPLEMENTATION.
  METHOD execute.
    DATA: lt_seltab    TYPE rsparams_tt,
          ls_selection LIKE LINE OF lt_seltab,
          ls_message   LIKE LINE OF messages,
          lr_deleted   TYPE REF TO data,
          lv_deleted   TYPE i,
          lv_count     TYPE c LENGTH 10,
          lv_text      TYPE string,
          root         TYPE REF TO cx_root.
    FIELD-SYMBOLS <lt_deleted> TYPE ANY TABLE.

    " Same work as report /UI2/DELETE_CACHE_AFTER_IMP, which can't be submitted
    " here: it asks for confirmation with POPUP_TO_CONFIRM, and a popup in an
    " RFC session dumps with DYNPRO_SEND_IN_BACKGROUND
    TRY.
        CREATE DATA lr_deleted TYPE ('\CLASS=/UI2/CL_CACHE_HANDLER\TYPE=TY_T_CACHE_KEY').
        ASSIGN lr_deleted->* TO <lt_deleted>.
        CALL METHOD ('/UI2/CL_CACHE_HANDLER')=>('API_DELETE_FROM_CACHE')
          EXPORTING iv_all_clients = abap_true
          RECEIVING rt_deleted_key = <lt_deleted>.
        lv_deleted = lines( <lt_deleted> ).
        lv_count = lv_deleted.
        CONDENSE lv_count.
        CONCATENATE 'Deleted' lv_count 'UI2 cache entries' INTO lv_text SEPARATED BY space.
        CLEAR ls_message.
        cl_message_helper=>set_msg_vars_for_clike( lv_text ).
        MOVE-CORRESPONDING sy TO ls_message.
        ls_message-msgty = 'S'.
        APPEND ls_message TO messages.
      CATCH cx_root INTO root.
        /atrm/cx_exception=>raise( io_root   = root
                                   iv_reason = /atrm/cx_exception=>c_reason-pa_dynamic ).
    ENDTRY.

    CLEAR lt_seltab.
    CLEAR ls_selection.
    ls_selection-selname = 'GV_ALL'.
    ls_selection-kind    = 'P'.
    ls_selection-low     = 'X'.
    APPEND ls_selection TO lt_seltab.
    submit( EXPORTING report    = '/UI2/INVALIDATE_CLIENT_CACHES'
                      selection = lt_seltab
            CHANGING  messages  = messages ).

    CLEAR lt_seltab.
    IF ui5_repository IS INITIAL.
      CLEAR ls_message.
      cl_message_helper=>set_msg_vars_for_clike( 'Full UI5 repository calculation!' ).
      MOVE-CORRESPONDING sy TO ls_message.
      ls_message-msgty = 'W'.
      APPEND ls_message TO messages.
      CLEAR ls_selection.
      ls_selection-selname = 'P_ALL'.
      ls_selection-kind    = 'P'.
      ls_selection-low     = 'X'.
      APPEND ls_selection TO lt_seltab.
      CLEAR ls_selection.
      ls_selection-selname = 'P_REPO'.
      ls_selection-kind    = 'P'.
      APPEND ls_selection TO lt_seltab.
    ELSE.
      CLEAR ls_selection.
      ls_selection-selname = 'P_ALL'.
      ls_selection-kind    = 'P'.
      ls_selection-low     = ' '.
      APPEND ls_selection TO lt_seltab.
      CLEAR ls_selection.
      ls_selection-selname = 'P_REPO'.
      ls_selection-kind    = 'P'.
      ls_selection-low     = ui5_repository.
      APPEND ls_selection TO lt_seltab.
    ENDIF.
    CLEAR ls_selection.
    ls_selection-selname = 'P_DISTL'.
    ls_selection-kind    = 'P'.
    APPEND ls_selection TO lt_seltab.
    submit( EXPORTING report    = '/UI5/APP_INDEX_CALCULATE'
                      selection = lt_seltab
            CHANGING  messages  = messages ).

    CLEAR lt_seltab.
    submit( EXPORTING report    = '/UI5/DEL_ODATA_METADATA_CACHE'
                      selection = lt_seltab
            CHANGING  messages  = messages ).

    CLEAR lt_seltab.
    CLEAR ls_selection.
    ls_selection-selname = 'ALLPROXY'.
    ls_selection-kind    = 'P'.
    ls_selection-low     = 'X'.
    APPEND ls_selection TO lt_seltab.
    CLEAR ls_selection.
    ls_selection-selname = 'ALLMODEL'.
    ls_selection-kind    = 'P'.
    ls_selection-low     = 'X'.
    APPEND ls_selection TO lt_seltab.
    submit( EXPORTING report    = '/IWFND/R_MED_CACHE_CLEANUP'
                      selection = lt_seltab
            CHANGING  messages  = messages ).

    CLEAR lt_seltab.
    CLEAR ls_selection.
    ls_selection-selname = 'ALLMODEL'.
    ls_selection-kind    = 'P'.
    ls_selection-low     = 'X'.
    APPEND ls_selection TO lt_seltab.
    submit( EXPORTING report    = '/IWBEP/R_MGW_MED_CACHE_CLEANUP'
                      selection = lt_seltab
            CHANGING  messages  = messages ).
  ENDMETHOD.

  METHOD submit.
    DATA: lv_report    LIKE report,
          lv_message   TYPE string,
          ls_selection LIKE LINE OF selection,
          lt_seltab    TYPE rsparams_tt.

    lv_report = report.
    TRANSLATE lv_report TO UPPER CASE.
    CALL FUNCTION 'RS_REFRESH_FROM_SELECTOPTIONS'
      EXPORTING  curr_report     = lv_report
      TABLES     selection_table = lt_seltab
      EXCEPTIONS not_found       = 1
                 no_report       = 2
                 OTHERS          = 3.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( iv_reason = /atrm/cx_exception=>c_reason-pa_exception ).
    ENDIF.
    LOOP AT selection INTO ls_selection.
      READ TABLE lt_seltab TRANSPORTING NO FIELDS WITH KEY selname = ls_selection-selname
                                                           kind    = ls_selection-kind.
      IF sy-subrc <> 0.
        CONCATENATE 'Report' lv_report 'selection' ls_selection-selname 'kind' ls_selection-kind 'not allowed' INTO lv_message SEPARATED BY space.
        /atrm/cx_exception=>raise( iv_message = lv_message
                                   iv_reason  = /atrm/cx_exception=>c_reason-pa_exception ).
      ENDIF.
    ENDLOOP.
    SUBMIT (lv_report) WITH SELECTION-TABLE selection EXPORTING LIST TO MEMORY AND RETURN.
    CALL METHOD ('/ATRM/CL_UTILITIES')=>('APPEND_MESSAGES_FROM_MEMORY')
      CHANGING messages = messages.
  ENDMETHOD.
ENDCLASS.
