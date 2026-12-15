"! <p>
"! Post activity: regenerates the SAP_ALL profile, so that it contains the
"! authorization objects installed with the package.
"! </p>
"! <p>
"! Parameters: none.
"! </p>
"! <p>
"! PRE: none, EXECUTE always runs.
"! </p>
"! <p>
"! EXECUTE: submits report AGR_REGENERATE_SAP_ALL and returns its messages.
"! </p>
"! <p>
"! Notes: the profile is regenerated in the client of the TRM connection
"! only.
"! </p>
CLASS /atrm/cl_pa_sap_all_regen DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    CONSTANTS trm_pa TYPE flag VALUE 'X'. "#EC NOTEXT

    "! Regenerates the SAP_ALL profile.
    "! @parameter messages           | Messages for the install log
    "! @raising   /atrm/cx_exception | Raised when the report cannot run
    CLASS-METHODS execute
      EXPORTING !messages TYPE /atrm/symsg_tab
      RAISING   /atrm/cx_exception.

  PROTECTED SECTION.

  PRIVATE SECTION.
    CLASS-METHODS submit
      IMPORTING report    TYPE raldb_repo
                selection TYPE rsparams_tt OPTIONAL
      CHANGING  messages  TYPE /atrm/symsg_tab
      RAISING   /atrm/cx_exception.
ENDCLASS.


CLASS /atrm/cl_pa_sap_all_regen IMPLEMENTATION.
  METHOD execute.
    submit( EXPORTING report   = 'AGR_REGENERATE_SAP_ALL'
            CHANGING  messages = messages ).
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
