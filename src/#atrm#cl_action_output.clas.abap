CLASS /atrm/cl_action_output DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPE-POOLS abap.
    TYPES: BEGIN OF ty_parts,
             msgv1 TYPE symsgv,
             msgv2 TYPE symsgv,
             msgv3 TYPE symsgv,
             msgv4 TYPE symsgv,
           END OF ty_parts.
    TYPES ty_texts TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

    CONSTANTS:
      " Application log (SLG1) object and subobject of the full output of TRM actions.
      c_object            TYPE balobj_d   VALUE '/ATRM/LOG',
      c_subobject         TYPE balsubobj  VALUE 'ACTION',
      " TVARVC parameter with the days a full output is kept.
      c_retention_param   TYPE rvari_vnam VALUE '/ATRM/LOG_RETENTION_DAYS',
      c_default_retention TYPE i          VALUE 7,
      c_max_retention     TYPE i          VALUE 3650,
      " Characters of a message the log display (an ALV grid) can show.
      c_max_msg_length    TYPE i          VALUE 128.

    "! Appends lines to the full output of a TRM action: an application log with the action ID as external
    "! number, created at the first call, deleted after the retention days. Expired outputs are deleted.
    CLASS-METHODS add_lines
      IMPORTING iv_action_id TYPE /atrm/log_action_id
                it_lines     TYPE /atrm/log_out_t
      RAISING   /atrm/cx_exception.

    "! Application log number of the full output of a TRM action, initial if there's none.
    CLASS-METHODS get_lognumber
      IMPORTING iv_action_id        TYPE /atrm/log_action_id
      RETURNING VALUE(rv_lognumber) TYPE balognr.

    "! Days a full output is kept: TVARVC parameter /ATRM/LOG_RETENTION_DAYS, 7 when missing or invalid.
    CLASS-METHODS get_retention_days
      RETURNING VALUE(rv_days) TYPE i.

    "! Days from a TVARVC value: the default when not a positive number, at most 3650.
    CLASS-METHODS parse_retention_days
      IMPORTING iv_value       TYPE clike
      RETURNING VALUE(rv_days) TYPE i.

    "! Application log message of an output line.
    CLASS-METHODS to_msg
      IMPORTING is_line       TYPE /atrm/log_out
      RETURNING VALUE(rs_msg) TYPE bal_s_msg.

    "! Splits a text into the 4 message variables of a free text message, 50 characters each.
    CLASS-METHODS split_text
      IMPORTING iv_text         TYPE clike
      RETURNING VALUE(rs_parts) TYPE ty_parts.

    "! Wraps a text into lines the log display shows whole: at the last space of a line when there's
    "! one in its second half, else after 128 characters. An empty text is one empty line.
    CLASS-METHODS wrap_text
      IMPORTING iv_text         TYPE clike
      RETURNING VALUE(rt_texts) TYPE ty_texts.

  PRIVATE SECTION.
    CLASS-METHODS ensure_object.
    CLASS-METHODS purge_expired.

    CLASS-METHODS enqueue_action
      IMPORTING iv_action_id TYPE /atrm/log_action_id
      RAISING   /atrm/cx_exception.

    CLASS-METHODS dequeue_action
      IMPORTING iv_action_id TYPE /atrm/log_action_id.
ENDCLASS.


CLASS /atrm/cl_action_output IMPLEMENTATION.
  METHOD enqueue_action.
    DATA lv_varkey TYPE rstable-varkey.

    lv_varkey = iv_action_id.
    CALL FUNCTION 'ENQUEUE_E_TABLE'
      EXPORTING  tabname        = '/ATRM/LOG_ACT'
                 varkey         = lv_varkey
      EXCEPTIONS foreign_lock   = 1
                 system_failure = 2
                 OTHERS         = 3.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( iv_reason  = /atrm/cx_exception=>c_reason-enqueue_error
                                 iv_message = 'TRM action log entry is busy' ).
    ENDIF.
  ENDMETHOD.

  METHOD dequeue_action.
    DATA lv_varkey TYPE rstable-varkey.

    lv_varkey = iv_action_id.
    CALL FUNCTION 'DEQUEUE_E_TABLE'
      EXPORTING tabname = '/ATRM/LOG_ACT'
                varkey  = lv_varkey.
  ENDMETHOD.

  METHOD get_lognumber.
    DATA lv_extnumber TYPE balnrext.

    lv_extnumber = iv_action_id.
    SELECT lognumber FROM balhdr
      INTO rv_lognumber
      UP TO 1 ROWS
      WHERE object    = c_object
        AND subobject = c_subobject
        AND extnumber = lv_extnumber
      ORDER BY lognumber.
    ENDSELECT.
    IF sy-subrc <> 0.
      CLEAR rv_lognumber.
    ENDIF.
  ENDMETHOD.

  METHOD get_retention_days.
    DATA lv_low TYPE tvarvc-low.

    SELECT SINGLE low FROM tvarvc
      INTO lv_low
      WHERE name = c_retention_param
        AND type = 'P'
        AND numb = '0000'.
    IF sy-subrc <> 0.
      CLEAR lv_low.
    ENDIF.
    rv_days = parse_retention_days( lv_low ).
  ENDMETHOD.

  METHOD parse_retention_days.
    DATA lv_value TYPE string.

    lv_value = iv_value.
    CONDENSE lv_value NO-GAPS.
    rv_days = c_default_retention.
    IF lv_value IS INITIAL OR strlen( lv_value ) > 9 OR lv_value CN '0123456789'.
      RETURN.
    ENDIF.
    rv_days = lv_value.
    IF rv_days <= 0.
      rv_days = c_default_retention.
    ELSEIF rv_days > c_max_retention.
      rv_days = c_max_retention.
    ENDIF.
  ENDMETHOD.

  METHOD split_text.
    DATA: lv_rest TYPE string,
          lv_len  TYPE i.

    " The log display pads every variable to its 50 characters: cutting at a space would show
    " a gap, so every variable but the last is filled completely.
    lv_rest = iv_text.
    lv_len = strlen( lv_rest ).
    IF lv_len > 0.
      rs_parts-msgv1 = lv_rest.
    ENDIF.
    IF lv_len > 50.
      rs_parts-msgv2 = lv_rest+50.
    ENDIF.
    IF lv_len > 100.
      rs_parts-msgv3 = lv_rest+100.
    ENDIF.
    IF lv_len > 150.
      rs_parts-msgv4 = lv_rest+150.
    ENDIF.
  ENDMETHOD.

  METHOD wrap_text.
    CONSTANTS lc_min_break TYPE i VALUE 64.
    DATA: lv_rest TYPE string,
          lv_part TYPE string,
          lv_len  TYPE i,
          lv_cut  TYPE i,
          lv_next TYPE i,
          lv_char TYPE c LENGTH 1.

    lv_rest = iv_text.
    DO.
      lv_len = strlen( lv_rest ).
      IF lv_len <= c_max_msg_length.
        IF lv_rest IS NOT INITIAL OR rt_texts IS INITIAL.
          APPEND lv_rest TO rt_texts.
        ENDIF.
        EXIT.
      ENDIF.
      " The last space that keeps at least half a line on this one.
      lv_cut = c_max_msg_length.
      WHILE lv_cut > lc_min_break.
        lv_char = lv_rest+lv_cut(1).
        IF lv_char = space.
          EXIT.
        ENDIF.
        lv_cut = lv_cut - 1.
      ENDWHILE.
      IF lv_cut > lc_min_break.
        lv_part = lv_rest(lv_cut).
        lv_next = lv_cut + 1.
      ELSE.
        lv_part = lv_rest(c_max_msg_length).
        lv_next = c_max_msg_length.
      ENDIF.
      APPEND lv_part TO rt_texts.
      lv_rest = lv_rest+lv_next.
    ENDDO.
  ENDMETHOD.

  METHOD to_msg.
    DATA ls_parts TYPE ty_parts.

    rs_msg-msgid = 'BL'.
    rs_msg-msgno = '001'.
    CASE is_line-line_type.
      WHEN 'ERR'.
        rs_msg-msgty     = 'E'.
        rs_msg-probclass = '1'.
      WHEN 'WARN'.
        rs_msg-msgty     = 'W'.
        rs_msg-probclass = '2'.
      WHEN 'OK'.
        rs_msg-msgty     = 'S'.
        rs_msg-probclass = '3'.
      WHEN OTHERS.
        rs_msg-msgty     = 'I'.
        rs_msg-probclass = '3'.
    ENDCASE.
    IF is_line-debug = abap_true.
      rs_msg-probclass = '4'.
    ENDIF.
    IF is_line-cont = abap_true.
      rs_msg-detlevel = '2'.
    ELSE.
      rs_msg-detlevel = '1'.
    ENDIF.
    rs_msg-time_stmp = is_line-logged_at.
    ls_parts = split_text( is_line-text ).
    rs_msg-msgv1 = ls_parts-msgv1.
    rs_msg-msgv2 = ls_parts-msgv2.
    rs_msg-msgv3 = ls_parts-msgv3.
    rs_msg-msgv4 = ls_parts-msgv4.
  ENDMETHOD.

  METHOD ensure_object.
    " The log object is registered here, not shipped: an APLO object can't be imported on every release.
    DATA: ls_balobj  TYPE balobj,
          ls_balobjt TYPE balobjt,
          lt_balobjt TYPE STANDARD TABLE OF balobjt,
          ls_balsub  TYPE balsub,
          ls_balsubt TYPE balsubt,
          lt_balsubt TYPE STANDARD TABLE OF balsubt.

    SELECT SINGLE * FROM balsub
      INTO ls_balsub
      WHERE object = c_object AND subobject = c_subobject.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.
    CLEAR ls_balobj.
    ls_balobj-object = c_object.
    INSERT balobj FROM ls_balobj.                       "#EC CI_SUBRC
    " The object name is the same in every language.
    ls_balobjt-object = c_object.
    ls_balobjt-objtxt = 'TRM (Transport Request Manager)'.  "#EC NOTEXT
    ls_balobjt-spras  = 'E'.
    APPEND ls_balobjt TO lt_balobjt.
    ls_balobjt-spras = 'D'.
    APPEND ls_balobjt TO lt_balobjt.
    ls_balobjt-spras = 'F'.
    APPEND ls_balobjt TO lt_balobjt.
    ls_balobjt-spras = 'I'.
    APPEND ls_balobjt TO lt_balobjt.
    INSERT balobjt FROM TABLE lt_balobjt ACCEPTING DUPLICATE KEYS.
    CLEAR ls_balsub.
    ls_balsub-object    = c_object.
    ls_balsub-subobject = c_subobject.
    INSERT balsub FROM ls_balsub.                       "#EC CI_SUBRC
    ls_balsubt-object    = c_object.
    ls_balsubt-subobject = c_subobject.
    ls_balsubt-spras     = 'E'.
    ls_balsubt-subobjtxt = 'TRM action output'.           "#EC NOTEXT
    APPEND ls_balsubt TO lt_balsubt.
    ls_balsubt-spras     = 'D'.
    ls_balsubt-subobjtxt = 'TRM-Aktionsausgabe'.          "#EC NOTEXT
    APPEND ls_balsubt TO lt_balsubt.
    ls_balsubt-spras     = 'F'.
    ls_balsubt-subobjtxt = 'Sortie des actions TRM'.      "#EC NOTEXT
    APPEND ls_balsubt TO lt_balsubt.
    ls_balsubt-spras     = 'I'.
    ls_balsubt-subobjtxt = 'Output delle azioni TRM'.     "#EC NOTEXT
    APPEND ls_balsubt TO lt_balsubt.
    INSERT balsubt FROM TABLE lt_balsubt ACCEPTING DUPLICATE KEYS.
  ENDMETHOD.

  METHOD purge_expired.
    DATA lt_headers TYPE balhdr_t.

    SELECT * FROM balhdr
      INTO TABLE lt_headers
      UP TO 1000 ROWS
      WHERE object      = c_object
        AND aldate_del  < sy-datum
        AND aldate_del <> '00000000'.
    IF lt_headers IS INITIAL.
      RETURN.
    ENDIF.
    CALL FUNCTION 'BAL_DB_DELETE'
      EXPORTING  i_t_logs_to_delete = lt_headers
                 i_with_commit_work = abap_true
      EXCEPTIONS OTHERS             = 1.
    IF sy-subrc <> 0.
      ROLLBACK WORK.                                   "#EC CI_ROLLBACK
    ENDIF.
  ENDMETHOD.

  METHOD add_lines.
    DATA: ls_log        TYPE bal_s_log,
          ls_msg        TYPE bal_s_msg,
          ls_line       TYPE /atrm/log_out,
          lv_handle     TYPE balloghndl,
          lt_handles    TYPE bal_t_logh,
          lt_lognumbers TYPE bal_t_logn,
          lv_lognumber  TYPE balognr,
          lv_action_id  TYPE /atrm/log_action_id,
          ls_part       TYPE /atrm/log_out,
          lt_texts      TYPE ty_texts,
          lv_text       TYPE string,
          lv_full       TYPE abap_bool,
          lv_days       TYPE i,
          lo_error      TYPE REF TO /atrm/cx_exception,
          lo_root       TYPE REF TO cx_root.

    IF iv_action_id IS INITIAL.
      /atrm/cx_exception=>raise( iv_reason  = /atrm/cx_exception=>c_reason-invalid_input
                                 iv_message = 'Action ID is required' ).
    ENDIF.
    IF it_lines IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE action_id FROM /atrm/log_act INTO lv_action_id WHERE action_id = iv_action_id.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( iv_reason  = /atrm/cx_exception=>c_reason-not_found
                                 iv_message = 'TRM action log entry not found' ).
    ENDIF.

    enqueue_action( iv_action_id ).
    TRY.
        ensure_object( ).
        lv_lognumber = get_lognumber( iv_action_id ).
        IF lv_lognumber IS NOT INITIAL.
          APPEND lv_lognumber TO lt_lognumbers.
          CALL FUNCTION 'BAL_DB_LOAD'
            EXPORTING  i_t_lognumber  = lt_lognumbers
            IMPORTING  e_t_log_handle = lt_handles
            EXCEPTIONS OTHERS         = 1.
          IF sy-subrc = 0.
            READ TABLE lt_handles INTO lv_handle INDEX 1.
          ENDIF.
          IF lv_handle IS INITIAL.
            /atrm/cx_exception=>raise( iv_reason  = /atrm/cx_exception=>c_reason-generic
                                       iv_message = 'Could not load the TRM action output log' ).
          ENDIF.
        ELSE.
          ls_log-object    = c_object.
          ls_log-subobject = c_subobject.
          ls_log-extnumber = iv_action_id.
          ls_log-aluser    = sy-uname.
          ls_log-alprog    = sy-repid.
          lv_days = get_retention_days( ).
          ls_log-aldate_del = sy-datum + lv_days.
          ls_log-del_before = space.
          CALL FUNCTION 'BAL_LOG_CREATE'
            EXPORTING  i_s_log      = ls_log
            IMPORTING  e_log_handle = lv_handle
            EXCEPTIONS OTHERS       = 1.
          IF sy-subrc <> 0.
            /atrm/cx_exception=>raise( iv_reason  = /atrm/cx_exception=>c_reason-generic
                                       iv_message = 'Could not create the TRM action output log' ).
          ENDIF.
        ENDIF.

        LOOP AT it_lines INTO ls_line.
          " A line longer than the display shows goes on in continuation messages.
          lt_texts = wrap_text( ls_line-text ).
          LOOP AT lt_texts INTO lv_text.
            ls_part = ls_line.
            ls_part-text = lv_text.
            IF sy-tabix > 1.
              ls_part-cont = abap_true.
            ENDIF.
            ls_msg = to_msg( ls_part ).
            CALL FUNCTION 'BAL_LOG_MSG_ADD'
              EXPORTING  i_log_handle = lv_handle
                         i_s_msg      = ls_msg
              EXCEPTIONS log_is_full  = 1
                         OTHERS       = 2.
            IF sy-subrc = 1.
              lv_full = abap_true.
              EXIT.
            ELSEIF sy-subrc <> 0.
              /atrm/cx_exception=>raise( iv_reason  = /atrm/cx_exception=>c_reason-generic
                                         iv_message = 'Could not add a line to the TRM action output log' ).
            ENDIF.
          ENDLOOP.
          IF lv_full = abap_true.
            EXIT.
          ENDIF.
        ENDLOOP.

        CLEAR lt_handles.
        APPEND lv_handle TO lt_handles.
        CALL FUNCTION 'BAL_DB_SAVE'
          EXPORTING  i_t_log_handle = lt_handles
          EXCEPTIONS OTHERS         = 1.
        IF sy-subrc <> 0.
          /atrm/cx_exception=>raise( iv_reason  = /atrm/cx_exception=>c_reason-insert_error
                                     iv_message = 'Could not save the TRM action output log' ).
        ENDIF.
        COMMIT WORK AND WAIT.
        CALL FUNCTION 'BAL_LOG_REFRESH'
          EXPORTING  i_log_handle = lv_handle
          EXCEPTIONS OTHERS       = 1.                           "#EC CI_SUBRC
      CATCH /atrm/cx_exception INTO lo_error.
        ROLLBACK WORK.                                 "#EC CI_ROLLBACK
        IF lv_handle IS NOT INITIAL.
          CALL FUNCTION 'BAL_LOG_REFRESH'
            EXPORTING  i_log_handle = lv_handle
            EXCEPTIONS OTHERS       = 1.                         "#EC CI_SUBRC
        ENDIF.
        dequeue_action( iv_action_id ).
        RAISE EXCEPTION lo_error.
      CATCH cx_root INTO lo_root.
        ROLLBACK WORK.                                 "#EC CI_ROLLBACK
        IF lv_handle IS NOT INITIAL.
          CALL FUNCTION 'BAL_LOG_REFRESH'
            EXPORTING  i_log_handle = lv_handle
            EXCEPTIONS OTHERS       = 1.                         "#EC CI_SUBRC
        ENDIF.
        dequeue_action( iv_action_id ).
        /atrm/cx_exception=>raise( iv_reason = /atrm/cx_exception=>c_reason-generic
                                   io_root   = lo_root ).
    ENDTRY.
    dequeue_action( iv_action_id ).
    " Retention doesn't depend on SBAL_DELETE being scheduled.
    purge_expired( ).
  ENDMETHOD.
ENDCLASS.
