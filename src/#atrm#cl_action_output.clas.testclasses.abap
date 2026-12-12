CLASS ltcl_action_output DEFINITION FINAL FOR TESTING
  "#AU Risk_Level Harmless
  "#AU Duration Short
.

  PRIVATE SECTION.
    METHODS split_short_text            FOR TESTING.
    METHODS split_keeps_spaces          FOR TESTING.
    METHODS split_without_spaces        FOR TESTING.
    METHODS split_full_text             FOR TESTING.
    METHODS wrap_short_text             FOR TESTING.
    METHODS wrap_empty_text             FOR TESTING.
    METHODS wrap_at_space               FOR TESTING.
    METHODS wrap_without_space          FOR TESTING.
    METHODS retention_default           FOR TESTING.
    METHODS retention_value             FOR TESTING.
    METHODS retention_capped            FOR TESTING.
    METHODS msg_from_error_line         FOR TESTING.
    METHODS msg_from_debug_continuation FOR TESTING.

    METHODS repeat_100
      IMPORTING iv_char        TYPE c
      RETURNING VALUE(rv_text) TYPE string.
ENDCLASS.


CLASS ltcl_action_output IMPLEMENTATION.
  METHOD split_short_text.
    DATA ls_parts TYPE /atrm/cl_action_output=>ty_parts.

    ls_parts = /atrm/cl_action_output=>split_text( 'Installing package' ).
    cl_aunit_assert=>assert_equals( act = ls_parts-msgv1
                                    exp = 'Installing package' ).
    cl_aunit_assert=>assert_initial( act = ls_parts-msgv2 ).
  ENDMETHOD.

  METHOD split_keeps_spaces.
    DATA: ls_parts TYPE /atrm/cl_action_output=>ty_parts,
          lv_text  TYPE string.

    " 45 + space + 20 characters: cut after 50, not at the space, so the display shows no gap.
    CONCATENATE 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa' 'bbbbbbbbbbbbbbbbbbbb'
                INTO lv_text SEPARATED BY space.
    ls_parts = /atrm/cl_action_output=>split_text( lv_text ).
    cl_aunit_assert=>assert_equals( act = ls_parts-msgv1
                                    exp = 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa bbbb' ).
    cl_aunit_assert=>assert_equals( act = ls_parts-msgv2
                                    exp = 'bbbbbbbbbbbbbbbb' ).
  ENDMETHOD.

  METHOD split_without_spaces.
    DATA: ls_parts TYPE /atrm/cl_action_output=>ty_parts,
          lv_text  TYPE string.

    lv_text = '0123456789012345678901234567890123456789012345678901234567890123456789'.
    ls_parts = /atrm/cl_action_output=>split_text( lv_text ).
    cl_aunit_assert=>assert_equals( act = ls_parts-msgv1
                                    exp = '01234567890123456789012345678901234567890123456789' ).
    cl_aunit_assert=>assert_equals( act = ls_parts-msgv2
                                    exp = '01234567890123456789' ).
  ENDMETHOD.

  METHOD split_full_text.
    DATA: ls_parts TYPE /atrm/cl_action_output=>ty_parts,
          lv_text  TYPE /atrm/log_out_text,
          lv_word  TYPE string,
          lv_exp   TYPE symsgv.

    " 200 characters fill the 4 variables.
    lv_word = 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa'.
    CONCATENATE lv_word lv_word lv_word lv_word lv_word INTO lv_text SEPARATED BY space.
    ls_parts = /atrm/cl_action_output=>split_text( lv_text ).
    lv_exp = lv_text(50).
    cl_aunit_assert=>assert_equals( act = ls_parts-msgv1
                                    exp = lv_exp ).
    lv_exp = lv_text+50(50).
    cl_aunit_assert=>assert_equals( act = ls_parts-msgv2
                                    exp = lv_exp ).
    lv_exp = lv_text+150(50).
    cl_aunit_assert=>assert_equals( act = ls_parts-msgv4
                                    exp = lv_exp ).
  ENDMETHOD.

  METHOD wrap_short_text.
    DATA: lt_texts TYPE /atrm/cl_action_output=>ty_texts,
          lv_lines TYPE i.

    lt_texts = /atrm/cl_action_output=>wrap_text( 'Installing package' ).
    lv_lines = lines( lt_texts ).
    cl_aunit_assert=>assert_equals( act = lv_lines
                                    exp = 1 ).
    READ TABLE lt_texts WITH KEY table_line = `Installing package` TRANSPORTING NO FIELDS.
    cl_aunit_assert=>assert_subrc( act = sy-subrc
                                   exp = 0 ).
  ENDMETHOD.

  METHOD wrap_empty_text.
    DATA: lt_texts TYPE /atrm/cl_action_output=>ty_texts,
          lv_lines TYPE i.

    lt_texts = /atrm/cl_action_output=>wrap_text( '' ).
    lv_lines = lines( lt_texts ).
    cl_aunit_assert=>assert_equals( act = lv_lines
                                    exp = 1 ).
  ENDMETHOD.

  METHOD wrap_at_space.
    DATA: lt_texts TYPE /atrm/cl_action_output=>ty_texts,
          lv_a     TYPE string,
          lv_b     TYPE string,
          lv_text  TYPE string,
          lv_line  TYPE string,
          lv_lines TYPE i.

    " 100 + space + 50 characters: the space ends the first line.
    lv_a = repeat_100( 'a' ).
    lv_b = repeat_100( 'b' ).
    lv_b = lv_b(50).
    CONCATENATE lv_a lv_b INTO lv_text SEPARATED BY space.
    lt_texts = /atrm/cl_action_output=>wrap_text( lv_text ).
    lv_lines = lines( lt_texts ).
    cl_aunit_assert=>assert_equals( act = lv_lines
                                    exp = 2 ).
    READ TABLE lt_texts INTO lv_line INDEX 1.
    cl_aunit_assert=>assert_equals( act = lv_line
                                    exp = lv_a ).
    READ TABLE lt_texts INTO lv_line INDEX 2.
    cl_aunit_assert=>assert_equals( act = lv_line
                                    exp = lv_b ).
  ENDMETHOD.

  METHOD wrap_without_space.
    DATA: lt_texts TYPE /atrm/cl_action_output=>ty_texts,
          lv_text  TYPE string,
          lv_line  TYPE string,
          lv_lines TYPE i,
          lv_len   TYPE i.

    " 200 characters without spaces: cut after 128.
    lv_text = repeat_100( 'x' ).
    CONCATENATE lv_text lv_text INTO lv_text.
    lt_texts = /atrm/cl_action_output=>wrap_text( lv_text ).
    lv_lines = lines( lt_texts ).
    cl_aunit_assert=>assert_equals( act = lv_lines
                                    exp = 2 ).
    READ TABLE lt_texts INTO lv_line INDEX 1.
    lv_len = strlen( lv_line ).
    cl_aunit_assert=>assert_equals( act = lv_len
                                    exp = 128 ).
    READ TABLE lt_texts INTO lv_line INDEX 2.
    lv_len = strlen( lv_line ).
    cl_aunit_assert=>assert_equals( act = lv_len
                                    exp = 72 ).
  ENDMETHOD.

  METHOD repeat_100.
    DO 100 TIMES.
      CONCATENATE rv_text iv_char INTO rv_text.
    ENDDO.
  ENDMETHOD.

  METHOD retention_default.
    DATA lv_days TYPE i.

    lv_days = /atrm/cl_action_output=>parse_retention_days( '' ).
    cl_aunit_assert=>assert_equals( act = lv_days
                                    exp = 7 ).
    lv_days = /atrm/cl_action_output=>parse_retention_days( 'abc' ).
    cl_aunit_assert=>assert_equals( act = lv_days
                                    exp = 7 ).
    lv_days = /atrm/cl_action_output=>parse_retention_days( '0' ).
    cl_aunit_assert=>assert_equals( act = lv_days
                                    exp = 7 ).
    lv_days = /atrm/cl_action_output=>parse_retention_days( '-3' ).
    cl_aunit_assert=>assert_equals( act = lv_days
                                    exp = 7 ).
  ENDMETHOD.

  METHOD retention_value.
    DATA lv_days TYPE i.

    lv_days = /atrm/cl_action_output=>parse_retention_days( ' 30 ' ).
    cl_aunit_assert=>assert_equals( act = lv_days
                                    exp = 30 ).
  ENDMETHOD.

  METHOD retention_capped.
    DATA lv_days TYPE i.

    lv_days = /atrm/cl_action_output=>parse_retention_days( '99999' ).
    cl_aunit_assert=>assert_equals( act = lv_days
                                    exp = 3650 ).
  ENDMETHOD.

  METHOD msg_from_error_line.
    DATA: ls_line TYPE /atrm/log_out,
          ls_msg  TYPE bal_s_msg.

    ls_line-line_type = 'ERR '.
    ls_line-logged_at = '20261210105605.1234567'.
    ls_line-text      = 'Import failed'.
    ls_msg = /atrm/cl_action_output=>to_msg( ls_line ).
    cl_aunit_assert=>assert_equals( act = ls_msg-msgty
                                    exp = 'E' ).
    cl_aunit_assert=>assert_equals( act = ls_msg-probclass
                                    exp = '1' ).
    cl_aunit_assert=>assert_equals( act = ls_msg-detlevel
                                    exp = '1' ).
    cl_aunit_assert=>assert_equals( act = ls_msg-time_stmp
                                    exp = ls_line-logged_at ).
    cl_aunit_assert=>assert_equals( act = ls_msg-msgv1
                                    exp = 'Import failed' ).
  ENDMETHOD.

  METHOD msg_from_debug_continuation.
    DATA: ls_line TYPE /atrm/log_out,
          ls_msg  TYPE bal_s_msg.

    ls_line-line_type = 'WARN'.
    ls_line-debug     = abap_true.
    ls_line-cont      = abap_true.
    ls_line-text      = 'more'.
    ls_msg = /atrm/cl_action_output=>to_msg( ls_line ).
    cl_aunit_assert=>assert_equals( act = ls_msg-msgty
                                    exp = 'W' ).
    cl_aunit_assert=>assert_equals( act = ls_msg-probclass
                                    exp = '4' ).
    cl_aunit_assert=>assert_equals( act = ls_msg-detlevel
                                    exp = '2' ).
  ENDMETHOD.
ENDCLASS.
