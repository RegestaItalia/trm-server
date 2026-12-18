"! <p>
"! Post activity: publishes an OData V4 service group on a Gateway system
"! alias, as /IWFND/V4_ADMIN does, so that the services of the group can be
"! called.
"! </p>
"! <p>
"! Parameters: SERVICE_GROUP (mandatory) is the service group, usually the
"! name of the service binding. SYSTEM_ALIAS (optional) is the Gateway system
"! alias; when empty, the alias of the client flagged Local SAP GW is used,
"! and LOCAL when several are flagged. TRANSPORT (optional,
"! &LANDSCAPE_TRANSPORT&) is the request that records the publication for the
"! next systems of the landscape.
"! </p>
"! <p>
"! PRE: asks for execution when the group is not published, or when it is
"! published and TRANSPORT must record it. Raises with the manual steps when
"! the publication cannot be done here (no API on this release, client
"! closed for customizing changes).
"! </p>
"! <p>
"! EXECUTE: publishes the group with /IWFND/CL_V4_COF_FACADE=&gt;PUBLISH_GROUP,
"! with no request of its own (the facade accepts only a customizing
"! request), then adds the published entries to TRANSPORT as generic keys of
"! the group in /IWFND/C_V4_MSGR, /IWFND/C_V4_MSGT and /IWFND/C_V4_RSAG.
"! </p>
"! <p>
"! Notes: the service group is a workbench object and travels with the
"! package: this activity creates no repository object, it only writes the
"! client-dependent publication. Every Gateway object is addressed
"! dynamically: on a release without the facade the activity fails with the
"! manual steps.
"! </p>
CLASS /atrm/cl_pa_publish_ov4_group DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPE-POOLS abap.

    CONSTANTS trm_pa TYPE flag VALUE 'X'. "#EC NOTEXT

    TYPES: ty_group TYPE c LENGTH 36,
           ty_alias TYPE c LENGTH 16.

    "! Asks for execution when the group is not published, or when it is
    "! published and TRANSPORT must record it.
    "! @parameter service_group      | OData V4 service group
    "! @parameter system_alias       | Gateway system alias (default: the local one)
    "! @parameter transport          | Request that records the publication
    "! @parameter messages           | Messages for the install log
    "! @parameter execute            | X when EXECUTE must run
    "! @raising   /atrm/cx_exception | Raised when the group needs manual publication
    CLASS-METHODS pre
      IMPORTING !service_group TYPE string
                !system_alias  TYPE string OPTIONAL
                !transport     TYPE trkorr OPTIONAL
      EXPORTING !messages      TYPE /atrm/symsg_tab
                !execute       TYPE flag
      RAISING   /atrm/cx_exception.

    "! Publishes the group when it is not published, then records it in TRANSPORT.
    "! @parameter service_group      | OData V4 service group
    "! @parameter system_alias       | Gateway system alias (default: the local one)
    "! @parameter transport          | Request that records the publication
    "! @parameter messages           | Messages for the install log
    "! @raising   /atrm/cx_exception | Raised when publication or recording fails
    CLASS-METHODS execute
      IMPORTING !service_group TYPE string
                !system_alias  TYPE string OPTIONAL
                !transport     TYPE trkorr OPTIONAL
      EXPORTING !messages      TYPE /atrm/symsg_tab
      RAISING   /atrm/cx_exception.

  PROTECTED SECTION.

  PRIVATE SECTION.
    " A variable, not a constant: the compiler resolves a constant class name in
    " CALL METHOD (name)=>..., so the publish would make the class a required SAP
    " entry and the install would abort on releases without SAP Gateway
    CLASS-DATA gv_facade TYPE seoclsname VALUE '/IWFND/CL_V4_COF_FACADE'. "#EC NOTEXT

    CONSTANTS: gc_alias_table TYPE tabname    VALUE '/IWFND/C_DFSYAL',         "#EC NOTEXT
               gc_local_alias TYPE ty_alias   VALUE 'LOCAL'.                   "#EC NOTEXT

    "! Upper-case group, or an exception when it is empty
    CLASS-METHODS check_group
      IMPORTING !service_group  TYPE string
      RETURNING VALUE(rv_group) TYPE ty_group
      RAISING   /atrm/cx_exception.

    "! The facade exists with the methods and parameters used here
    CLASS-METHODS has_facade
      RETURNING VALUE(rv_has) TYPE abap_bool.

    CLASS-METHODS is_published
      IMPORTING !iv_group           TYPE ty_group
      RETURNING VALUE(rv_published) TYPE abap_bool
      RAISING   /atrm/cx_exception.

    "! The alias passed, checked, or the local alias of the client: the only
    "! one flagged, or LOCAL when several are
    CLASS-METHODS resolve_alias
      IMPORTING !iv_system_alias TYPE string
      EXPORTING !ev_alias        TYPE ty_alias
      RAISING   /atrm/cx_exception.

    "! T000-CCCORACTIV is not 2 (no changes allowed)
    CLASS-METHODS client_allows_changes
      RETURNING VALUE(rv_allows) TYPE abap_bool.

    CLASS-METHODS publish
      IMPORTING !iv_group TYPE ty_group
                !iv_alias TYPE ty_alias
      RAISING   /atrm/cx_exception.

    "! Adds the publication tables of the group to the request, as generic keys
    CLASS-METHODS record
      IMPORTING !iv_group     TYPE ty_group
                !iv_transport TYPE trkorr
      RAISING   /atrm/cx_exception.

    "! Raises with the manual steps and the reason
    CLASS-METHODS raise_manual
      IMPORTING !iv_group  TYPE ty_group
                !iv_reason TYPE string
      RAISING   /atrm/cx_exception.

    CLASS-METHODS error_text
      IMPORTING !ix_error      TYPE REF TO cx_root
      RETURNING VALUE(rv_text) TYPE string.

    CLASS-METHODS add_message
      IMPORTING !iv_type     TYPE sy-msgty
                !iv_text     TYPE string
      CHANGING  !ct_messages TYPE /atrm/symsg_tab.

ENDCLASS.


CLASS /atrm/cl_pa_publish_ov4_group IMPLEMENTATION.
  METHOD pre.
    DATA: lv_group     TYPE ty_group,
          lv_alias     TYPE ty_alias,
          lv_published TYPE abap_bool,
          lv_text      TYPE string.

    CLEAR: messages,
           execute.
    lv_group = check_group( service_group ).

    IF has_facade( ) = abap_false.
      raise_manual( iv_group  = lv_group
                    iv_reason = `this release has no API to publish OData V4 service groups` ).
    ENDIF.

    lv_published = is_published( lv_group ).
    IF lv_published = abap_true.
      CONCATENATE 'OData V4 service group' lv_group 'is already published in client' sy-mandt
                  INTO lv_text SEPARATED BY space.
      add_message( EXPORTING iv_type     = 'S'
                             iv_text     = lv_text
                   CHANGING  ct_messages = messages ).
      " record it anyway, so the next systems of the landscape get it
      IF transport IS NOT INITIAL.
        execute = 'X'.
      ENDIF.
      RETURN.
    ENDIF.

    IF client_allows_changes( ) = abap_false.
      CONCATENATE 'client' sy-mandt 'allows no customizing changes' INTO lv_text SEPARATED BY space.
      raise_manual( iv_group  = lv_group
                    iv_reason = lv_text ).
    ENDIF.

    CALL METHOD resolve_alias
      EXPORTING iv_system_alias = system_alias
      IMPORTING ev_alias        = lv_alias.

    execute = 'X'.
  ENDMETHOD.

  METHOD execute.
    DATA: lv_group     TYPE ty_group,
          lv_alias     TYPE ty_alias,
          lv_published TYPE abap_bool,
          lv_text      TYPE string.

    CLEAR messages.
    lv_group = check_group( service_group ).

    IF has_facade( ) = abap_false.
      raise_manual( iv_group  = lv_group
                    iv_reason = `this release has no API to publish OData V4 service groups` ).
    ENDIF.

    lv_published = is_published( lv_group ).
    IF lv_published = abap_false.
      IF client_allows_changes( ) = abap_false.
        CONCATENATE 'client' sy-mandt 'allows no customizing changes' INTO lv_text SEPARATED BY space.
        raise_manual( iv_group  = lv_group
                      iv_reason = lv_text ).
      ENDIF.
      CALL METHOD resolve_alias
        EXPORTING iv_system_alias = system_alias
        IMPORTING ev_alias        = lv_alias.
      publish( iv_group = lv_group
               iv_alias = lv_alias ).
      COMMIT WORK AND WAIT.
      CONCATENATE 'OData V4 service group' lv_group 'published on system alias' lv_alias
                  'in client' sy-mandt INTO lv_text SEPARATED BY space.
      add_message( EXPORTING iv_type     = 'S'
                             iv_text     = lv_text
                   CHANGING  ct_messages = messages ).
    ENDIF.

    IF transport IS NOT INITIAL.
      record( iv_group     = lv_group
              iv_transport = transport ).
      COMMIT WORK AND WAIT.
      CONCATENATE 'Publication of OData V4 service group' lv_group 'recorded in request' transport
                  INTO lv_text SEPARATED BY space.
      add_message( EXPORTING iv_type     = 'S'
                             iv_text     = lv_text
                   CHANGING  ct_messages = messages ).
    ENDIF.
  ENDMETHOD.

  METHOD check_group.
    IF strlen( service_group ) > 36.
      /atrm/cx_exception=>raise( iv_message = 'Parameter SERVICE_GROUP is longer than 36 characters' "#EC NOTEXT
                                 iv_reason  = /atrm/cx_exception=>c_reason-invalid_input ).
    ENDIF.
    rv_group = service_group.
    CONDENSE rv_group.
    TRANSLATE rv_group TO UPPER CASE.
    IF rv_group IS INITIAL.
      /atrm/cx_exception=>raise( iv_message = 'Parameter SERVICE_GROUP is empty' "#EC NOTEXT
                                 iv_reason  = /atrm/cx_exception=>c_reason-invalid_input ).
    ENDIF.
  ENDMETHOD.

  METHOD has_facade.
    DATA: lo_type   TYPE REF TO cl_abap_typedescr,
          lo_class  TYPE REF TO cl_abap_classdescr,
          ls_method TYPE abap_methdescr.

    rv_has = abap_false.
    CALL METHOD cl_abap_typedescr=>describe_by_name
      EXPORTING  p_name         = gv_facade
      RECEIVING  p_descr_ref    = lo_type
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2.
    IF sy-subrc <> 0 OR lo_type IS NOT BOUND.
      RETURN.
    ENDIF.
    TRY.
        lo_class ?= lo_type.
      CATCH cx_sy_move_cast_error.
        RETURN.
    ENDTRY.

    READ TABLE lo_class->methods INTO ls_method WITH KEY name = 'IS_GROUP_PUBLISHED'.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    READ TABLE lo_class->methods INTO ls_method WITH KEY name = 'PUBLISH_GROUP'.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    READ TABLE ls_method-parameters WITH KEY name = 'IV_DO_NOT_TRANSPORT' TRANSPORTING NO FIELDS.
    IF sy-subrc = 0.
      rv_has = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD is_published.
    DATA: lx_error  TYPE REF TO cx_root,
          lv_reason TYPE string,
          lv_text   TYPE string.

    TRY.
        CALL METHOD (gv_facade)=>('IS_GROUP_PUBLISHED')
          EXPORTING iv_group_id     = iv_group
          RECEIVING rv_is_published = rv_published.
      CATCH cx_root INTO lx_error.
        lv_reason = error_text( lx_error ).
        CONCATENATE 'Cannot read the publication of OData V4 service group' iv_group ':'
                    INTO lv_text SEPARATED BY space.
        CONCATENATE lv_text lv_reason INTO lv_text SEPARATED BY space.
        /atrm/cx_exception=>raise( iv_message = lv_text
                                   iv_reason  = /atrm/cx_exception=>c_reason-pa_dynamic ).
    ENDTRY.
  ENDMETHOD.

  METHOD resolve_alias.
    DATA: lt_alias  TYPE STANDARD TABLE OF ty_alias,
          lv_alias  TYPE ty_alias,
          lv_count  TYPE i,
          lv_list   TYPE string,
          lx_error  TYPE REF TO cx_root,
          lv_reason TYPE string,
          lv_text   TYPE string.

    CLEAR ev_alias.
    IF iv_system_alias IS NOT INITIAL.
      lv_alias = iv_system_alias.
      CONDENSE lv_alias.
      TRANSLATE lv_alias TO UPPER CASE.
    ENDIF.

    TRY.
        IF lv_alias IS NOT INITIAL.
          SELECT system_alias
            FROM (gc_alias_table)
            INTO TABLE lt_alias
            WHERE system_alias = lv_alias.
        ELSE.
          SELECT system_alias
            FROM (gc_alias_table)
            INTO TABLE lt_alias
            WHERE is_local_iwf = abap_true.
        ENDIF.
      CATCH cx_sy_dynamic_osql_error INTO lx_error.
        lv_reason = error_text( lx_error ).
        CONCATENATE 'Cannot read the Gateway system aliases:' lv_reason INTO lv_text SEPARATED BY space.
        /atrm/cx_exception=>raise( iv_message = lv_text
                                   iv_reason  = /atrm/cx_exception=>c_reason-pa_dynamic ).
    ENDTRY.

    lv_count = lines( lt_alias ).
    IF lv_alias IS NOT INITIAL.
      IF lv_count = 0.
        CONCATENATE 'System alias' lv_alias 'does not exist in client' sy-mandt
                    INTO lv_text SEPARATED BY space.
        /atrm/cx_exception=>raise( iv_message = lv_text
                                   iv_reason  = /atrm/cx_exception=>c_reason-invalid_input ).
      ENDIF.
      ev_alias = lv_alias.
      RETURN.
    ENDIF.

    IF lv_count = 1.
      READ TABLE lt_alias INTO ev_alias INDEX 1.
      RETURN.
    ENDIF.

    " several local aliases: LOCAL is the standard name of the local Gateway
    READ TABLE lt_alias WITH KEY table_line = gc_local_alias TRANSPORTING NO FIELDS.
    IF sy-subrc = 0.
      ev_alias = gc_local_alias.
      RETURN.
    ENDIF.

    IF lv_count = 0.
      CONCATENATE 'No system alias flagged Local SAP GW in client' sy-mandt
                  INTO lv_text SEPARATED BY space.
      CONCATENATE lv_text ': pass parameter SYSTEM_ALIAS' INTO lv_text.
    ELSE.
      LOOP AT lt_alias INTO lv_alias.
        CONCATENATE lv_list lv_alias INTO lv_list SEPARATED BY space.
      ENDLOOP.
      CONDENSE lv_list.
      CONCATENATE 'Several system aliases flagged Local SAP GW in client' sy-mandt '(' lv_list
                  INTO lv_text SEPARATED BY space.
      CONCATENATE lv_text '): pass parameter SYSTEM_ALIAS' INTO lv_text.
    ENDIF.
    /atrm/cx_exception=>raise( iv_message = lv_text
                               iv_reason  = /atrm/cx_exception=>c_reason-invalid_input ).
  ENDMETHOD.

  METHOD client_allows_changes.
    DATA lv_setting TYPE t000-cccoractiv.

    SELECT SINGLE cccoractiv FROM t000
      INTO lv_setting
      WHERE mandt = sy-mandt.
    IF lv_setting = '2'.
      rv_allows = abap_false.
    ELSE.
      rv_allows = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD publish.
    DATA: lv_transport TYPE trkorr,
          lx_error     TYPE REF TO cx_root,
          lv_reason    TYPE string,
          lv_text      TYPE string.

    " no request of the facade: it accepts only a customizing request,
    " the publication is recorded in the landscape request by RECORD
    TRY.
        CALL METHOD (gv_facade)=>('PUBLISH_GROUP')
          EXPORTING iv_group_id         = iv_group
                    iv_system_alias     = iv_alias
                    iv_do_not_transport = abap_true
                    iv_suppress_dialog  = abap_true
          CHANGING  cv_transport        = lv_transport.
      CATCH cx_root INTO lx_error.
        " a failed call can leave the group written without its alias assignment
        ROLLBACK WORK.
        lv_reason = error_text( lx_error ).
        CONCATENATE 'system alias' iv_alias ':' INTO lv_text SEPARATED BY space.
        CONCATENATE lv_text lv_reason INTO lv_text SEPARATED BY space.
        raise_manual( iv_group  = iv_group
                      iv_reason = lv_text ).
    ENDTRY.
  ENDMETHOD.

  METHOD record.
    DATA: lt_table TYPE STANDARD TABLE OF tabname,
          lv_table TYPE tabname,
          lt_e071  TYPE STANDARD TABLE OF e071,
          ls_e071  TYPE e071,
          lt_e071k TYPE STANDARD TABLE OF e071k,
          ls_e071k TYPE e071k,
          lt_log   TYPE sprot_u_tab,
          ls_log   LIKE LINE OF lt_log,
          lv_text  TYPE string.

    APPEND '/IWFND/C_V4_MSGR' TO lt_table. "#EC NOTEXT
    APPEND '/IWFND/C_V4_MSGT' TO lt_table. "#EC NOTEXT
    APPEND '/IWFND/C_V4_RSAG' TO lt_table. "#EC NOTEXT

    " key MANDT (3) GROUP_ID (36) in all three tables, then generic
    LOOP AT lt_table INTO lv_table.
      CLEAR ls_e071.
      ls_e071-pgmid    = 'R3TR'.
      ls_e071-object   = 'TABU'.
      ls_e071-obj_name = lv_table.
      ls_e071-objfunc  = 'K'.
      APPEND ls_e071 TO lt_e071.

      CLEAR ls_e071k.
      ls_e071k-pgmid        = 'R3TR'.
      ls_e071k-object       = 'TABU'.
      ls_e071k-objname      = lv_table.
      ls_e071k-mastertype   = 'TABU'.
      ls_e071k-mastername   = lv_table.
      ls_e071k-tabkey(3)    = sy-mandt.
      ls_e071k-tabkey+3(36) = iv_group.
      ls_e071k-tabkey+39(1) = '*'.
      APPEND ls_e071k TO lt_e071k.
    ENDLOOP.

    CALL FUNCTION 'TRINT_REQUEST_CHOICE'
      EXPORTING  iv_suppress_dialog   = 'X'
                 iv_request_types     = 'FTCOKW'
                 iv_lock_objects      = ' '
                 iv_with_error_log    = 'X'
                 iv_request           = iv_transport
      IMPORTING  et_log               = lt_log
      TABLES     it_e071              = lt_e071
                 it_e071k             = lt_e071k
      EXCEPTIONS no_objects_appended  = 0
                 invalid_request      = 1
                 invalid_request_type = 2
                 user_not_owner       = 3
                 enqueue_error        = 4
                 cancelled_by_user    = 5
                 recursive_call       = 6
                 OTHERS               = 7.
    IF sy-subrc <> 0.
      IF sy-msgid IS INITIAL.
        CONCATENATE 'Cannot record OData V4 service group' iv_group 'in request' iv_transport
                    INTO lv_text SEPARATED BY space.
        /atrm/cx_exception=>raise( iv_message = lv_text
                                   iv_reason  = /atrm/cx_exception=>c_reason-generic ).
      ENDIF.
      /atrm/cx_exception=>raise( ).
    ENDIF.

    READ TABLE lt_log INTO ls_log WITH KEY severity = 'E'.
    IF sy-subrc <> 0.
      READ TABLE lt_log INTO ls_log WITH KEY severity = 'A'.
    ENDIF.
    IF sy-subrc = 0.
      IF ls_log-ag IS NOT INITIAL.
        sy-msgid = ls_log-ag.
        sy-msgty = 'E'.
        sy-msgno = ls_log-msgnr.
        sy-msgv1 = ls_log-var1.
        sy-msgv2 = ls_log-var2.
        sy-msgv3 = ls_log-var3.
        sy-msgv4 = ls_log-var4.
        /atrm/cx_exception=>raise( ).
      ENDIF.
      CONCATENATE 'Cannot record OData V4 service group' iv_group 'in request' iv_transport
                  INTO lv_text SEPARATED BY space.
      /atrm/cx_exception=>raise( iv_message = lv_text
                                 iv_reason  = /atrm/cx_exception=>c_reason-generic ).
    ENDIF.
  ENDMETHOD.

  METHOD raise_manual.
    DATA lv_text TYPE string.

    CONCATENATE 'Publish OData V4 service group' iv_group 'in /IWFND/V4_ADMIN:' iv_reason
                INTO lv_text SEPARATED BY space.
    /atrm/cx_exception=>raise( iv_message = lv_text
                               iv_reason  = /atrm/cx_exception=>c_reason-generic ).
  ENDMETHOD.

  METHOD error_text.
    DATA: lx_root TYPE REF TO cx_root,
          lv_root TYPE string.

    rv_text = ix_error->get_text( ).
    lx_root = ix_error.
    WHILE lx_root->previous IS BOUND.
      lx_root = lx_root->previous.
    ENDWHILE.
    IF lx_root <> ix_error.
      lv_root = lx_root->get_text( ).
      CONCATENATE rv_text lv_root INTO rv_text SEPARATED BY space.
    ENDIF.
  ENDMETHOD.

  METHOD add_message.
    DATA ls_message LIKE LINE OF ct_messages.

    cl_message_helper=>set_msg_vars_for_clike( iv_text ).
    MOVE-CORRESPONDING sy TO ls_message.
    ls_message-msgty = iv_type.
    APPEND ls_message TO ct_messages.
  ENDMETHOD.
ENDCLASS.

