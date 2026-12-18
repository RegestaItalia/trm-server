"! <p>
"! Post activity: assigns a registered OData V2 service to a Gateway system
"! alias, as "Add System Alias" in /IWFND/MAINT_SERVICE does, so that the
"! service can be called.
"! </p>
"! <p>
"! Parameters: SERVICE_ID (mandatory) is the technical service name with its
"! version, as /IWFND/MAINT_SERVICE shows it, for example ZMY_SERVICE_0001.
"! SYSTEM_ALIAS (optional) is the Gateway system alias; when empty, the alias
"! of the client flagged Local SAP GW is used, and LOCAL when several are
"! flagged. TRANSPORT (optional, &LANDSCAPE_TRANSPORT&) is the request that
"! records the assignment for the next systems of the landscape.
"! </p>
"! <p>
"! PRE: asks for execution when the service has no system alias, or when it
"! has one and TRANSPORT must record it. Raises with the manual steps when the
"! assignment cannot be done here (no API on this release, service not
"! registered, client closed for customizing changes).
"! </p>
"! <p>
"! EXECUTE: writes the assignment with
"! /IWFND/CL_COF_FACADE=&gt;ASSIGN_SYS_ALIAS_TO_SRV, with no request, then adds
"! its key to TRANSPORT as a generic key of /IWFND/C_MGDEAM.
"! </p>
"! <p>
"! Notes: the service registration (IWSG, IWOM) is a workbench object and
"! travels with the package: this activity creates no repository object, it
"! only writes the client-dependent row of /IWFND/C_MGDEAM. Every Gateway
"! object is addressed dynamically: on a release without the facade the
"! activity fails with the manual steps.
"! </p>
CLASS /atrm/cl_pa_assign_ov2_alias DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPE-POOLS abap.

    CONSTANTS trm_pa TYPE flag VALUE 'X'. "#EC NOTEXT

    TYPES: ty_service TYPE c LENGTH 40,
           ty_alias   TYPE c LENGTH 16.

    "! Asks for execution when the service has no system alias, or when it
    "! has one and TRANSPORT must record it.
    "! @parameter service_id         | Technical service name with version
    "! @parameter system_alias       | Gateway system alias (default: the local one)
    "! @parameter transport          | Request that records the assignment
    "! @parameter messages           | Messages for the install log
    "! @parameter execute            | X when EXECUTE must run
    "! @raising   /atrm/cx_exception | Raised when the assignment needs a manual step
    CLASS-METHODS pre
      IMPORTING !service_id   TYPE string
                !system_alias TYPE string OPTIONAL
                !transport    TYPE trkorr OPTIONAL
      EXPORTING !messages     TYPE /atrm/symsg_tab
                !execute      TYPE flag
      RAISING   /atrm/cx_exception.

    "! Assigns the system alias when the service has none, then records it in TRANSPORT.
    "! @parameter service_id         | Technical service name with version
    "! @parameter system_alias       | Gateway system alias (default: the local one)
    "! @parameter transport          | Request that records the assignment
    "! @parameter messages           | Messages for the install log
    "! @raising   /atrm/cx_exception | Raised when assignment or recording fails
    CLASS-METHODS execute
      IMPORTING !service_id   TYPE string
                !system_alias TYPE string OPTIONAL
                !transport    TYPE trkorr OPTIONAL
      EXPORTING !messages     TYPE /atrm/symsg_tab
      RAISING   /atrm/cx_exception.

  PROTECTED SECTION.

  PRIVATE SECTION.
    " A variable, not a constant: the compiler resolves a constant class name in
    " CALL METHOD (name)=>..., so the publish would make the class a required SAP
    " entry and the install would abort on releases without SAP Gateway
    CLASS-DATA gv_facade TYPE seoclsname VALUE '/IWFND/CL_COF_FACADE'. "#EC NOTEXT

    CONSTANTS: gc_assign_method    TYPE abap_methname VALUE 'ASSIGN_SYS_ALIAS_TO_SRV', "#EC NOTEXT
               gc_alias_table      TYPE tabname       VALUE '/IWFND/C_DFSYAL',         "#EC NOTEXT
               gc_assignment_table TYPE tabname       VALUE '/IWFND/C_MGDEAM',         "#EC NOTEXT
               gc_registry_table   TYPE tabname       VALUE '/IWFND/I_MED_SRH',        "#EC NOTEXT
               gc_local_alias      TYPE ty_alias      VALUE 'LOCAL'.                   "#EC NOTEXT

    "! Upper-case service, or an exception when it is empty or too long
    CLASS-METHODS check_service
      IMPORTING !service_id       TYPE string
      RETURNING VALUE(rv_service) TYPE ty_service
      RAISING   /atrm/cx_exception.

    "! The facade exists with the method and parameters used here
    CLASS-METHODS has_facade
      RETURNING VALUE(rv_has) TYPE abap_bool.

    "! The service is registered in the Gateway (IWSG)
    CLASS-METHODS is_registered
      IMPORTING !iv_service          TYPE ty_service
      RETURNING VALUE(rv_registered) TYPE abap_bool
      RAISING   /atrm/cx_exception.

    "! The system aliases the service is assigned to, blank-separated
    CLASS-METHODS assigned_aliases
      IMPORTING !iv_service       TYPE ty_service
      RETURNING VALUE(rv_aliases) TYPE string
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

    CLASS-METHODS assign
      IMPORTING !iv_service TYPE ty_service
                !iv_alias   TYPE ty_alias
      RAISING   /atrm/cx_exception.

    "! Adds the assignment of the service to the request, as a generic key
    CLASS-METHODS record
      IMPORTING !iv_service   TYPE ty_service
                !iv_transport TYPE trkorr
      RAISING   /atrm/cx_exception.

    "! Raises with the manual steps and the reason
    CLASS-METHODS raise_manual
      IMPORTING !iv_service TYPE ty_service
                !iv_reason  TYPE string
      RAISING   /atrm/cx_exception.

    CLASS-METHODS error_text
      IMPORTING !ix_error      TYPE REF TO cx_root
      RETURNING VALUE(rv_text) TYPE string.

    CLASS-METHODS add_message
      IMPORTING !iv_type     TYPE sy-msgty
                !iv_text     TYPE string
      CHANGING  !ct_messages TYPE /atrm/symsg_tab.

ENDCLASS.


CLASS /atrm/cl_pa_assign_ov2_alias IMPLEMENTATION.
  METHOD pre.
    DATA: lv_service    TYPE ty_service,
          lv_alias      TYPE ty_alias,
          lv_registered TYPE abap_bool,
          lv_assigned   TYPE string,
          lv_text       TYPE string.

    CLEAR: messages,
           execute.
    lv_service = check_service( service_id ).

    IF has_facade( ) = abap_false.
      raise_manual( iv_service = lv_service
                    iv_reason  = `this release has no API to assign a system alias to a service` ).
    ENDIF.

    lv_registered = is_registered( lv_service ).
    IF lv_registered = abap_false.
      raise_manual( iv_service = lv_service
                    iv_reason  = `the service is not registered in the Gateway (no IWSG): add it first` ).
    ENDIF.

    lv_assigned = assigned_aliases( lv_service ).
    IF lv_assigned IS NOT INITIAL.
      CONCATENATE 'OData service' lv_service 'is already assigned to system alias' lv_assigned
                  'in client' sy-mandt INTO lv_text SEPARATED BY space.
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
      raise_manual( iv_service = lv_service
                    iv_reason  = lv_text ).
    ENDIF.

    CALL METHOD resolve_alias
      EXPORTING iv_system_alias = system_alias
      IMPORTING ev_alias        = lv_alias.

    execute = 'X'.
  ENDMETHOD.

  METHOD execute.
    DATA: lv_service    TYPE ty_service,
          lv_alias      TYPE ty_alias,
          lv_registered TYPE abap_bool,
          lv_assigned   TYPE string,
          lv_text       TYPE string.

    CLEAR messages.
    lv_service = check_service( service_id ).

    IF has_facade( ) = abap_false.
      raise_manual( iv_service = lv_service
                    iv_reason  = `this release has no API to assign a system alias to a service` ).
    ENDIF.

    lv_registered = is_registered( lv_service ).
    IF lv_registered = abap_false.
      raise_manual( iv_service = lv_service
                    iv_reason  = `the service is not registered in the Gateway (no IWSG): add it first` ).
    ENDIF.

    lv_assigned = assigned_aliases( lv_service ).
    IF lv_assigned IS INITIAL.
      IF client_allows_changes( ) = abap_false.
        CONCATENATE 'client' sy-mandt 'allows no customizing changes' INTO lv_text SEPARATED BY space.
        raise_manual( iv_service = lv_service
                      iv_reason  = lv_text ).
      ENDIF.
      CALL METHOD resolve_alias
        EXPORTING iv_system_alias = system_alias
        IMPORTING ev_alias        = lv_alias.
      assign( iv_service = lv_service
              iv_alias   = lv_alias ).
      COMMIT WORK AND WAIT.
      CONCATENATE 'OData service' lv_service 'assigned to system alias' lv_alias
                  'in client' sy-mandt INTO lv_text SEPARATED BY space.
      add_message( EXPORTING iv_type     = 'S'
                             iv_text     = lv_text
                   CHANGING  ct_messages = messages ).
    ENDIF.

    IF transport IS NOT INITIAL.
      record( iv_service   = lv_service
              iv_transport = transport ).
      COMMIT WORK AND WAIT.
      CONCATENATE 'System alias assignment of OData service' lv_service 'recorded in request' transport
                  INTO lv_text SEPARATED BY space.
      add_message( EXPORTING iv_type     = 'S'
                             iv_text     = lv_text
                   CHANGING  ct_messages = messages ).
    ENDIF.
  ENDMETHOD.

  METHOD check_service.
    IF strlen( service_id ) > 40.
      /atrm/cx_exception=>raise( iv_message = 'Parameter SERVICE_ID is longer than 40 characters' "#EC NOTEXT
                                 iv_reason  = /atrm/cx_exception=>c_reason-invalid_input ).
    ENDIF.
    rv_service = service_id.
    CONDENSE rv_service.
    TRANSLATE rv_service TO UPPER CASE.
    IF rv_service IS INITIAL.
      /atrm/cx_exception=>raise( iv_message = 'Parameter SERVICE_ID is empty' "#EC NOTEXT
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

    READ TABLE lo_class->methods INTO ls_method WITH KEY name     = gc_assign_method
                                                         is_class = 'X'.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    READ TABLE ls_method-parameters WITH KEY name = 'IV_SRG_IDENTIFIER' TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    READ TABLE ls_method-parameters WITH KEY name = 'IV_SYSTEM_ALIAS' TRANSPORTING NO FIELDS.
    IF sy-subrc = 0.
      rv_has = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD is_registered.
    DATA: lt_service TYPE STANDARD TABLE OF ty_service,
          lx_error   TYPE REF TO cx_root,
          lv_reason  TYPE string,
          lv_text    TYPE string.

    TRY.
        SELECT srv_identifier
          FROM (gc_registry_table)
          INTO TABLE lt_service
          UP TO 1 ROWS
          WHERE srv_identifier = iv_service.
      CATCH cx_sy_dynamic_osql_error INTO lx_error.
        lv_reason = error_text( lx_error ).
        CONCATENATE 'Cannot read the Gateway service registry:' lv_reason INTO lv_text SEPARATED BY space.
        /atrm/cx_exception=>raise( iv_message = lv_text
                                   iv_reason  = /atrm/cx_exception=>c_reason-pa_dynamic ).
    ENDTRY.
    IF lt_service IS NOT INITIAL.
      rv_registered = abap_true.
    ELSE.
      rv_registered = abap_false.
    ENDIF.
  ENDMETHOD.

  METHOD assigned_aliases.
    DATA: lt_alias  TYPE STANDARD TABLE OF ty_alias,
          lv_alias  TYPE ty_alias,
          lx_error  TYPE REF TO cx_root,
          lv_reason TYPE string,
          lv_text   TYPE string.

    CLEAR rv_aliases.
    TRY.
        SELECT system_alias
          FROM (gc_assignment_table)
          INTO TABLE lt_alias
          WHERE service_id = iv_service.
      CATCH cx_sy_dynamic_osql_error INTO lx_error.
        lv_reason = error_text( lx_error ).
        CONCATENATE 'Cannot read the system alias assignments:' lv_reason INTO lv_text SEPARATED BY space.
        /atrm/cx_exception=>raise( iv_message = lv_text
                                   iv_reason  = /atrm/cx_exception=>c_reason-pa_dynamic ).
    ENDTRY.

    SORT lt_alias.
    DELETE ADJACENT DUPLICATES FROM lt_alias.
    LOOP AT lt_alias INTO lv_alias.
      CONCATENATE rv_aliases lv_alias INTO rv_aliases SEPARATED BY space.
    ENDLOOP.
    CONDENSE rv_aliases.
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

  METHOD assign.
    DATA: lo_type      TYPE REF TO cl_abap_typedescr,
          lo_class     TYPE REF TO cl_abap_classdescr,
          ls_method    TYPE abap_methdescr,
          lt_parambind TYPE abap_parmbind_tab,
          ls_parambind LIKE LINE OF lt_parambind,
          lv_default   TYPE abap_bool,
          lx_error     TYPE REF TO cx_root,
          lv_reason    TYPE string,
          lv_text      TYPE string.

    " no request: the facade records only when it gets one, and the
    " assignment is recorded in the landscape request by RECORD
    ls_parambind-name = 'IV_SRG_IDENTIFIER'.
    ls_parambind-kind = cl_abap_objectdescr=>exporting.
    GET REFERENCE OF iv_service INTO ls_parambind-value.
    INSERT ls_parambind INTO TABLE lt_parambind.

    ls_parambind-name = 'IV_SYSTEM_ALIAS'.
    ls_parambind-kind = cl_abap_objectdescr=>exporting.
    GET REFERENCE OF iv_alias INTO ls_parambind-value.
    INSERT ls_parambind INTO TABLE lt_parambind.

    " the first assignment is the default one, as /IWFND/MAINT_SERVICE does
    CALL METHOD cl_abap_typedescr=>describe_by_name
      EXPORTING  p_name         = gv_facade
      RECEIVING  p_descr_ref    = lo_type
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2.
    IF sy-subrc = 0 AND lo_type IS BOUND.
      lo_class ?= lo_type.
      READ TABLE lo_class->methods INTO ls_method WITH KEY name = gc_assign_method.
      READ TABLE ls_method-parameters WITH KEY name = 'IV_IS_DEFAULT' TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        lv_default = abap_true.
        ls_parambind-name = 'IV_IS_DEFAULT'.
        ls_parambind-kind = cl_abap_objectdescr=>exporting.
        GET REFERENCE OF lv_default INTO ls_parambind-value.
        INSERT ls_parambind INTO TABLE lt_parambind.
      ENDIF.
    ENDIF.

    TRY.
        CALL METHOD (gv_facade)=>(gc_assign_method)
          PARAMETER-TABLE lt_parambind.
      CATCH cx_root INTO lx_error.
        ROLLBACK WORK.
        lv_reason = error_text( lx_error ).
        CONCATENATE 'system alias' iv_alias ':' INTO lv_text SEPARATED BY space.
        CONCATENATE lv_text lv_reason INTO lv_text SEPARATED BY space.
        raise_manual( iv_service = iv_service
                      iv_reason  = lv_text ).
    ENDTRY.
  ENDMETHOD.

  METHOD record.
    DATA: lt_e071  TYPE STANDARD TABLE OF e071,
          ls_e071  TYPE e071,
          lt_e071k TYPE STANDARD TABLE OF e071k,
          ls_e071k TYPE e071k,
          lt_log   TYPE sprot_u_tab,
          ls_log   LIKE LINE OF lt_log,
          lv_text  TYPE string.

    ls_e071-pgmid    = 'R3TR'.
    ls_e071-object   = 'TABU'.
    ls_e071-obj_name = gc_assignment_table.
    ls_e071-objfunc  = 'K'.
    APPEND ls_e071 TO lt_e071.

    " key MANDT (3) SERVICE_ID (40), then generic over role, host and alias
    ls_e071k-pgmid        = 'R3TR'.
    ls_e071k-object       = 'TABU'.
    ls_e071k-objname      = gc_assignment_table.
    ls_e071k-mastertype   = 'TABU'.
    ls_e071k-mastername   = gc_assignment_table.
    ls_e071k-tabkey(3)    = sy-mandt.
    ls_e071k-tabkey+3(40) = iv_service.
    ls_e071k-tabkey+43(1) = '*'.
    APPEND ls_e071k TO lt_e071k.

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
        CONCATENATE 'Cannot record the system alias assignment of OData service' iv_service
                    'in request' iv_transport INTO lv_text SEPARATED BY space.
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
      CONCATENATE 'Cannot record the system alias assignment of OData service' iv_service
                  'in request' iv_transport INTO lv_text SEPARATED BY space.
      /atrm/cx_exception=>raise( iv_message = lv_text
                                 iv_reason  = /atrm/cx_exception=>c_reason-generic ).
    ENDIF.
  ENDMETHOD.

  METHOD raise_manual.
    DATA lv_text TYPE string.

    CONCATENATE 'Assign OData service' iv_service 'to a system alias in /IWFND/MAINT_SERVICE:' iv_reason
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

