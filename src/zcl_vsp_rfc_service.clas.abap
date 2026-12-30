"! <p class="shorttext synchronized">VSP RFC Service</p>
"! Enables dynamic RFC/BAPI calls via WebSocket.
"! Actions: call, search, getMetadata, ping, moveToPackage
CLASS zcl_vsp_rfc_service DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES zif_vsp_service.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_param_info,
        parameter  TYPE rs38l_par_,
        kind       TYPE rs38l_kind,
        typ        TYPE string,
        dbfield    TYPE string,
        optional   TYPE rs38l_opti,
      END OF ty_param_info,
      tt_param_info TYPE STANDARD TABLE OF ty_param_info WITH KEY parameter,
      BEGIN OF ty_arg,
        name TYPE string,
        raw  TYPE string,
      END OF ty_arg,
      tt_arg TYPE STANDARD TABLE OF ty_arg WITH EMPTY KEY.

    METHODS handle_call
      IMPORTING is_message         TYPE zif_vsp_service=>ty_message
      RETURNING VALUE(rs_response) TYPE zif_vsp_service=>ty_response.

    METHODS handle_search
      IMPORTING is_message         TYPE zif_vsp_service=>ty_message
      RETURNING VALUE(rs_response) TYPE zif_vsp_service=>ty_response.

    METHODS handle_get_metadata
      IMPORTING is_message         TYPE zif_vsp_service=>ty_message
      RETURNING VALUE(rs_response) TYPE zif_vsp_service=>ty_response.

    METHODS handle_ping
      IMPORTING is_message         TYPE zif_vsp_service=>ty_message
      RETURNING VALUE(rs_response) TYPE zif_vsp_service=>ty_response.

    METHODS handle_move_to_package
      IMPORTING is_message         TYPE zif_vsp_service=>ty_message
      RETURNING VALUE(rs_response) TYPE zif_vsp_service=>ty_response.

    METHODS handle_run_report
      IMPORTING is_message         TYPE zif_vsp_service=>ty_message
      RETURNING VALUE(rs_response) TYPE zif_vsp_service=>ty_response.

    METHODS get_func_interface
      IMPORTING iv_function       TYPE rs38l_fnam
      EXPORTING et_import         TYPE tt_param_info
                et_export         TYPE tt_param_info
                et_changing       TYPE tt_param_info
                et_tables         TYPE tt_param_info
      RETURNING VALUE(rv_success) TYPE abap_bool.

    METHODS create_param_data
      IMPORTING is_param       TYPE ty_param_info
      RETURNING VALUE(ro_data) TYPE REF TO data.

    METHODS create_table_data
      IMPORTING is_param       TYPE ty_param_info
      RETURNING VALUE(ro_data) TYPE REF TO data.

    "! Fills the parameters of one kind from the arguments and binds them.
    "! The first argument that cannot be passed as given is the error.
    METHODS bind_inputs
      IMPORTING it_args         TYPE tt_arg
                it_params       TYPE tt_param_info
                iv_kind         TYPE i
      CHANGING  ct_ptab         TYPE abap_func_parmbind_tab
      RETURNING VALUE(rv_error) TYPE string.

    "! Splits a JSON object or array into its members, values as JSON text.
    METHODS split_json
      IMPORTING iv_json         TYPE string
      EXPORTING et_args         TYPE tt_arg
      RETURNING VALUE(rv_error) TYPE string.

    METHODS read_json_value
      IMPORTING iv_json       TYPE string
      CHANGING  cv_pos        TYPE i
      RETURNING VALUE(rv_raw) TYPE string.

    METHODS skip_blanks
      IMPORTING iv_json TYPE string
      CHANGING  cv_pos  TYPE i.

    METHODS unquote_json
      IMPORTING iv_raw          TYPE string
      RETURNING VALUE(rv_value) TYPE string.

    METHODS fill_value
      IMPORTING iv_raw          TYPE string
                iv_path         TYPE string
      CHANGING  cv_value        TYPE any
      RETURNING VALUE(rv_error) TYPE string.

    METHODS fill_elementary
      IMPORTING iv_value        TYPE string
                iv_path         TYPE string
      CHANGING  cv_value        TYPE any
      RETURNING VALUE(rv_error) TYPE string.

    METHODS extract_param
      IMPORTING iv_params       TYPE string
                iv_name         TYPE string
      RETURNING VALUE(rv_value) TYPE string.

    METHODS serialize_table
      IMPORTING it_table       TYPE ANY TABLE
      RETURNING VALUE(rv_json) TYPE string.

    METHODS escape_json
      IMPORTING iv_string         TYPE string
      RETURNING VALUE(rv_escaped) TYPE string.

    METHODS build_error
      IMPORTING iv_id            TYPE string
                iv_code          TYPE string
                iv_message       TYPE string
      RETURNING VALUE(rs_response) TYPE zif_vsp_service=>ty_response.

ENDCLASS.



CLASS ZCL_VSP_RFC_SERVICE IMPLEMENTATION.


  METHOD zif_vsp_service~get_domain.
    rv_domain = 'rfc'.
  ENDMETHOD.


  METHOD zif_vsp_service~handle_message.
    CASE is_message-action.
      WHEN 'call'.
        rs_response = handle_call( is_message ).
      WHEN 'search'.
        rs_response = handle_search( is_message ).
      WHEN 'getMetadata'.
        rs_response = handle_get_metadata( is_message ).
      WHEN 'ping'.
        rs_response = handle_ping( is_message ).
      WHEN 'moveToPackage'.
        rs_response = handle_move_to_package( is_message ).
      WHEN 'runReport'.
        rs_response = handle_run_report( is_message ).
      WHEN OTHERS.
        rs_response = build_error(
          iv_id      = is_message-id
          iv_code    = 'UNKNOWN_ACTION'
          iv_message = 'Action not supported'
        ).
    ENDCASE.
  ENDMETHOD.


  METHOD zif_vsp_service~on_disconnect.
  ENDMETHOD.


  METHOD handle_move_to_package.
    " Extract parameters: pgmid, object, obj_name, new_package
    DATA(lv_pgmid) = extract_param( iv_params = is_message-params iv_name = 'pgmid' ).
    DATA(lv_object) = extract_param( iv_params = is_message-params iv_name = 'object' ).
    DATA(lv_obj_name) = extract_param( iv_params = is_message-params iv_name = 'obj_name' ).
    DATA(lv_new_pkg) = extract_param( iv_params = is_message-params iv_name = 'new_package' ).

    " Validate required params
    IF lv_object IS INITIAL.
      rs_response = build_error( iv_id = is_message-id iv_code = 'MISSING_PARAM' iv_message = 'Parameter object is required (e.g., CLAS, PROG, INTF, SAPC)' ).
      RETURN.
    ENDIF.
    IF lv_obj_name IS INITIAL.
      rs_response = build_error( iv_id = is_message-id iv_code = 'MISSING_PARAM' iv_message = 'Parameter obj_name is required' ).
      RETURN.
    ENDIF.
    IF lv_new_pkg IS INITIAL.
      rs_response = build_error( iv_id = is_message-id iv_code = 'MISSING_PARAM' iv_message = 'Parameter new_package is required' ).
      RETURN.
    ENDIF.

    " Default pgmid to R3TR
    IF lv_pgmid IS INITIAL.
      lv_pgmid = 'R3TR'.
    ENDIF.

    " Uppercase all values
    TRANSLATE lv_pgmid TO UPPER CASE.
    TRANSLATE lv_object TO UPPER CASE.
    TRANSLATE lv_obj_name TO UPPER CASE.
    TRANSLATE lv_new_pkg TO UPPER CASE.

    " Call ZCL_VSP_TADIR_MOVE to perform the move
    DATA lv_result TYPE string.
    TRY.
        lv_result = zcl_vsp_tadir_move=>move_object_and_commit(
          iv_pgmid    = CONV #( lv_pgmid )
          iv_object   = CONV #( lv_object )
          iv_obj_name = CONV #( lv_obj_name )
          iv_new_pkg  = CONV #( lv_new_pkg )
        ).
      CATCH cx_root INTO DATA(lx_error).
        rs_response = build_error( iv_id = is_message-id iv_code = 'MOVE_ERROR' iv_message = lx_error->get_text( ) ).
        RETURN.
    ENDTRY.

    " Build response
    DATA(lv_o) = '{'.
    DATA(lv_c) = '}'.
    DATA(lv_success) = COND string( WHEN lv_result CP 'SUCCESS*' THEN 'true' ELSE 'false' ).
    DATA lv_json TYPE string.
    lv_json = |{ lv_o }"success":{ lv_success },"pgmid":"{ lv_pgmid }","object":"{ lv_object }","obj_name":"{ lv_obj_name }","new_package":"{ lv_new_pkg }","message":"{ escape_json( lv_result ) }"{ lv_c }|.

    rs_response = VALUE #( id = is_message-id success = abap_true data = lv_json ).
  ENDMETHOD.


  METHOD handle_call.
    " Everything that can go wrong with an argument is found before the
    " function is called: a call with other values than the caller gave
    " must not run, let alone report success.
    DATA lt_args TYPE tt_arg.
    DATA lv_function TYPE string.
    DATA lv_error TYPE string.
    DATA lt_ptab TYPE abap_func_parmbind_tab.
    DATA lt_etab TYPE abap_func_excpbind_tab.
    DATA lt_import TYPE tt_param_info.
    DATA lt_export TYPE tt_param_info.
    DATA lt_changing TYPE tt_param_info.
    DATA lt_tables TYPE tt_param_info.

    TRY.
        lv_error = split_json( EXPORTING iv_json = is_message-params IMPORTING et_args = lt_args ).
        IF lv_error IS NOT INITIAL.
          rs_response = build_error( iv_id = is_message-id iv_code = 'BAD_PARAM' iv_message = lv_error ).
          RETURN.
        ENDIF.

        " The key 'function' in lower case is the function module; every
        " other key names one of its parameters.
        READ TABLE lt_args INTO DATA(ls_arg) WITH KEY name = 'function'.
        IF sy-subrc = 0.
          DELETE lt_args INDEX sy-tabix.
          lv_function = to_upper( unquote_json( ls_arg-raw ) ).
        ENDIF.
        IF lv_function IS INITIAL.
          rs_response = build_error( iv_id = is_message-id iv_code = 'MISSING_PARAM' iv_message = 'Parameter function is required' ).
          RETURN.
        ENDIF.

        IF get_func_interface( EXPORTING iv_function = CONV #( lv_function )
                               IMPORTING et_import = lt_import et_export = lt_export
                                         et_changing = lt_changing et_tables = lt_tables ) = abap_false.
          rs_response = build_error( iv_id = is_message-id iv_code = 'FUNC_NOT_FOUND' iv_message = |Function { lv_function } not found| ).
          RETURN.
        ENDIF.

        DATA(lt_inputs) = lt_import.
        APPEND LINES OF lt_changing TO lt_inputs.
        APPEND LINES OF lt_tables TO lt_inputs.
        LOOP AT lt_args ASSIGNING FIELD-SYMBOL(<ls_arg>).
          <ls_arg>-name = to_upper( <ls_arg>-name ).
          READ TABLE lt_inputs TRANSPORTING NO FIELDS WITH KEY parameter = <ls_arg>-name.
          IF sy-subrc <> 0.
            lv_error = |{ lv_function } has no input parameter { <ls_arg>-name }; it takes:|.
            LOOP AT lt_inputs INTO DATA(ls_input).
              lv_error = |{ lv_error } { ls_input-parameter }|.
            ENDLOOP.
            EXIT.
          ENDIF.
        ENDLOOP.

        " An IMPORTING parameter of the function is EXPORTING for the caller.
        IF lv_error IS INITIAL.
          lv_error = bind_inputs( EXPORTING it_args = lt_args it_params = lt_import iv_kind = abap_func_exporting
                                  CHANGING  ct_ptab = lt_ptab ).
        ENDIF.
        IF lv_error IS INITIAL.
          lv_error = bind_inputs( EXPORTING it_args = lt_args it_params = lt_changing iv_kind = abap_func_changing
                                  CHANGING  ct_ptab = lt_ptab ).
        ENDIF.
        IF lv_error IS INITIAL.
          lv_error = bind_inputs( EXPORTING it_args = lt_args it_params = lt_tables iv_kind = abap_func_tables
                                  CHANGING  ct_ptab = lt_ptab ).
        ENDIF.
      CATCH cx_root INTO DATA(lx_args).
        lv_error = |The arguments could not be read: { lx_args->get_text( ) }|.
    ENDTRY.
    IF lv_error IS NOT INITIAL.
      rs_response = build_error( iv_id = is_message-id iv_code = 'BAD_PARAM' iv_message = |{ lv_error } (the function was not called)| ).
      RETURN.
    ENDIF.

    " Function's EXPORT params: we IMPORT values FROM the function
    LOOP AT lt_export INTO DATA(ls_exp).
      DATA(lo_data) = create_param_data( ls_exp ).
      IF lo_data IS BOUND.
        INSERT VALUE #( name = ls_exp-parameter kind = abap_func_importing value = lo_data ) INTO TABLE lt_ptab.
      ENDIF.
    ENDLOOP.

    INSERT VALUE #( name = 'OTHERS' value = 99 ) INTO TABLE lt_etab.

    TRY.
        CALL FUNCTION lv_function
          PARAMETER-TABLE lt_ptab
          EXCEPTION-TABLE lt_etab.
      CATCH cx_root INTO DATA(lx_call).
        rs_response = build_error( iv_id = is_message-id iv_code = 'CALL_ERROR' iv_message = lx_call->get_text( ) ).
        RETURN.
    ENDTRY.

    DATA(lv_subrc) = sy-subrc.
    DATA lv_msg TYPE string.
    IF lv_subrc <> 0 AND sy-msgid IS NOT INITIAL.
      MESSAGE ID sy-msgid TYPE 'S' NUMBER sy-msgno WITH sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4 INTO lv_msg.
    ENDIF.
    DATA(lv_o) = '{'.
    DATA(lv_c) = '}'.
    DATA lv_json TYPE string.
    lv_json = |{ lv_o }"subrc":{ lv_subrc },"message":"{ escape_json( lv_msg ) }","exports":{ lv_o }|.

    DATA lv_first TYPE abap_bool VALUE abap_true.
    DATA lv_str TYPE string.
    LOOP AT lt_ptab INTO DATA(ls_out) WHERE kind = abap_func_importing.
      ASSIGN ls_out-value->* TO FIELD-SYMBOL(<fs_out>).
      IF sy-subrc = 0.
        IF lv_first = abap_false.
          lv_json = |{ lv_json },|.
        ENDIF.
        DATA(lv_pname) = CONV string( ls_out-name ).
        CONDENSE lv_pname.
        " An EXPORTING parameter can be a scalar, a structure or a table
        " type (RFC_READ_TABLE's ET_DATA). Taking everything non-elementary
        " for a structure raised CX_SY_MOVE_CAST_ERROR here, after the
        " function had already run (issue #151).
        DATA(lo_exp_type) = cl_abap_typedescr=>describe_by_data( <fs_out> ).
        IF lo_exp_type->kind = cl_abap_typedescr=>kind_elem.
          TRY.
              lv_str = <fs_out>.
              lv_str = escape_json( lv_str ).
            CATCH cx_root.
              lv_str = ''.
          ENDTRY.
          lv_json = |{ lv_json }"{ lv_pname }":"{ lv_str }"|.
        ELSEIF lo_exp_type->kind = cl_abap_typedescr=>kind_table.
          lv_json = |{ lv_json }"{ lv_pname }":{ serialize_table( <fs_out> ) }|.
        ELSEIF lo_exp_type->kind <> cl_abap_typedescr=>kind_struct.
          lv_json = |{ lv_json }"{ lv_pname }":"[complex]"|.
        ELSE.
          lv_json = |{ lv_json }"{ lv_pname }":{ lv_o }|.
          DATA(lo_exp_struc) = CAST cl_abap_structdescr( lo_exp_type ).
          DATA lv_exp_first TYPE abap_bool.
          lv_exp_first = abap_true.
          LOOP AT lo_exp_struc->components INTO DATA(ls_exp_comp).
            IF lv_exp_first = abap_false.
              lv_json = |{ lv_json },|.
            ENDIF.
            ASSIGN COMPONENT ls_exp_comp-name OF STRUCTURE <fs_out> TO FIELD-SYMBOL(<fs_exp_comp>).
            IF sy-subrc = 0.
              DATA(lo_comp_type) = cl_abap_typedescr=>describe_by_data( <fs_exp_comp> ).
              IF lo_comp_type->kind = cl_abap_typedescr=>kind_elem.
                TRY.
                    lv_str = <fs_exp_comp>.
                    lv_str = escape_json( lv_str ).
                  CATCH cx_root.
                    lv_str = ''.
                ENDTRY.
              ELSE.
                lv_str = '[complex]'.
              ENDIF.
              lv_json = |{ lv_json }"{ ls_exp_comp-name }":"{ lv_str }"|.
            ENDIF.
            lv_exp_first = abap_false.
          ENDLOOP.
          lv_json = |{ lv_json }{ lv_c }|.
        ENDIF.
        lv_first = abap_false.
      ENDIF.
    ENDLOOP.

    lv_json = |{ lv_json }{ lv_c },"tables":{ lv_o }|.

    lv_first = abap_true.
    LOOP AT lt_ptab INTO ls_out WHERE kind = abap_func_tables.
      ASSIGN ls_out-value->* TO FIELD-SYMBOL(<fs_tab>).
      IF sy-subrc = 0.
        IF lv_first = abap_false.
          lv_json = |{ lv_json },|.
        ENDIF.
        lv_pname = CONV string( ls_out-name ).
        CONDENSE lv_pname.
        lv_json = |{ lv_json }"{ lv_pname }":{ serialize_table( <fs_tab> ) }|.
        lv_first = abap_false.
      ENDIF.
    ENDLOOP.

    lv_json = |{ lv_json }{ lv_c }{ lv_c }|.
    rs_response = VALUE #( id = is_message-id success = abap_true data = lv_json ).
  ENDMETHOD.


  METHOD create_param_data.
    DATA lv_type TYPE string.

    IF strlen( is_param-typ ) > 0.
      lv_type = is_param-typ.
    ELSEIF strlen( is_param-dbfield ) > 0.
      lv_type = is_param-dbfield.
    ELSE.
      CREATE DATA ro_data TYPE string.
      RETURN.
    ENDIF.

    TRY.
        CREATE DATA ro_data TYPE (lv_type).
      CATCH cx_sy_create_data_error.
        TRY.
            CREATE DATA ro_data TYPE string.
          CATCH cx_root.
            CLEAR ro_data.
        ENDTRY.
    ENDTRY.
  ENDMETHOD.


  METHOD create_table_data.
    DATA lv_type TYPE string.

    IF strlen( is_param-typ ) > 0.
      lv_type = is_param-typ.
    ELSEIF strlen( is_param-dbfield ) > 0.
      lv_type = is_param-dbfield.
    ELSE.
      RETURN.
    ENDIF.

    " A TABLES parameter is typed by its line — or, when the reference is
    " a table type such as DYCATT_TAB, by the table itself; a table of
    " tables is what the function refuses as incompatible.
    TRY.
        DATA lo_type TYPE REF TO cl_abap_typedescr.
        cl_abap_typedescr=>describe_by_name( EXPORTING p_name = lv_type RECEIVING p_descr_ref = lo_type EXCEPTIONS OTHERS = 1 ).
        IF sy-subrc = 0 AND lo_type IS BOUND AND lo_type->kind = cl_abap_typedescr=>kind_table.
          CREATE DATA ro_data TYPE (lv_type).
        ELSE.
          CREATE DATA ro_data TYPE STANDARD TABLE OF (lv_type).
        ENDIF.
      CATCH cx_sy_create_data_error.
        CLEAR ro_data.
    ENDTRY.
  ENDMETHOD.


  METHOD handle_get_metadata.
    DATA(lv_function) = extract_param( iv_params = is_message-params iv_name = 'function' ).
    IF lv_function IS INITIAL.
      rs_response = build_error( iv_id = is_message-id iv_code = 'MISSING_PARAM' iv_message = 'Parameter function is required' ).
      RETURN.
    ENDIF.
    TRANSLATE lv_function TO UPPER CASE.

    DATA lt_import TYPE tt_param_info.
    DATA lt_export TYPE tt_param_info.
    DATA lt_changing TYPE tt_param_info.
    DATA lt_tables TYPE tt_param_info.

    IF get_func_interface( EXPORTING iv_function = CONV #( lv_function )
                           IMPORTING et_import = lt_import et_export = lt_export
                                     et_changing = lt_changing et_tables = lt_tables ) = abap_false.
      rs_response = build_error( iv_id = is_message-id iv_code = 'FUNC_NOT_FOUND' iv_message = |Function { lv_function } not found| ).
      RETURN.
    ENDIF.

    DATA(lv_o) = '{'.
    DATA(lv_c) = '}'.
    DATA lv_json TYPE string.
    lv_json = |{ lv_o }"function":"{ lv_function }","parameters":[|.

    DATA lv_first TYPE abap_bool VALUE abap_true.

    LOOP AT lt_import INTO DATA(ls_i).
      IF lv_first = abap_false. lv_json = |{ lv_json },|. ENDIF.
      DATA(lv_typ) = COND string( WHEN strlen( ls_i-typ ) > 0 THEN ls_i-typ ELSE ls_i-dbfield ).
      DATA(lv_opt) = COND string( WHEN ls_i-optional = abap_true THEN 'true' ELSE 'false' ).
      DATA(lv_pname) = CONV string( ls_i-parameter ).
      CONDENSE lv_pname.
      lv_json = |{ lv_json }{ lv_o }"name":"{ lv_pname }","kind":"importing","type":"{ lv_typ }","optional":{ lv_opt }{ lv_c }|.
      lv_first = abap_false.
    ENDLOOP.

    LOOP AT lt_export INTO DATA(ls_e).
      IF lv_first = abap_false. lv_json = |{ lv_json },|. ENDIF.
      lv_typ = COND string( WHEN strlen( ls_e-typ ) > 0 THEN ls_e-typ ELSE ls_e-dbfield ).
      lv_pname = CONV string( ls_e-parameter ).
      CONDENSE lv_pname.
      lv_json = |{ lv_json }{ lv_o }"name":"{ lv_pname }","kind":"exporting","type":"{ lv_typ }","optional":true{ lv_c }|.
      lv_first = abap_false.
    ENDLOOP.

    LOOP AT lt_changing INTO DATA(ls_ch).
      IF lv_first = abap_false. lv_json = |{ lv_json },|. ENDIF.
      lv_typ = COND string( WHEN strlen( ls_ch-typ ) > 0 THEN ls_ch-typ ELSE ls_ch-dbfield ).
      lv_pname = CONV string( ls_ch-parameter ).
      CONDENSE lv_pname.
      lv_json = |{ lv_json }{ lv_o }"name":"{ lv_pname }","kind":"changing","type":"{ lv_typ }","optional":true{ lv_c }|.
      lv_first = abap_false.
    ENDLOOP.

    LOOP AT lt_tables INTO DATA(ls_t).
      IF lv_first = abap_false. lv_json = |{ lv_json },|. ENDIF.
      lv_typ = COND string( WHEN strlen( ls_t-typ ) > 0 THEN ls_t-typ ELSE ls_t-dbfield ).
      lv_pname = CONV string( ls_t-parameter ).
      CONDENSE lv_pname.
      lv_json = |{ lv_json }{ lv_o }"name":"{ lv_pname }","kind":"tables","type":"{ lv_typ }","optional":true{ lv_c }|.
      lv_first = abap_false.
    ENDLOOP.

    lv_json = |{ lv_json }]{ lv_c }|.
    rs_response = VALUE #( id = is_message-id success = abap_true data = lv_json ).
  ENDMETHOD.


  METHOD get_func_interface.
    rv_success = abap_false.
    CLEAR: et_import, et_export, et_changing, et_tables.

    DATA lt_import TYPE STANDARD TABLE OF rsimp.
    DATA lt_export TYPE STANDARD TABLE OF rsexp.
    DATA lt_changing TYPE STANDARD TABLE OF rscha.
    DATA lt_tables TYPE STANDARD TABLE OF rstbl.
    DATA lt_except TYPE STANDARD TABLE OF rsexc.

    CALL FUNCTION 'FUNCTION_IMPORT_INTERFACE'
      EXPORTING
        funcname           = iv_function
      TABLES
        import_parameter   = lt_import
        export_parameter   = lt_export
        changing_parameter = lt_changing
        tables_parameter   = lt_tables
        exception_list     = lt_except
      EXCEPTIONS
        error_message      = 1
        function_not_found = 2
        invalid_name       = 3
        OTHERS             = 4.

    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    LOOP AT lt_import INTO DATA(ls_i).
      INSERT VALUE #( parameter = ls_i-parameter kind = 'I' typ = ls_i-typ dbfield = ls_i-dbfield
                      optional = xsdbool( ls_i-optional = abap_true OR ls_i-default IS NOT INITIAL ) ) INTO TABLE et_import.
    ENDLOOP.
    LOOP AT lt_export INTO DATA(ls_e).
      INSERT VALUE #( parameter = ls_e-parameter kind = 'E' typ = ls_e-typ dbfield = ls_e-dbfield ) INTO TABLE et_export.
    ENDLOOP.
    LOOP AT lt_changing INTO DATA(ls_ch).
      INSERT VALUE #( parameter = ls_ch-parameter kind = 'C' typ = ls_ch-typ dbfield = ls_ch-dbfield optional = ls_ch-optional ) INTO TABLE et_changing.
    ENDLOOP.
    LOOP AT lt_tables INTO DATA(ls_t).
      INSERT VALUE #( parameter = ls_t-parameter kind = 'T' typ = ls_t-typ dbfield = ls_t-dbstruct optional = ls_t-optional ) INTO TABLE et_tables.
    ENDLOOP.

    rv_success = abap_true.
  ENDMETHOD.


  METHOD handle_search.
    DATA lv_pattern TYPE string.
    lv_pattern = extract_param( iv_params = is_message-params iv_name = 'pattern' ).
    IF lv_pattern IS INITIAL.
      lv_pattern = '%'.
    ENDIF.
    TRANSLATE lv_pattern TO UPPER CASE.
    REPLACE ALL OCCURRENCES OF '*' IN lv_pattern WITH '%'.

    DATA lt_funcs TYPE STANDARD TABLE OF rs38l_fnam.
    SELECT funcname FROM tfdir INTO TABLE lt_funcs
      UP TO 100 ROWS
      WHERE funcname LIKE lv_pattern
      ORDER BY funcname.

    DATA lv_json TYPE string.
    DATA lv_first TYPE abap_bool VALUE abap_true.
    lv_json = '['.
    LOOP AT lt_funcs INTO DATA(lv_func).
      IF lv_first = abap_false.
        CONCATENATE lv_json ',' INTO lv_json.
      ENDIF.
      CONCATENATE lv_json '{"name":"' lv_func '"}' INTO lv_json.
      lv_first = abap_false.
    ENDLOOP.
    CONCATENATE lv_json ']' INTO lv_json.

    rs_response = VALUE #( id = is_message-id success = abap_true data = lv_json ).
  ENDMETHOD.


  METHOD handle_ping.
    DATA lv_ts TYPE string.
    lv_ts = sy-datum && sy-uzeit.
    rs_response = VALUE #( id = is_message-id success = abap_true data = '{"pong":true,"timestamp":"' && lv_ts && '"}' ).
  ENDMETHOD.


  METHOD extract_param.
    DATA lv_name TYPE string.
    lv_name = iv_name.
    CONDENSE lv_name.

    " The string value after "NAME": — up to the next quote that is not
    " escaped. Anything else after the key (an object, a number) is not a
    " string value and gives nothing.
    DATA(lv_key) = |"{ lv_name }":|.
    DATA lv_pos TYPE i.
    FIND lv_key IN iv_params MATCH OFFSET lv_pos.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    DATA(lv_i) = lv_pos + strlen( lv_key ).
    DATA(lv_len) = strlen( iv_params ).
    DATA(lv_blank) = | { cl_abap_char_utilities=>cr_lf }{ cl_abap_char_utilities=>horizontal_tab }|.
    WHILE lv_i < lv_len AND iv_params+lv_i(1) CO lv_blank.
      lv_i = lv_i + 1.
    ENDWHILE.
    IF lv_i >= lv_len OR iv_params+lv_i(1) <> '"'.
      RETURN.
    ENDIF.
    lv_i = lv_i + 1.
    DATA(lv_from) = lv_i.
    WHILE lv_i < lv_len.
      DATA(lv_ch) = iv_params+lv_i(1).
      IF lv_ch = '\'.
        lv_i = lv_i + 2.
        CONTINUE.
      ENDIF.
      IF lv_ch = '"'.
        DATA(lv_count) = lv_i - lv_from.
        rv_value = iv_params+lv_from(lv_count).
        RETURN.
      ENDIF.
      lv_i = lv_i + 1.
    ENDWHILE.
  ENDMETHOD.


  METHOD bind_inputs.
    DATA lo_data TYPE REF TO data.
    DATA lv_name TYPE string.
    FIELD-SYMBOLS <fs_value> TYPE any.

    LOOP AT it_params INTO DATA(ls_param).
      lv_name = ls_param-parameter.
      CONDENSE lv_name.
      READ TABLE it_args INTO DATA(ls_arg) WITH KEY name = lv_name.
      DATA(lv_given) = xsdbool( sy-subrc = 0 ).

      " An optional parameter that was not given is not bound: bound with
      " an initial value it would override the function's default. A TABLES
      " parameter is always bound, as its rows are part of the answer.
      IF lv_given = abap_false AND iv_kind <> abap_func_tables.
        IF ls_param-optional = abap_true.
          CONTINUE.
        ENDIF.
        rv_error = |Parameter { lv_name } is required|.
        RETURN.
      ENDIF.

      IF iv_kind = abap_func_tables.
        lo_data = create_table_data( ls_param ).
      ELSE.
        lo_data = create_param_data( ls_param ).
      ENDIF.
      IF lo_data IS NOT BOUND.
        IF lv_given = abap_true.
          rv_error = |Parameter { lv_name }: a value of its type could not be created|.
          RETURN.
        ENDIF.
        CONTINUE.
      ENDIF.

      IF lv_given = abap_true.
        ASSIGN lo_data->* TO <fs_value>.
        rv_error = fill_value( EXPORTING iv_raw = ls_arg-raw iv_path = lv_name CHANGING cv_value = <fs_value> ).
        IF rv_error IS NOT INITIAL.
          RETURN.
        ENDIF.
      ENDIF.
      INSERT VALUE #( name = ls_param-parameter kind = iv_kind value = lo_data ) INTO TABLE ct_ptab.
    ENDLOOP.
  ENDMETHOD.


  METHOD split_json.
    DATA lv_pos TYPE i.
    DATA ls_arg TYPE ty_arg.

    CLEAR et_args.
    DATA(lv_len) = strlen( iv_json ).
    rv_error = 'Malformed JSON'.

    skip_blanks( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ).
    IF lv_pos >= lv_len.
      RETURN.
    ENDIF.
    DATA(lv_open) = substring( val = iv_json off = lv_pos len = 1 ).
    IF lv_open <> '{' AND lv_open <> '['.
      RETURN.
    ENDIF.
    DATA(lv_close) = COND string( WHEN lv_open = '{' THEN '}' ELSE ']' ).
    lv_pos = lv_pos + 1.
    skip_blanks( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ).

    IF lv_pos < lv_len AND substring( val = iv_json off = lv_pos len = 1 ) = lv_close.
      lv_pos = lv_pos + 1.
    ELSE.
      DO.
        CLEAR ls_arg.
        IF lv_open = '{'.
          IF lv_pos >= lv_len OR substring( val = iv_json off = lv_pos len = 1 ) <> '"'.
            RETURN.
          ENDIF.
          ls_arg-name = unquote_json( read_json_value( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ) ).
          skip_blanks( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ).
          IF lv_pos >= lv_len OR substring( val = iv_json off = lv_pos len = 1 ) <> ':'.
            RETURN.
          ENDIF.
          lv_pos = lv_pos + 1.
          skip_blanks( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ).
        ENDIF.
        ls_arg-raw = read_json_value( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ).
        IF ls_arg-raw IS INITIAL.
          RETURN.
        ENDIF.
        APPEND ls_arg TO et_args.
        skip_blanks( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ).
        IF lv_pos >= lv_len.
          RETURN.
        ENDIF.
        DATA(lv_next) = substring( val = iv_json off = lv_pos len = 1 ).
        lv_pos = lv_pos + 1.
        IF lv_next = lv_close.
          EXIT.
        ELSEIF lv_next <> ','.
          RETURN.
        ENDIF.
        skip_blanks( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ).
      ENDDO.
    ENDIF.

    skip_blanks( EXPORTING iv_json = iv_json CHANGING cv_pos = lv_pos ).
    IF lv_pos = lv_len.
      CLEAR rv_error.
    ENDIF.
  ENDMETHOD.


  METHOD read_json_value.
    " The JSON text of the value at the position, which moves behind it.
    " Nothing when there is no complete value.
    DATA lv_depth TYPE i.
    DATA(lv_in_str) = abap_false.
    DATA(lv_len) = strlen( iv_json ).
    DATA(lv_from) = cv_pos.

    WHILE cv_pos < lv_len.
      DATA(lv_ch) = substring( val = iv_json off = cv_pos len = 1 ).
      IF lv_in_str = abap_true.
        IF lv_ch = '\'.
          cv_pos = cv_pos + 1.
        ELSEIF lv_ch = '"'.
          lv_in_str = abap_false.
          IF lv_depth = 0.
            cv_pos = cv_pos + 1.
            rv_raw = substring( val = iv_json off = lv_from len = cv_pos - lv_from ).
            RETURN.
          ENDIF.
        ENDIF.
      ELSEIF lv_ch = '"'.
        lv_in_str = abap_true.
      ELSEIF lv_ch = '{' OR lv_ch = '['.
        lv_depth = lv_depth + 1.
      ELSEIF lv_depth = 0 AND ( lv_ch = ',' OR lv_ch = '}' OR lv_ch = ']' OR lv_ch CO | \t\r\n| ).
        rv_raw = substring( val = iv_json off = lv_from len = cv_pos - lv_from ).
        RETURN.
      ELSEIF lv_ch = '}' OR lv_ch = ']'.
        lv_depth = lv_depth - 1.
        IF lv_depth = 0.
          cv_pos = cv_pos + 1.
          rv_raw = substring( val = iv_json off = lv_from len = cv_pos - lv_from ).
          RETURN.
        ENDIF.
      ENDIF.
      cv_pos = cv_pos + 1.
    ENDWHILE.
  ENDMETHOD.


  METHOD skip_blanks.
    DATA(lv_len) = strlen( iv_json ).
    WHILE cv_pos < lv_len AND substring( val = iv_json off = cv_pos len = 1 ) CO | \t\r\n|.
      cv_pos = cv_pos + 1.
    ENDWHILE.
  ENDMETHOD.


  METHOD unquote_json.
    " The text of a JSON string, escapes resolved. Built from substrings,
    " which are strings: a character field would lose its blank.
    DATA lv_off TYPE i VALUE 1.
    DATA(lv_end) = strlen( iv_raw ) - 1.

    WHILE lv_off < lv_end.
      DATA(lv_hit) = find( val = iv_raw sub = '\' off = lv_off ).
      IF lv_hit < 0.
        rv_value = rv_value && substring( val = iv_raw off = lv_off len = lv_end - lv_off ).
        RETURN.
      ENDIF.
      rv_value = rv_value && substring( val = iv_raw off = lv_off len = lv_hit - lv_off ).
      DATA(lv_esc) = substring( val = iv_raw off = lv_hit + 1 len = 1 ).
      lv_off = lv_hit + 2.
      CASE lv_esc.
        WHEN 'n'.
          rv_value = rv_value && |\n|.
        WHEN 'r'.
          rv_value = rv_value && |\r|.
        WHEN 't'.
          rv_value = rv_value && |\t|.
        WHEN 'b'.
          rv_value = rv_value && cl_abap_char_utilities=>backspace.
        WHEN 'f'.
          rv_value = rv_value && cl_abap_char_utilities=>form_feed.
        WHEN 'u'.
          " Go sends & < > this way too, so this is not a rare case.
          DATA(lv_char) = cl_abap_conv_in_ce=>uccp( to_upper( substring( val = iv_raw off = lv_off len = 4 ) ) ).
          IF lv_char = space.
            rv_value = rv_value && ` `.
          ELSE.
            rv_value = rv_value && lv_char.
          ENDIF.
          lv_off = lv_off + 4.
        WHEN OTHERS.
          rv_value = rv_value && lv_esc.
      ENDCASE.
    ENDWHILE.
  ENDMETHOD.


  METHOD fill_value.
    " Sets a parameter, a field or a table line from JSON text. Names and
    " values are checked at every level; /ui2/cl_json skips what it does
    " not know or cannot convert, which is how arguments used to get lost.
    DATA lt_args TYPE tt_arg.
    DATA lr_line TYPE REF TO data.
    DATA lv_text TYPE string.
    FIELD-SYMBOLS <fs_comp> TYPE any.
    FIELD-SYMBOLS <fs_table> TYPE ANY TABLE.
    FIELD-SYMBOLS <fs_line> TYPE any.

    CLEAR cv_value.
    IF iv_raw = 'null'.
      RETURN.
    ENDIF.
    DATA(lv_kind) = cl_abap_typedescr=>describe_by_data( cv_value )->kind.
    DATA(lv_first) = substring( val = iv_raw off = 0 len = 1 ).

    IF lv_kind = cl_abap_typedescr=>kind_elem.
      IF lv_first = '{' OR lv_first = '['.
        rv_error = |{ iv_path } takes a single value, not an object or a list|.
        RETURN.
      ELSEIF lv_first = '"'.
        lv_text = unquote_json( iv_raw ).
      ELSEIF iv_raw = 'true'.
        lv_text = 'X'.
      ELSEIF iv_raw <> 'false'.
        lv_text = iv_raw.
      ENDIF.
      rv_error = fill_elementary( EXPORTING iv_value = lv_text iv_path = iv_path CHANGING cv_value = cv_value ).
      RETURN.
    ENDIF.

    " JSON handed over inside a string, by a client that can only send
    " strings. An empty string leaves the parameter initial.
    IF lv_first = '"'.
      lv_text = condense( val = unquote_json( iv_raw ) del = | \t\r\n| from = `` ).
      IF lv_text IS INITIAL.
        RETURN.
      ENDIF.
      IF substring( val = lv_text off = 0 len = 1 ) CO '{['.
        rv_error = fill_value( EXPORTING iv_raw = lv_text iv_path = iv_path CHANGING cv_value = cv_value ).
        RETURN.
      ENDIF.
    ENDIF.

    CASE lv_kind.
      WHEN cl_abap_typedescr=>kind_struct.
        IF lv_first <> '{'.
          rv_error = |{ iv_path } is a structure and takes a JSON object|.
          RETURN.
        ENDIF.
      WHEN cl_abap_typedescr=>kind_table.
        IF lv_first <> '['.
          rv_error = |{ iv_path } is a table and takes a JSON array|.
          RETURN.
        ENDIF.
      WHEN OTHERS.
        rv_error = |{ iv_path } is a reference and cannot be passed|.
        RETURN.
    ENDCASE.

    rv_error = split_json( EXPORTING iv_json = iv_raw IMPORTING et_args = lt_args ).
    IF rv_error IS NOT INITIAL.
      rv_error = |{ iv_path }: { rv_error }|.
      RETURN.
    ENDIF.

    IF lv_kind = cl_abap_typedescr=>kind_struct.
      LOOP AT lt_args INTO DATA(ls_arg).
        DATA(lv_name) = to_upper( ls_arg-name ).
        UNASSIGN <fs_comp>.
        IF lv_name IS NOT INITIAL.
          ASSIGN COMPONENT lv_name OF STRUCTURE cv_value TO <fs_comp>.
        ENDIF.
        IF <fs_comp> IS NOT ASSIGNED.
          rv_error = |{ iv_path } has no field { lv_name }|.
          RETURN.
        ENDIF.
        rv_error = fill_value( EXPORTING iv_raw = ls_arg-raw iv_path = |{ iv_path }-{ lv_name }| CHANGING cv_value = <fs_comp> ).
        IF rv_error IS NOT INITIAL.
          RETURN.
        ENDIF.
      ENDLOOP.
      RETURN.
    ENDIF.

    ASSIGN cv_value TO <fs_table>.
    DATA lv_row TYPE i.
    LOOP AT lt_args INTO ls_arg.
      lv_row = lv_row + 1.
      CREATE DATA lr_line LIKE LINE OF <fs_table>.
      ASSIGN lr_line->* TO <fs_line>.
      rv_error = fill_value( EXPORTING iv_raw = ls_arg-raw iv_path = |{ iv_path }[{ lv_row }]| CHANGING cv_value = <fs_line> ).
      IF rv_error IS NOT INITIAL.
        RETURN.
      ENDIF.
      INSERT <fs_line> INTO TABLE <fs_table>.
      IF sy-subrc <> 0.
        rv_error = |{ iv_path }[{ lv_row }] repeats the key of another row|.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.


  METHOD fill_elementary.
    " Only a value the field holds unchanged is set. MOVE would cut a text,
    " round a number and drop letters from a NUMC without a word. The
    " message names the field, never the value: it may be a password.
    DATA lv_number TYPE decfloat34.
    DATA lv_text TYPE string.

    CLEAR cv_value.
    IF iv_value IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lo_type) = cl_abap_typedescr=>describe_by_data( cv_value ).
    DATA(lv_chars) = lo_type->length / cl_abap_char_utilities=>charsize.
    lv_text = iv_value.

    TRY.
        CASE lo_type->type_kind.
          WHEN cl_abap_typedescr=>typekind_char.
            lv_text = shift_right( val = lv_text sub = ` ` ).
            IF strlen( lv_text ) > lv_chars.
              rv_error = |{ iv_path } holds { lv_chars } characters, the value has { strlen( lv_text ) }|.
              RETURN.
            ENDIF.
            cv_value = lv_text.
          WHEN cl_abap_typedescr=>typekind_num.
            IF lv_text CN '0123456789' OR strlen( lv_text ) > lv_chars.
              rv_error = |{ iv_path } takes up to { lv_chars } digits|.
              RETURN.
            ENDIF.
            cv_value = lv_text.
          WHEN cl_abap_typedescr=>typekind_date.
            REPLACE ALL OCCURRENCES OF '-' IN lv_text WITH ''.
            IF lv_text CN '0123456789' OR strlen( lv_text ) <> 8.
              rv_error = |{ iv_path } takes a date as YYYYMMDD|.
              RETURN.
            ENDIF.
            cv_value = lv_text.
          WHEN cl_abap_typedescr=>typekind_time.
            REPLACE ALL OCCURRENCES OF ':' IN lv_text WITH ''.
            IF lv_text CN '0123456789' OR strlen( lv_text ) <> 6.
              rv_error = |{ iv_path } takes a time as HHMMSS|.
              RETURN.
            ENDIF.
            cv_value = lv_text.
          WHEN cl_abap_typedescr=>typekind_hex OR cl_abap_typedescr=>typekind_xstring.
            lv_text = to_upper( lv_text ).
            IF lv_text CN '0123456789ABCDEF' OR strlen( lv_text ) MOD 2 <> 0
                OR ( lo_type->type_kind = cl_abap_typedescr=>typekind_hex AND strlen( lv_text ) > 2 * lo_type->length ).
              rv_error = |{ iv_path } takes bytes as hexadecimal digits, no more than it holds|.
              RETURN.
            ENDIF.
            cv_value = lv_text.
          WHEN cl_abap_typedescr=>typekind_int OR cl_abap_typedescr=>typekind_int1 OR cl_abap_typedescr=>typekind_int2
              OR cl_abap_typedescr=>typekind_int8 OR cl_abap_typedescr=>typekind_packed
              OR cl_abap_typedescr=>typekind_decfloat16 OR cl_abap_typedescr=>typekind_decfloat34.
            lv_number = lv_text.
            cv_value = lv_number.
            IF cv_value <> lv_number.
              rv_error = |{ iv_path } cannot hold this number exactly|.
            ENDIF.
          WHEN OTHERS.
            cv_value = lv_text.
        ENDCASE.
      CATCH cx_root.
        rv_error = |{ iv_path } does not take this value|.
    ENDTRY.
  ENDMETHOD.


  METHOD serialize_table.
    " A table becomes a JSON array. A structured line becomes an object of
    " strings, an elementary line a string. The TABLES section and table-typed
    " EXPORTING parameters share this, so both come back in the same shape.
    DATA(lv_o) = '{'.
    DATA(lv_c) = '}'.
    DATA lv_str TYPE string.
    DATA lv_row_first TYPE abap_bool VALUE abap_true.
    DATA lv_comp_first TYPE abap_bool.

    rv_json = '['.
    TRY.
        LOOP AT it_table ASSIGNING FIELD-SYMBOL(<fs_row>).
          IF lv_row_first = abap_false.
            rv_json = |{ rv_json },|.
          ENDIF.
          lv_row_first = abap_false.

          DATA(lo_row_type) = cl_abap_typedescr=>describe_by_data( <fs_row> ).
          IF lo_row_type->kind = cl_abap_typedescr=>kind_elem.
            TRY.
                lv_str = <fs_row>.
                lv_str = escape_json( lv_str ).
              CATCH cx_root.
                lv_str = ''.
            ENDTRY.
            rv_json = |{ rv_json }"{ lv_str }"|.
            CONTINUE.
          ENDIF.

          rv_json = |{ rv_json }{ lv_o }|.
          DATA(lo_struc) = CAST cl_abap_structdescr( lo_row_type ).
          lv_comp_first = abap_true.
          LOOP AT lo_struc->components INTO DATA(ls_comp).
            IF lv_comp_first = abap_false.
              rv_json = |{ rv_json },|.
            ENDIF.
            ASSIGN COMPONENT ls_comp-name OF STRUCTURE <fs_row> TO FIELD-SYMBOL(<fs_comp>).
            IF sy-subrc = 0.
              DATA(lo_type) = cl_abap_typedescr=>describe_by_data( <fs_comp> ).
              IF lo_type->kind = cl_abap_typedescr=>kind_elem.
                TRY.
                    lv_str = <fs_comp>.
                    lv_str = escape_json( lv_str ).
                  CATCH cx_root.
                    lv_str = ''.
                ENDTRY.
              ELSE.
                lv_str = '[complex]'.
              ENDIF.
              rv_json = |{ rv_json }"{ ls_comp-name }":"{ lv_str }"|.
            ENDIF.
            lv_comp_first = abap_false.
          ENDLOOP.
          rv_json = |{ rv_json }{ lv_c }|.
        ENDLOOP.
      CATCH cx_root.
        " A failure can come mid-row, after its '{' or a comma was written;
        " appending to that gives invalid JSON. Start over with one element.
        rv_json = |[{ lv_o }"error":"serialization failed"{ lv_c }|.
    ENDTRY.
    rv_json = |{ rv_json }]|.
  ENDMETHOD.


  METHOD escape_json.
    rv_escaped = iv_string.
    REPLACE ALL OCCURRENCES OF '\' IN rv_escaped WITH '\\'.
    REPLACE ALL OCCURRENCES OF '"' IN rv_escaped WITH '\"'.
    REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf IN rv_escaped WITH '\n'.
    REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>newline IN rv_escaped WITH '\n'.
    REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>horizontal_tab IN rv_escaped WITH '\t'.
  ENDMETHOD.


  METHOD build_error.
    DATA(lv_o) = '{'.
    DATA(lv_c) = '}'.
    rs_response = VALUE #(
      id      = iv_id
      success = abap_false
      error   = |{ lv_o }"code":"{ iv_code }","message":"{ escape_json( iv_message ) }"{ lv_c }|
    ).
  ENDMETHOD.


  METHOD handle_run_report.
    " Run a report via async RFC - workaround for APC_ILLEGAL_STATEMENT with SUBMIT
    " Uses STARTING NEW TASK to run in separate work process
    DATA: lv_report  TYPE progname,
          lv_variant TYPE raldb_vari,
          lv_task    TYPE string.

    DATA(lv_report_str) = extract_param( iv_params = is_message-params iv_name = 'report' ).
    DATA(lv_variant_str) = extract_param( iv_params = is_message-params iv_name = 'variant' ).

    IF lv_report_str IS INITIAL.
      rs_response = build_error( iv_id = is_message-id iv_code = 'MISSING_PARAM' iv_message = 'Parameter report is required' ).
      RETURN.
    ENDIF.

    TRANSLATE lv_report_str TO UPPER CASE.
    lv_report = lv_report_str.

    IF lv_variant_str IS NOT INITIAL.
      TRANSLATE lv_variant_str TO UPPER CASE.
      lv_variant = lv_variant_str.
    ENDIF.

    " Verify report exists
    SELECT SINGLE name FROM trdir INTO @DATA(lv_exists) WHERE name = @lv_report.
    IF sy-subrc <> 0.
      rs_response = build_error( iv_id = is_message-id iv_code = 'REPORT_NOT_FOUND' iv_message = |Report { lv_report } not found| ).
      RETURN.
    ENDIF.

    " Generate unique task name
    lv_task = |VSP_{ sy-uzeit }|.

    " Call RFC async to run in separate work process
    " This avoids APC_ILLEGAL_STATEMENT since SUBMIT happens in different process
    TRY.
        CALL FUNCTION 'RFC_ABAP_INSTALL_AND_RUN'
          STARTING NEW TASK lv_task
          EXPORTING
            program_name = lv_report
          EXCEPTIONS
            system_failure        = 1
            communication_failure = 2
            resource_failure      = 3
            OTHERS                = 4.

        IF sy-subrc <> 0.
          rs_response = build_error( iv_id = is_message-id iv_code = 'RFC_ERROR' iv_message = |Async RFC failed: { sy-subrc }| ).
          RETURN.
        ENDIF.

      CATCH cx_root INTO DATA(lx_error).
        rs_response = build_error( iv_id = is_message-id iv_code = 'RFC_ERROR' iv_message = lx_error->get_text( ) ).
        RETURN.
    ENDTRY.

    " Success response - note that execution is async
    DATA(lv_o) = '{'.
    DATA(lv_c) = '}'.
    DATA lv_json TYPE string.
    lv_json = |{ lv_o }"status":"started","report":"{ lv_report }","task":"{ lv_task }","mode":"async_rfc"{ lv_c }|.

    rs_response = VALUE #( id = is_message-id success = abap_true data = lv_json ).
  ENDMETHOD.
ENDCLASS.
