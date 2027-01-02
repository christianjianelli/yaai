CLASS ycl_aai_rest_log DEFINITION
  PUBLIC
  INHERITING FROM ycl_aai_rest_base
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    TYPES: BEGIN OF ty_log_s,
             id       TYPE string,
             seqno    TYPE yde_aai_seqno,
             message  TYPE yde_aai_log_message,
             username TYPE usnam,
             log_date TYPE yde_aai_chat_date,
             log_time TYPE yde_aai_chat_time,
             msgid    TYPE symsgid,
             msgno    TYPE symsgno,
             msgty    TYPE bapi_mtype,
           END OF ty_log_s,

           ty_log_t TYPE STANDARD TABLE OF ty_log_s WITH EMPTY KEY,

           BEGIN OF ty_response_read_s,
             message TYPE ty_log_s,
           END OF ty_response_read_s,

           BEGIN OF ty_response_query_s,
             messages TYPE ty_log_t,
           END OF ty_response_query_s.

    METHODS yif_aai_rest_resource~read REDEFINITION.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.



CLASS ycl_aai_rest_log IMPLEMENTATION.

  METHOD yif_aai_rest_resource~read.

    DATA: lt_rng_id       TYPE RANGE OF yaai_log-id,
*          lt_rng_log_date TYPE RANGE OF yaai_log-log_date,
*          lt_rng_log_time TYPE RANGE OF yaai_log-log_time,
          lt_rng_username TYPE RANGE OF yaai_log-username.

    DATA: ls_response_read  TYPE ty_response_read_s,
          ls_response_query TYPE ty_response_query_s.

    DATA: l_json     TYPE string,
          l_username TYPE syst-uname,
          l_object   TYPE ust12-objct,
          l_field1   TYPE ust12-field VALUE 'USER' ##NO_TEXT,
          l_field2   TYPE ust12-field VALUE 'ACTVT' ##NO_TEXT,
          l_datefrom TYPE yaai_log-log_date,
          l_dateto   TYPE yaai_log-log_date,
          l_timefrom TYPE yaai_log-log_time,
          l_timeto   TYPE yaai_log-log_time,
          l_max_rows TYPE i.

    DATA(l_id) = to_upper( i_o_request->get_form_field( name = 'id' ) ).
    DATA(l_seqno) = i_o_request->get_form_field( name = 'seqno' ).

    SELECT SINGLE low
      FROM tvarvc
      WHERE name = @yif_aai_const=>c_chat_auth_obj_param
        AND type = 'P'
        AND numb = '0000'
       INTO @l_object.

    IF l_id IS NOT INITIAL AND l_seqno IS NOT INITIAL.

      SELECT SINGLE id, seqno, message, username, log_date, log_time, msgid, msgno, msgty
        FROM yaai_log
          WHERE id = @l_id
            AND seqno = @l_seqno
            INTO @DATA(ls_log).

      DATA(l_allowed) = xsdbool( sy-subrc = 0 ).

      IF l_allowed = abap_true AND ls_log-username <> sy-uname AND l_object IS NOT INITIAL.

        AUTHORITY-CHECK OBJECT l_object
          ID l_field1  FIELD ls_log-username
          ID l_field2  FIELD '03'.

        l_allowed = xsdbool( sy-subrc = 0 ).

      ENDIF.

      IF l_allowed = abap_false.

        "Log not found or no authorization for the logs of its owner
        i_o_response->set_status(
          EXPORTING
            code = 401
            reason = 'Unauthorized'
        ).

        RETURN.

      ENDIF.

      ls_response_read-message = CORRESPONDING #( ls_log ).

      l_json = /ui2/cl_json=>serialize(
        EXPORTING
          data = ls_response_read
          compress = abap_false
          pretty_name = /ui2/cl_json=>pretty_mode-camel_case
      ).

    ELSE.

      l_datefrom = i_o_request->get_form_field( name = 'datefrom' ).
      l_dateto = i_o_request->get_form_field( name = 'dateto' ).
      l_timefrom = i_o_request->get_form_field( name = 'timefrom' ).
      l_timeto = i_o_request->get_form_field( name = 'timeto' ).

      l_username = to_upper( condense( i_o_request->get_form_field( name = 'username' ) ) ).

      IF l_datefrom CO ' 0'.
        CLEAR l_datefrom.
      ENDIF.

      IF l_dateto CO ' 0'.
        CLEAR l_dateto.
      ENDIF.

      IF l_timefrom CO ' 0'.
        CLEAR l_timefrom.
      ENDIF.

      IF l_timeto CO ' 0'.
        CLEAR l_timeto.
      ENDIF.

      "Without a date or a chat id, only the latest 100 messages
      IF l_datefrom IS INITIAL AND l_dateto IS INITIAL AND l_id IS INITIAL.
        l_max_rows = 100.
      ENDIF.

      IF l_dateto IS INITIAL.
        l_dateto = COND #( WHEN l_datefrom IS NOT INITIAL THEN l_datefrom ELSE '99991231' ).
      ENDIF.

      IF l_timeto IS INITIAL.
        l_timeto = '235959'.
      ENDIF.

      IF l_id IS NOT INITIAL.
        lt_rng_id = VALUE #( ( sign = 'I' option = 'EQ' low = l_id ) ).
      ENDIF.

      lt_rng_username = VALUE #( ( sign = 'I' option = 'EQ' low = sy-uname ) ).

      IF l_username IS NOT INITIAL.

        IF l_object IS NOT INITIAL.

          AUTHORITY-CHECK OBJECT l_object
            ID l_field1  FIELD l_username
            ID l_field2  FIELD '03'.

          IF sy-subrc = 0.
            lt_rng_username = VALUE #( ( sign = 'I' option = 'EQ' low = l_username ) ).
          ENDIF.

        ELSE.
          lt_rng_username = VALUE #( ( sign = 'I' option = 'EQ' low = l_username ) ).
        ENDIF.

      ENDIF.

      "The times belong to the first and the last day. 0 rows = no limit
      SELECT id, seqno, message, username, log_date, log_time, msgid, msgno, msgty
        FROM yaai_log
        WHERE id IN @lt_rng_id
          AND username IN @lt_rng_username
          AND ( log_date > @l_datefrom
             OR ( log_date = @l_datefrom AND log_time >= @l_timefrom ) )
          AND ( log_date < @l_dateto
             OR ( log_date = @l_dateto AND log_time <= @l_timeto ) )
        ORDER BY log_date DESCENDING, log_time DESCENDING, seqno DESCENDING
        INTO TABLE @DATA(lt_log)
        UP TO @l_max_rows ROWS.

      IF l_username IS NOT INITIAL.
        DELETE lt_log WHERE username <> l_username.
      ENDIF.

      ls_response_query-messages = CORRESPONDING #( lt_log ).

      l_json = /ui2/cl_json=>serialize(
        EXPORTING
          data = ls_response_query
          compress = abap_false
          pretty_name = /ui2/cl_json=>pretty_mode-camel_case
      ).

    ENDIF.

    i_o_response->set_content_type( content_type = 'application/json' ).

    i_o_response->set_cdata(
      EXPORTING
        data = l_json
    ).

  ENDMETHOD.

ENDCLASS.
