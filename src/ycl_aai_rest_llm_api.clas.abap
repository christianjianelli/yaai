CLASS ycl_aai_rest_llm_api DEFINITION INHERITING FROM ycl_aai_rest_base
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    TYPES: BEGIN OF ty_model_s,
             model         TYPE string,
             default_model TYPE abap_bool,
             tools         TYPE abap_bool,
             vision        TYPE abap_bool,
             files         TYPE abap_bool,
             audio         TYPE abap_bool,
           END OF ty_model_s,

           BEGIN OF ty_oauth_s,
             base_url      TYPE string,
             client_id     TYPE string,
             client_secret TYPE string,
           END OF ty_oauth_s,

           ty_model_t TYPE STANDARD TABLE OF ty_model_s WITH EMPTY KEY,

           BEGIN OF ty_api_s,
             id       TYPE string,
             base_url TYPE string,
             disabled TYPE abap_bool,
             oauth    TYPE ty_oauth_s,
             models   TYPE ty_model_t,
           END OF ty_api_s,

           ty_api_t TYPE STANDARD TABLE OF ty_api_s WITH EMPTY KEY,

           BEGIN OF ty_response_s,
             apis  TYPE ty_api_t,
             error TYPE string,
           END OF ty_response_s,

           BEGIN OF ty_response_update_s,
             updated TYPE abap_bool,
             error   TYPE string,
           END OF ty_response_update_s.

    METHODS yif_aai_rest_resource~read REDEFINITION.

    METHODS yif_aai_rest_resource~update REDEFINITION.

  PROTECTED SECTION.

  PRIVATE SECTION.

    CONSTANTS mc_mask TYPE string VALUE '***' ##NO_TEXT.

    METHODS _mask_client_secret
      IMPORTING
                i_client_secret        TYPE string
      RETURNING VALUE(r_masked_secret) TYPE string.

    METHODS _set_update_response
      IMPORTING
        i_o_response TYPE REF TO if_http_response
        i_s_response TYPE ty_response_update_s.

ENDCLASS.



CLASS ycl_aai_rest_llm_api IMPLEMENTATION.

  METHOD yif_aai_rest_resource~read.

    DATA lt_models TYPE SORTED TABLE OF yaai_model
       WITH UNIQUE KEY id model.

    DATA: ls_api      TYPE ty_api_s,
          ls_response TYPE ty_response_s.

    DATA l_json TYPE string.

    DATA(l_id) = to_upper( i_o_request->get_form_field( name = 'id' ) ).

    IF l_id IS NOT INITIAL.

      APPEND INITIAL LINE TO ls_response-apis ASSIGNING FIELD-SYMBOL(<ls_api>).

      SELECT SINGLE id, base_url, disabled
        FROM yaai_api
        WHERE id = @l_id
        INTO CORRESPONDING FIELDS OF @<ls_api>.

      SELECT model, default_model, tools, vision, files, audio
        FROM yaai_model
        WHERE id = @l_id
        INTO CORRESPONDING FIELDS OF TABLE @<ls_api>-models.

      SELECT SINGLE base_url, client_id, client_secret
        FROM yaai_oauth
        WHERE id = @l_id
        INTO CORRESPONDING FIELDS OF @<ls_api>-oauth.

      "The complete client secret must never be returned
      <ls_api>-oauth-client_secret = me->_mask_client_secret( <ls_api>-oauth-client_secret ).

    ELSE.

      SELECT id, base_url, disabled
        FROM yaai_api
        INTO TABLE @DATA(lt_apis).                      "#EC CI_NOWHERE

      IF sy-subrc = 0.

        SELECT id, model, default_model, default_model, tools, vision, files, audio
          FROM yaai_model
          FOR ALL ENTRIES IN @lt_apis
          WHERE id = @lt_apis-id
          ORDER BY PRIMARY KEY
          INTO CORRESPONDING FIELDS OF TABLE @lt_models. "#EC CI_NO_TRANSFORM

        LOOP AT lt_apis ASSIGNING FIELD-SYMBOL(<ls_api_db>).

          APPEND INITIAL LINE TO ls_response-apis ASSIGNING <ls_api>.

          <ls_api>-id = <ls_api_db>-id.
          <ls_api>-base_url = <ls_api_db>-base_url.
          <ls_api>-disabled = <ls_api_db>-disabled.

          SELECT SINGLE base_url, client_id, client_secret
            FROM yaai_oauth
            WHERE id = @<ls_api>-id
            INTO CORRESPONDING FIELDS OF @<ls_api>-oauth.

          "The complete client secret must never be returned
          <ls_api>-oauth-client_secret = me->_mask_client_secret( <ls_api>-oauth-client_secret ).

          LOOP AT lt_models ASSIGNING FIELD-SYMBOL(<ls_model_db>)
            WHERE id = <ls_api_db>-id.

            APPEND VALUE #( model = <ls_model_db>-model
                            default_model = <ls_model_db>-default_model
                            tools = <ls_model_db>-tools
                            vision = <ls_model_db>-vision
                            files = <ls_model_db>-files
                            audio = <ls_model_db>-audio ) TO <ls_api>-models.

          ENDLOOP.

        ENDLOOP.

      ENDIF.

    ENDIF.

    l_json = /ui2/cl_json=>serialize(
     EXPORTING
       data = ls_response
       compress = abap_false
       pretty_name = /ui2/cl_json=>pretty_mode-camel_case
    ).

    i_o_response->set_content_type( content_type = 'application/json' ).

    i_o_response->set_cdata(
      EXPORTING
        data = l_json
    ).

  ENDMETHOD.

  METHOD yif_aai_rest_resource~update.

    DATA: ls_request  TYPE ty_api_s,
          ls_response TYPE ty_response_update_s,
          ls_oauth    TYPE yaai_oauth.

    DATA l_invalid_mask TYPE abap_bool.

    DATA(l_json) = i_o_request->get_cdata( ).

    DATA(lo_aai_util) = NEW ycl_aai_util( ).

    lo_aai_util->deserialize(
      EXPORTING
        i_json = l_json
        i_camel_case = abap_true
      IMPORTING
        e_data = ls_request
    ).

    ls_response-updated = abap_false.

    SELECT SINGLE *
      FROM yaai_oauth
      WHERE id = @ls_request-id
      INTO @ls_oauth.

    "The client application only knows the masked client secret and sends it back if it was not changed.
    "The masked value must never be saved
    IF find( val = ls_request-oauth-client_secret sub = mc_mask ) = 0.

      l_invalid_mask = xsdbool( ls_request-oauth-client_secret <> me->_mask_client_secret( ls_oauth-client_secret ) ).

      CLEAR ls_request-oauth-client_secret.

    ENDIF.

    "The client secret must be entered again if the client id or the URL is changed, otherwise the
    "stored secret could be sent to another server
    IF ls_request-oauth-client_id IS NOT INITIAL AND
       ls_request-oauth-client_secret IS INITIAL AND
       ( l_invalid_mask = abap_true OR
         ls_oauth-client_secret IS INITIAL OR
         ls_oauth-client_id <> ls_request-oauth-client_id OR
         ls_oauth-base_url <> ls_request-oauth-base_url ).

      MESSAGE e022(yaai) WITH ls_request-id INTO ls_response-error.

      me->_set_update_response( i_o_response = i_o_response
                                i_s_response = ls_response ).

      RETURN.

    ENDIF.

    UPDATE yaai_api
      SET base_url = @ls_request-base_url,
          disabled = @ls_request-disabled
      WHERE id = @ls_request-id.

    IF sy-subrc = 0.
      ls_response-updated = abap_true.
    ELSE.
      "TODO: handle error
    ENDIF.

    IF ls_request-oauth-client_id IS INITIAL.

      DELETE FROM yaai_oauth WHERE id = @ls_request-id.

    ELSEIF ls_request-oauth-client_secret IS NOT INITIAL.

      ls_oauth-id = ls_request-id.
      ls_oauth-base_url = ls_request-oauth-base_url.
      ls_oauth-client_id = ls_request-oauth-client_id.

      "Base64 is not a secure storage
      ls_oauth-client_secret = yif_aai_conn=>mc_oauth_secret_prefix &&
                               NEW ycl_aai_api_key( )->encode( ls_request-oauth-client_secret ).

      MODIFY yaai_oauth FROM @ls_oauth.

    ENDIF.

    DELETE FROM yaai_model
      WHERE id = @ls_request-id.

    LOOP AT ls_request-models ASSIGNING FIELD-SYMBOL(<ls_model>).

      INSERT yaai_model FROM @( VALUE yaai_model( id = ls_request-id
                                                    model = <ls_model>-model
                                                    default_model = <ls_model>-default_model
                                                    tools = <ls_model>-tools
                                                    vision = <ls_model>-vision
                                                    files = <ls_model>-files
                                                    audio = <ls_model>-audio ) ).

    ENDLOOP.

    me->_set_update_response( i_o_response = i_o_response
                              i_s_response = ls_response ).

  ENDMETHOD.

  METHOD _mask_client_secret.

    CLEAR r_masked_secret.

    IF i_client_secret IS INITIAL.
      RETURN.
    ENDIF.

    DATA(l_client_secret) = i_client_secret.

    IF find( val = l_client_secret sub = yif_aai_conn=>mc_oauth_secret_prefix ) = 0.

      l_client_secret = NEW ycl_aai_api_key( )->decode(
        substring_after( val = l_client_secret
                         sub = yif_aai_conn=>mc_oauth_secret_prefix ) ).

    ENDIF.

    r_masked_secret = mc_mask.

    "Show the last characters only if the client secret is long enough
    DATA(l_length) = strlen( l_client_secret ).

    IF l_length >= 16.
      r_masked_secret = mc_mask && substring( val = l_client_secret off = l_length - 4 len = 4 ).
    ENDIF.

  ENDMETHOD.

  METHOD _set_update_response.

    DATA(l_json) = /ui2/cl_json=>serialize(
      EXPORTING
        data = i_s_response
        compress = abap_false
        pretty_name = /ui2/cl_json=>pretty_mode-camel_case
    ).

    i_o_response->set_content_type( content_type = 'application/json' ).

    i_o_response->set_cdata(
      EXPORTING
        data = l_json
    ).

  ENDMETHOD.

ENDCLASS.

