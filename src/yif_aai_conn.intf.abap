INTERFACE yif_aai_conn
  PUBLIC.

  TYPES: BEGIN OF ty_http_header_s,
           name  TYPE string,
           value TYPE string,
         END OF ty_http_header_s.

  "Marks a Base64 encoded client secret in the table YAAI_OAUTH. Without it, the secret is plain text
  CONSTANTS mc_oauth_secret_prefix TYPE string VALUE 'base64:' ##NO_TEXT.

  DATA: mo_log     TYPE REF TO ycl_aai_log READ-ONLY,
        mo_api_key TYPE REF TO yif_aai_api_key READ-ONLY.

  DATA: mt_msg         TYPE bapiret2_t READ-ONLY,
        mt_http_header TYPE STANDARD TABLE OF ty_http_header_s READ-ONLY.

  DATA: m_api                   TYPE string READ-ONLY,
        m_base_url              TYPE string READ-ONLY,
        m_endpoint              TYPE string READ-ONLY,
        m_proxy_host            TYPE string READ-ONLY,
        m_proxy_service         TYPE string READ-ONLY,
        m_proxy_user            TYPE string READ-ONLY,
        m_proxy_passwd          TYPE string READ-ONLY,
        m_suppress_content_type TYPE abap_bool READ-ONLY,
        m_ssl_id                TYPE ssfapplssl READ-ONLY.

  "Response timeout in seconds. 0 = timeout of the SAP instance, -1 = no timeout
  DATA m_timeout TYPE i READ-ONLY.

  "HTTP status code of the last response
  DATA m_http_status TYPE i READ-ONLY.

  EVENTS on_request_send.
  EVENTS on_response_received.
  EVENTS on_connection_error
    EXPORTING
      VALUE(msgno) TYPE syst-msgno OPTIONAL
      VALUE(msgv1) TYPE syst-msgv1 OPTIONAL
      VALUE(msgv2) TYPE syst-msgv2 OPTIONAL
      VALUE(msgv3) TYPE syst-msgv3 OPTIONAL
      VALUE(msgv4) TYPE syst-msgv4 OPTIONAL.

  METHODS
    create_connection
      IMPORTING
                i_endpoint       TYPE string
                i_api_key        TYPE string OPTIONAL
                i_http_method    TYPE string DEFAULT if_http_request=>co_request_method_post
                i_body_json      TYPE string OPTIONAL
      RETURNING VALUE(r_created) TYPE abap_bool.

  METHODS
    set_base_url
      IMPORTING
        i_base_url TYPE string.

  METHODS
    set_api_key
      IMPORTING
        i_o_api_key TYPE REF TO yif_aai_api_key OPTIONAL
        i_api_key   TYPE string OPTIONAL.

  METHODS
    set_proxy
      IMPORTING
        i_proxy_host    TYPE string OPTIONAL
        i_proxy_service TYPE string OPTIONAL
        i_proxy_user    TYPE string OPTIONAL
        i_proxy_passwd  TYPE string OPTIONAL.

  METHODS
    set_ssl_id
      IMPORTING
        i_ssl_id TYPE ssfapplssl.

  METHODS
    set_timeout
      IMPORTING
        i_timeout TYPE i.

  METHODS
    suppress_content_type
      IMPORTING
        i_suppress_content_type TYPE abap_bool DEFAULT abap_true.

  METHODS
    set_body
      IMPORTING
        i_json   TYPE string OPTIONAL
        i_binary TYPE xstring OPTIONAL
          PREFERRED PARAMETER i_json.

  METHODS
    do_receive
      EXPORTING
        e_response TYPE string
        e_failed   TYPE abap_bool.

  METHODS
    get_response
      EXPORTING
        e_response TYPE string.

  METHODS
    get_error_text
      EXPORTING
        e_error_text TYPE string.

  METHODS add_http_header_param
    IMPORTING
      i_name  TYPE csequence
      i_value TYPE csequence.

  METHODS remove_http_header_param
    IMPORTING
      i_name TYPE csequence.

  METHODS get_http_client
    EXPORTING
      e_http_client TYPE REF TO if_http_client.

  METHODS fetch_oauth_token
      RETURNING
        VALUE(r_token) TYPE string.

ENDINTERFACE.
