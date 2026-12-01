*&---------------------------------------------------------------------*
*& Report Z_SMD_TEST_HIST_SEARCH
*&---------------------------------------------------------------------*
*& Test program for the Smart Debugger variables history search.
*& Debug it with Vars History ON, run to the end, then use Search.
*& Expected hits are described in the comments ("SEARCH:").
*&
*& The item table is called LT_ITEMS here, CT_ITEMS inside RECALC and
*& RT_ITEMS inside FILL_ITEMS, and the history keeps every change under
*& the name the variable has on its own stack level - hence the *ITEMS*
*& mask. A field mask must cover the whole path ([3]-ITEMS[1]-QTY), an
*& exact field name (NETWR) also matches a single path segment.
*&---------------------------------------------------------------------*
REPORT z_smd_test_hist_search.

TYPES: BEGIN OF ty_sub,
         pos TYPE i,
         qty TYPE i,
       END OF ty_sub,
       tt_sub TYPE STANDARD TABLE OF ty_sub WITH EMPTY KEY,

       BEGIN OF ty_item,
         posnr  TYPE n LENGTH 6,
         matnr  TYPE c LENGTH 18,
         qty    TYPE i,
         netwr  TYPE p LENGTH 13 DECIMALS 2,
         status TYPE c LENGTH 1,
         text   TYPE string,
         items  TYPE tt_sub,
       END OF ty_item,
       tt_item TYPE STANDARD TABLE OF ty_item WITH EMPTY KEY,

       BEGIN OF ty_head,
         vbeln  TYPE c LENGTH 10,
         status TYPE c LENGTH 1,
         total  TYPE p LENGTH 15 DECIMALS 2,
         count  TYPE i,
         msg    TYPE string,
       END OF ty_head.

CLASS lcl_calc DEFINITION.
  PUBLIC SECTION.
    METHODS fill_items IMPORTING i_count TYPE i
                       RETURNING VALUE(rt_items) TYPE tt_item.
    METHODS recalc CHANGING ct_items TYPE tt_item
                            cs_head  TYPE ty_head.
ENDCLASS.

CLASS lcl_calc IMPLEMENTATION.

  METHOD fill_items.
    DATA ls_item TYPE ty_item.
    DATA lv_i    TYPE i.
    DO i_count TIMES.
      lv_i = sy-index.
      CLEAR ls_item.
      ls_item-posnr  = lv_i * 10.
      ls_item-matnr  = |MAT-{ lv_i }|.
      ls_item-qty    = lv_i * 3.
      ls_item-netwr  = lv_i * '12.50'.
      ls_item-status = 'N'.
      ls_item-text   = |Item { lv_i }|.
      DO 2 TIMES.
        APPEND VALUE ty_sub( pos = sy-index qty = lv_i + sy-index ) TO ls_item-items.
      ENDDO.
      APPEND ls_item TO rt_items.
    ENDDO.
  ENDMETHOD.

  METHOD recalc.
    FIELD-SYMBOLS <item> TYPE ty_item.
    DATA lv_row TYPE i.
    CLEAR: cs_head-total, cs_head-count.
    LOOP AT ct_items ASSIGNING <item>.
      lv_row = sy-tabix.
      "SEARCH: *ITEMS* / NETWR / LT / 0 -> row 4 becomes negative here (50.00 - 100)
      IF lv_row = 4.
        <item>-netwr = <item>-netwr - 100.
      ENDIF.
      "SEARCH: *ITEMS* / [2]-QTY / GT / 1000
      IF lv_row = 2.
        <item>-qty = 1500.
      ENDIF.
      "SEARCH: *ITEMS* / *ITEMS*-QTY / CHG -> nested table changes
      "        (the path is [3]-ITEMS[1]-QTY, so the mask needs the leading *)
      IF lv_row = 3.
        LOOP AT <item>-items ASSIGNING FIELD-SYMBOL(<sub>).
          <sub>-qty = <sub>-qty * 10.
        ENDLOOP.
      ENDIF.
      IF <item>-netwr < 0.
        <item>-status = 'E'.
        <item>-text   = |ERROR: negative value in row { lv_row }|.
      ELSE.
        <item>-status = 'C'.
      ENDIF.
      cs_head-total = cs_head-total + <item>-netwr.
      cs_head-count = cs_head-count + 1.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

START-OF-SELECTION.

  DATA: lv_counter TYPE i,
        lv_total   TYPE p LENGTH 15 DECIMALS 2,
        lv_text    TYPE string,
        ls_head    TYPE ty_head,
        lt_items   TYPE tt_item,
        lt_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.

  DATA(lo_calc) = NEW lcl_calc( ).

  "1) simple variables in a loop
  "SEARCH: LV_COUNTER / (empty) / CHG       -> every step 1..5
  "SEARCH: LV_TOTAL   / (empty) / LT / 0    -> 4, 2, -6, -20, -40: negative
  "                                            from counter 3 on (3 hits)
  DO 5 TIMES.
    lv_counter = sy-index.
    lv_total   = lv_total + 10 - lv_counter * 6.
    lv_text    = |Pass { lv_counter }|.
  ENDDO.

  "2) table of numbers: rows appended one by one
  "SEARCH: LT_NUMBERS / [3] / CHG ; LT_NUMBERS / (empty) / GE / 40
  DO 6 TIMES.
    APPEND sy-index * 10 TO lt_numbers.
  ENDDO.

  "3) structure fields
  "SEARCH: LS_HEAD / STATUS / EQ / X ; LS_HEAD / COUNT / CHG
  ls_head-vbeln  = '0000004711'.
  ls_head-status = 'A'.
  DO 3 TIMES.
    ls_head-count = sy-index.
    ls_head-msg   = |Header update { sy-index }|.
  ENDDO.
  ls_head-status = 'X'.

  "4) table of structures with nested table, then recalculation
  lt_items = lo_calc->fill_items( 5 ).
  lo_calc->recalc( CHANGING ct_items = lt_items cs_head = ls_head ).

  "5) row-wise modification and deletion (index shift limitation)
  "SEARCH: *ITEMS* / STATUS / EQ / E ; * / (empty) / CP / *ERROR*
  LOOP AT lt_items ASSIGNING FIELD-SYMBOL(<ls_item>) WHERE status = 'C'.
    <ls_item>-netwr = <ls_item>-netwr * 2.
  ENDLOOP.
  DELETE lt_items INDEX 1.
  ls_head-count = lines( lt_items ).

  "SEARCH: LS_HEAD / TOTAL / GE / 80 -> the final 87.50
  "The running total is 12.50, 37.50, 75.00, 25.00, 87.50 - it never turns
  "negative, so LS_HEAD / TOTAL / LT / 0 is the example of an empty result.
  IF ls_head-total < 0.
    ls_head-status = 'E'.
  ENDIF.

  WRITE: / 'Total:', ls_head-total, 'Rows:', ls_head-count, 'Last:', lv_text.
