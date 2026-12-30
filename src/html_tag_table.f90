! Written by tools/tables.py. Do not edit.
module html_tag_table
  implicit none
  private

  integer, parameter, public :: tag_length = 14, tag_count = 147
  integer, parameter, public :: tag_a = 1, tag_abbr = 2, tag_address = 3, tag_annotation_xml = 4, tag_applet = 5
  integer, parameter, public :: tag_area = 6, tag_article = 7, tag_aside = 8, tag_audio = 9, tag_b = 10
  integer, parameter, public :: tag_base = 11, tag_basefont = 12, tag_bdi = 13, tag_bdo = 14, tag_bgsound = 15
  integer, parameter, public :: tag_big = 16, tag_blockquote = 17, tag_body = 18, tag_br = 19, tag_button = 20
  integer, parameter, public :: tag_canvas = 21, tag_caption = 22, tag_center = 23, tag_cite = 24, tag_code = 25
  integer, parameter, public :: tag_col = 26, tag_colgroup = 27, tag_data = 28, tag_datalist = 29, tag_dd = 30
  integer, parameter, public :: tag_del = 31, tag_desc = 32, tag_details = 33, tag_dfn = 34, tag_dialog = 35
  integer, parameter, public :: tag_dir = 36, tag_div = 37, tag_dl = 38, tag_dt = 39, tag_em = 40
  integer, parameter, public :: tag_embed = 41, tag_fieldset = 42, tag_figcaption = 43, tag_figure = 44, tag_font = 45
  integer, parameter, public :: tag_footer = 46, tag_foreignobject = 47, tag_form = 48, tag_frame = 49, tag_frameset = 50
  integer, parameter, public :: tag_h1 = 51, tag_h2 = 52, tag_h3 = 53, tag_h4 = 54, tag_h5 = 55
  integer, parameter, public :: tag_h6 = 56, tag_head = 57, tag_header = 58, tag_hgroup = 59, tag_hr = 60
  integer, parameter, public :: tag_html = 61, tag_i = 62, tag_iframe = 63, tag_image = 64, tag_img = 65
  integer, parameter, public :: tag_input = 66, tag_ins = 67, tag_kbd = 68, tag_keygen = 69, tag_label = 70
  integer, parameter, public :: tag_legend = 71, tag_li = 72, tag_link = 73, tag_listing = 74, tag_main = 75
  integer, parameter, public :: tag_malignmark = 76, tag_map = 77, tag_mark = 78, tag_marquee = 79, tag_math = 80
  integer, parameter, public :: tag_menu = 81, tag_meta = 82, tag_meter = 83, tag_mglyph = 84, tag_mi = 85
  integer, parameter, public :: tag_mn = 86, tag_mo = 87, tag_ms = 88, tag_mtext = 89, tag_nav = 90
  integer, parameter, public :: tag_nobr = 91, tag_noembed = 92, tag_noframes = 93, tag_noscript = 94, tag_object = 95
  integer, parameter, public :: tag_ol = 96, tag_optgroup = 97, tag_option = 98, tag_output = 99, tag_p = 100
  integer, parameter, public :: tag_param = 101, tag_picture = 102, tag_plaintext = 103, tag_pre = 104, tag_progress = 105
  integer, parameter, public :: tag_q = 106, tag_rb = 107, tag_rp = 108, tag_rt = 109, tag_rtc = 110
  integer, parameter, public :: tag_ruby = 111, tag_s = 112, tag_samp = 113, tag_script = 114, tag_search = 115
  integer, parameter, public :: tag_section = 116, tag_select = 117, tag_slot = 118, tag_small = 119, tag_source = 120
  integer, parameter, public :: tag_span = 121, tag_strike = 122, tag_strong = 123, tag_style = 124, tag_sub = 125
  integer, parameter, public :: tag_summary = 126, tag_sup = 127, tag_svg = 128, tag_table = 129, tag_tbody = 130
  integer, parameter, public :: tag_td = 131, tag_template = 132, tag_textarea = 133, tag_tfoot = 134, tag_th = 135
  integer, parameter, public :: tag_thead = 136, tag_time = 137, tag_title = 138, tag_tr = 139, tag_track = 140
  integer, parameter, public :: tag_tt = 141, tag_u = 142, tag_ul = 143, tag_var = 144, tag_video = 145
  integer, parameter, public :: tag_wbr = 146, tag_xmp = 147, is_special = 0, is_scope = 1, is_implied = 2
  integer, parameter, public :: is_thorough = 3, is_formatting = 4, is_block = 5, is_breakout = 6
  character(len=14), parameter, public :: tag_names(147) = [ &
    'a             ', 'abbr          ', 'address       ', 'annotation-xml', 'applet        ', 'area          ',  &
    'article       ', 'aside         ', 'audio         ', 'b             ', 'base          ', 'basefont      ',  &
    'bdi           ', 'bdo           ', 'bgsound       ', 'big           ', 'blockquote    ', 'body          ',  &
    'br            ', 'button        ', 'canvas        ', 'caption       ', 'center        ', 'cite          ',  &
    'code          ', 'col           ', 'colgroup      ', 'data          ', 'datalist      ', 'dd            ',  &
    'del           ', 'desc          ', 'details       ', 'dfn           ', 'dialog        ', 'dir           ',  &
    'div           ', 'dl            ', 'dt            ', 'em            ', 'embed         ', 'fieldset      ',  &
    'figcaption    ', 'figure        ', 'font          ', 'footer        ', 'foreignobject ', 'form          ',  &
    'frame         ', 'frameset      ', 'h1            ', 'h2            ', 'h3            ', 'h4            ',  &
    'h5            ', 'h6            ', 'head          ', 'header        ', 'hgroup        ', 'hr            ',  &
    'html          ', 'i             ', 'iframe        ', 'image         ', 'img           ', 'input         ',  &
    'ins           ', 'kbd           ', 'keygen        ', 'label         ', 'legend        ', 'li            ',  &
    'link          ', 'listing       ', 'main          ', 'malignmark    ', 'map           ', 'mark          ',  &
    'marquee       ', 'math          ', 'menu          ', 'meta          ', 'meter         ', 'mglyph        ',  &
    'mi            ', 'mn            ', 'mo            ', 'ms            ', 'mtext         ', 'nav           ',  &
    'nobr          ', 'noembed       ', 'noframes      ', 'noscript      ', 'object        ', 'ol            ',  &
    'optgroup      ', 'option        ', 'output        ', 'p             ', 'param         ', 'picture       ',  &
    'plaintext     ', 'pre           ', 'progress      ', 'q             ', 'rb            ', 'rp            ',  &
    'rt            ', 'rtc           ', 'ruby          ', 's             ', 'samp          ', 'script        ',  &
    'search        ', 'section       ', 'select        ', 'slot          ', 'small         ', 'source        ',  &
    'span          ', 'strike        ', 'strong        ', 'style         ', 'sub           ', 'summary       ',  &
    'sup           ', 'svg           ', 'table         ', 'tbody         ', 'td            ', 'template      ',  &
    'textarea      ', 'tfoot         ', 'th            ', 'thead         ', 'time          ', 'title         ',  &
    'tr            ', 'track         ', 'tt            ', 'u             ', 'ul            ', 'var           ',  &
    'video         ', 'wbr           ', 'xmp           ']
  ! bit is_special and so on of each tag
  integer, parameter, public :: tag_marks(147) = [ &
    16, 0, 33, 0, 3, 1, 33, 33, 0, 80, 1, 1, 0, 0, 1, 80, 97, 65, 65, 1, 0, 11, 97, 0, 80, 1, 9, 0, 0, 69, 0, 0, 33, 0, 32, 33, &
    97, 97, 69, 80, 65, 33, 33, 33, 16, 33, 0, 1, 1, 1, 65, 65, 65, 65, 65, 65, 65, 33, 33, 65, 3, 80, 1, 0, 65, 1, 0, 0, 1, 0, &
    0, 69, 1, 65, 33, 0, 0, 0, 3, 0, 97, 65, 0, 0, 0, 0, 0, 0, 0, 33, 80, 1, 1, 1, 3, 97, 4, 4, 0, 101, 1, 0, 1, 65, 0, 0, 4, &
    4, 4, 4, 64, 80, 0, 1, 33, 33, 3, 0, 80, 1, 64, 80, 80, 1, 64, 33, 64, 0, 67, 9, 11, 3, 1, 9, 11, 9, 0, 1, 9, 1, 80, 80, &
    97, 64, 0, 1, 1]
end module html_tag_table
