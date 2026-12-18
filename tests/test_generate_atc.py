import re
import unittest
from generate_atc import ROOT, INPUTS, convert


class AtcBuild(unittest.TestCase):
    def test_copy_only_on_hit(self):
        out = convert('READ TABLE rows INTO DATA(item) INDEX sy-tabix + 1.')
        self.assertIn('ASSIGN rows[ sy-tabix + 1 ]', out)
        self.assertIn('IF sy-subrc = 0.\n  DATA(item) = <atc_row_1>.\nENDIF.', out)

    def test_alias_and_named_key(self):
        out = convert('READ TABLE rows WITH KEY by_name COMPONENTS\n name = x ASSIGNING <hit>.')
        self.assertEqual(out, 'ASSIGN rows[ KEY by_name COMPONENTS name = x ]\n  TO <hit>.\n')

    def test_state_lookup(self):
        for extra in ('', ' program = ms_stack-program', ' program = ms_stack-program instance = i_instance'):
            result = convert('READ TABLE mt_state WITH KEY by_name COMPONENTS name = full_name'
                             + extra + ' ASSIGNING <state>.')
            prefix = '' if extra else 'KEY by_name COMPONENTS '
            self.assertIn('mt_state[ ' + prefix + 'name = full_name' + extra + ' ]', result)

    def test_no_fields(self):
        out = convert('READ TABLE rows TRANSPORTING NO FIELDS WITH KEY id = x.')
        self.assertIn('ASSIGN rows[ id = x ]', out)
        self.assertNotIn('DATA(', out)

    def test_binary_search_requires_review(self):
        with self.assertRaises(ValueError):
            convert('READ TABLE rows INTO wa WITH KEY id = x BINARY SEARCH.')

    def test_replace(self):
        out = convert("REPLACE ALL OCCURRENCES OF '.' IN s WITH '  x'.")
        self.assertIn("with = '  x' occ = 0", out)
        out = convert("REPLACE FIRST OCCURRENCE OF REGEX 'x' IN s WITH 'z' IGNORING CASE.")
        self.assertIn("regex = 'x'", out)
        self.assertIn('case = abap_false', out)
        self.assertNotIn('occ = 0', out)

    def test_split(self):
        out = convert("SPLIT lv_called AT '->' INTO DATA(lv_recv) lv_called.")
        self.assertIn("source = lv_called sep = '->' pair = abap_true", out)
        self.assertIn("lv_called = atc_pair_1[ 2 ].", out)
        self.assertIn("sep = ` ` ).", convert("SPLIT text AT space INTO TABLE words."))
        self.assertEqual(convert('  split TYPE TABLE OF string.'), '  split TYPE TABLE OF string.\n')

    def test_offsets(self):
        for name, off in [('action', 9), ('lv_action', 9), ('lv_action', 7)]:
            out = convert(f"SPLIT {name}+{off} AT '_' INTO DATA(a) DATA(b).")
            self.assertIn(f'source = substring( val = {name} off = {off} )', out)

    def test_no_sql(self):
        from generate_atc import without_sql
        base = ROOT / 'src' / 'z_smart_debugger_standalone_atc.prog.abap'
        full = convert((ROOT / 'src' / 'z_smart_debugger_standalone.prog.abap').read_text())
        limited = without_sql(full)
        self.assertEqual(full.count('SELECT (lt_sel)'), 2)
        self.assertNotIn('SELECT (lt_sel)', limited)
        self.assertIn('SQL execution disabled', limited)
        self.assertEqual(limited, base.with_name('z_smart_debugger_standalone_atc_no_sql.prog.abap').read_text())

    def test_builds(self):
        for name in INPUTS:
            src = (ROOT / 'src' / (name + '.prog.abap')).read_text()
            out = convert(src)
            self.assertNotRegex(out, r'(?im)^ *(READ TABLE|REPLACE )')
            self.assertNotIn('CI_ACES_INDENT', out)
            self.assertNotRegex(out, r'(?im)^ *READ REPORT ')
            self.assertNotRegex(out, r'parts\( source = \w+\+\d+')
            self.assertEqual(out.count('lcl_atc_text=>source_lines('), src.count('READ REPORT '))
            self.assertEqual(out.count('CLASS lcl_atc_text DEFINITION'), 1)
            # cl_abap_char_utilities=>cr_lf is c LENGTH 2, not a string
            self.assertIn('source TYPE csequence sep TYPE csequence', out)
            self.assertEqual(len(re.findall(r'(?im)^ *SPLIT .+ AT ', src)), out.count('lcl_atc_text=>parts('))
            self.assertNotRegex(out, r'(?im)^ *SPLIT .+ AT ')
            self.assertEqual(len(re.findall(r'(?m)^ *DO\.$', out)), int('mcp' in name))
            self.assertEqual(len(re.findall(r'(?im)^ *(?:REPLACE |CONDENSE rv_include NO-GAPS)', src)),
                             out.count(' = replace( val = ') - src.count(' = replace( val = '))
            self.assertNotRegex(out, r'mt_state\[ KEY by_name [^\]]+ program =')
            self.assertEqual(out.count('ASSIGN mt_state[ name = full_name program = ms_stack-program'), 2)
            self.assertLess(out.index('SORT atc_versions'), out.index('LOOP AT mt_mark INTO DATA(ls_mark)'))
            if name == 'z_smart_debugger_standalone':
                self.assertIn('REPORT z_smd_scr.', out)
            from generate_atc import without_sql
            out = without_sql(out)
            self.assertNotIn('SMDFSQL_', out)
            self.assertNotIn('SELECT (lt_sel)', out)
            self.assertIn('SELECT</span>', out)
            self.assertEqual(out, (ROOT / 'src' / (name + '_atc.prog.abap')).read_text())
