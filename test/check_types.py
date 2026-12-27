from pathlib import Path
from subprocess import run
from tempfile import TemporaryDirectory

valid = """
open Moji
let start = Result.get_ok (offset_of_int Units 0)
let stop = Result.get_ok (offset_of_int Units 1)
let s = Result.get_ok (span ~start ~stop)
let _ = s.start, s.stop
let _ = measure Bytes, measure Scalars, measure Units
let _ = end_offset Units, end_offset Scalars, end_offset Bytes
let _ = convert ~src:Units ~dst:Scalars, convert ~src:Bytes ~dst:Units, convert ~src:Scalars ~dst:Bytes
let _ = Case.project_to_source ~mode:Case.Exact Bytes, Case.project_to_source ~mode:Case.Cover Scalars
let hit = Result.get_ok (Case.output_span ~start ~stop)
let project t = Case.project_to_source ~mode:Case.Cover Units (Case.lowercase_mapped t) ~output_span:hit
let _ = Result.map Case.slice_source (project (of_scalar Uchar.min))
let cursor t = Cursor.start (Graphemes Units) t, Cursor.at Units t start, Cursor.position (Cursor.start Bytes t)
"""
invalid = [
    'Cursor.at Bytes t start', '(Cursor.position (Cursor.start Units t) : (utf8 offset, error) result)',
    'measure Bytes "text"', 'advance 1 (length_of_int Units 0 |> Result.get_ok)',
    'advance start 1', '{start; stop}', '{s with start}',
    'span ~start ~stop:(Result.get_ok (offset_of_int Bytes 0))',
    'distance ~start ~stop:(Result.get_ok (offset_of_int Scalars 0))',
    'advance start stop', 'advance (measure Units t) stop',
    'advance start (measure Bytes t)', 'slice Bytes t s', 'Index.slice Scalars (Index.create t) s',
    'convert ~src:Bytes ~dst:Units t start',
    '(convert ~src:Units ~dst:Bytes t start : (utf16 offset, error) result)',
    'Index.convert ~src:Scalars ~dst:Bytes (Index.create t) stop',
    'truncate ~max_bytes:(measure Units t) t', 'truncate ~max_bytes:(end_offset Bytes t) t',
    'truncate ~max_units:(measure Bytes t) t',
    'truncate ~max_scalars:(Result.get_ok (grapheme_length 1)) t',
    'truncate ~max_graphemes:(Result.get_ok (column_length 1)) t',
    'truncate ~max_columns:(measure Scalars t) t',
    '(Case.project_to_source Units (Case.lowercase_mapped t) ~output_span:hit : (utf16 Case.source_span, error) result)',
    'Case.slice_source hit', 'slice Units t hit', 'slice Units t (Result.get_ok (project t))',
    'Case.project_to_source ~mode:Case.Cover Units (Case.lowercase_mapped t) ~output_span:s',
    'Case.project_to_source ~mode:Case.Cover Units (Case.lowercase_mapped t) ~output_span:(Result.get_ok (project t))',
    'Cursor.at (Graphemes Bytes) t start', 'Cursor.unit_at (Cursor.start Bytes t)',
    'Cursor.previous start', '(Cursor.position (Cursor.start (Graphemes Scalars) t) : (utf8 offset, error) result)',
    '(Cursor.next (Cursor.start Scalars t) : (grapheme, scalar) Cursor.cursor option)',
    '(Cursor.previous (Cursor.start (Graphemes Units) t) : (grapheme, utf8) Cursor.cursor option)',
    'Grapheme.iter Units (fun (x : scalar span) -> ignore x) t',
    'Index.text (Case.lowercase_mapped t)', 'Case.source (Index.create t)',
    'Cursor.unit_at (Utf8.Decoder.create ())', 'Utf8.Decoder.finish (Cursor.start Units t)',
    '(t : Index.index)', '(t : Case.mapped)', '(t : (utf16, utf16) Cursor.cursor)', '(t : Utf8.Decoder.state)',
]
adapters = ['of_string', 'of_string_lossy', 'to_string']
js = [name.replace('string', 'js_string') for name in adapters]
invalid += adapters + js
invalid += [name + ' "x"' for name in
            ('Utf8.decode', 'Utf8.decode_lossy', 'Utf16.of_units', 'Utf16.of_units_lossy')]
invalid += [f'(Case.project_to_source ~mode:Case.{mode} Units (Case.lowercase_mapped t) ~output_span:hit : (utf8 Case.source_span, error) result)'
            for mode in ('Cover', 'Exact')]
invalid += [f'Case.project_to_source ~mode:Case.{mode} Units (Case.lowercase_mapped t) '
            f'~output_span:(Result.get_ok (Case.output_span ~start:(end_offset {metric} t) ~stop:(end_offset {metric} t)))'
            for mode in ('Cover', 'Exact') for metric in ('Bytes', 'Scalars')]


def check(target, compiler, forbidden):
    with TemporaryDirectory() as root:
        source = Path(root, 'moji.mli')
        source.write_bytes(Path('_build/default', target, 'moji.mli').read_bytes())
        run([compiler, '-c', source.name], cwd=root, check=True)
        client = Path(root, 'client.ml')
        client.write_text(valid)
        run([compiler, '-I', '.', '-i', client.name], cwd=root, capture_output=True, check=True)
        for expr in invalid + forbidden:
            client.write_text(valid + f'let reject (t : t) = {expr}\n')
            result = run([compiler, '-I', '.', '-i', client.name], cwd=root, capture_output=True, text=True)
            if result.returncode != 2 or 'Syntax error' in result.stderr or 'Error' not in result.stderr:
                raise RuntimeError((target, expr, result.stderr))
        print(target, 'static contract passed')


run(['dune', 'build', 'native/moji.mli', 'melange/moji.mli'], check=True)
check('native', 'ocamlc', ['Utf16.' + n for n in js])
check('melange', 'melc', ['Utf8.' + n for n in adapters])
