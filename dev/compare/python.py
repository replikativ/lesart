"""Where Jedi finds what the names in a Python project refer to.

python.py project regex out: files that match, as `path line column name kind targets`."""
import ast, functools, multiprocessing, os, re, sys
import jedi


@functools.lru_cache(None)
def functions(path):
    return [(n.lineno, n.end_lineno) for n in ast.walk(ast.parse(open(path, encoding='utf8').read()))
            if isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda))]


def in_function(d):
    """Jedi says of some variables of functions that they are of the module."""
    return d.type == 'statement' and d.line and any(a <= d.line <= b for a, b in functions(str(d.module_path)))


def one(job):
    root, path = job
    rows = []
    try:
        source = open(root + '/' + path, encoding='utf8').read()
        lines, imported = source.split('\n'), set()
        for node in ast.walk(ast.parse(source)):
            if isinstance(node, (ast.Import, ast.ImportFrom)):
                imported.update(range(node.lineno, node.end_lineno + 1))
        script = jedi.Script(source, path=root + '/' + path, project=jedi.Project(
            root, sys_path=[root + '/src', root], smart_sys_path=False, load_unsafe_extensions=False))
        for n in script.get_names(all_scopes=True, definitions=True, references=True):
            if n.is_definition() or n.line in imported:
                continue
            try:
                found = script.goto(n.line, n.column, follow_imports=True)
            except Exception:
                continue
            before = lines[n.line - 1][:n.column]
            member, targets, local = before.rstrip().endswith('.'), set(), False
            for d in found:
                name = d.full_name
                try:
                    parent = d.parent()
                except Exception:
                    parent = None
                within = parent.type if parent else None
                if d.type == 'param' or (within == 'function' and not member) or name is None or '<comprehension>' in name:
                    local = True
                    continue
                if not (d.module_path and str(d.module_path).startswith(root + '/')):
                    targets.add('external')
                    continue
                if not member and in_function(d):
                    local = True
                    continue
                if d.type == 'instance':
                    name += '.' + n.name
                if d.type == 'statement' and within == 'function':  # self.x = … in a method
                    parts = name.split('.')
                    name = '.'.join(parts[:-2] + parts[-1:])
                name = re.sub(r'^src\.', '', name)
                targets.add(re.sub(r'\.__init__$', '', name) if d.type == 'module' else name)
            column = len(before.encode('utf-16-le')) // 2
            rows.append((path, n.line, column, n.name, 'member' if member else 'name',
                         ' '.join(sorted(targets)) or ('local' if local else 'nothing')))
    except Exception as e:
        print(path, e, file=sys.stderr)
    return rows


if __name__ == '__main__':
    root, pattern, out = os.path.realpath(sys.argv[1]), re.compile(sys.argv[2]), sys.argv[3]
    paths = sorted(p for d, _, fs in os.walk(root) for f in fs if f.endswith('.py')
                   for p in [os.path.relpath(os.path.join(d, f), root)] if pattern.fullmatch(p))
    open(out + '.files', 'w').write('\n'.join(paths))
    with multiprocessing.Pool() as pool, open(out, 'w') as f:
        for rows in pool.imap(one, [(root, p) for p in paths]):
            for row in rows:
                print(*row, sep='\t', file=f)
