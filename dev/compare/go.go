// Where go/types finds what names refer to: go run go.go project regex out
package main
import ("bufio";"fmt";"go/ast";"go/build";"go/importer";"go/parser";"go/token";"go/types";"os";"path/filepath";"regexp";"sort";"strings";"unicode/utf16")
type pkg struct{ files []*ast.File; names []string; info *types.Info; p *types.Package; done bool }
var ( fset = token.NewFileSet(); root, mod string; pkgs = map[string]*pkg{}; std = importer.ForCompiler(token.NewFileSet(), "source", nil); owner = map[types.Object]string{}; errs int; fake = map[string]*types.Package{} )
type imp struct{}
func (imp) Import(path string) (*types.Package, error) {
  if path == "unsafe" { return types.Unsafe, nil }
  if p, ok := pkgs[path]; ok { check(path, p); if p.p != nil { return p.p, nil } }
  if !strings.Contains(strings.Split(path, "/")[0], ".") { if p, err := std.Import(path); err == nil { return p, nil } }
  if f, ok := fake[path]; ok { return f, nil }
  n := filepath.Base(path); if m, _ := regexp.MatchString(`^v\d+$`, n); m { n = filepath.Base(filepath.Dir(path)) }; n = strings.TrimPrefix(n, "go-"); n = strings.Split(n, ".")[0]
  f := types.NewPackage(path, n); f.MarkComplete(); fake[path] = f; return f, nil }
func check(path string, p *pkg) { if p.done { return }; p.done = true
  p.info = &types.Info{Defs: map[*ast.Ident]types.Object{}, Uses: map[*ast.Ident]types.Object{}, Selections: map[*ast.SelectorExpr]*types.Selection{}}
  c := types.Config{Importer: imp{}, Error: func(error) { errs++ }, FakeImportC: true}
  p.p, _ = c.Check(path, fset, p.files, p.info)
  for _, f := range p.files { for _, d := range f.Decls { g, ok := d.(*ast.GenDecl); if !ok { continue }; for _, s := range g.Specs { switch t := s.(type) {
    case *ast.TypeSpec: own(p, path+"."+t.Name.Name, t.Type)
    case *ast.ValueSpec: if len(t.Names) == 1 { if t.Type != nil { own(p, path+"."+t.Names[0].Name, t.Type) } } } } } } }
func own(p *pkg, prefix string, e ast.Expr) {
  var fl *ast.FieldList
  switch t := e.(type) { case *ast.StructType: fl = t.Fields; case *ast.InterfaceType: fl = t.Methods; case *ast.StarExpr: own(p, prefix, t.X); case *ast.ArrayType: own(p, prefix+"[]", t.Elt); case *ast.MapType: own(p, prefix+"[]", t.Value) }
  if fl == nil { return }
  for _, f := range fl.List { ns := f.Names; if len(ns) == 0 { x := f.Type; for { if s, ok := x.(*ast.StarExpr); ok { x = s.X } else if s, ok := x.(*ast.SelectorExpr); ok { x = s.Sel } else if s, ok := x.(*ast.IndexExpr); ok { x = s.X } else { break } }; if id, ok := x.(*ast.Ident); ok { ns = []*ast.Ident{id} } }
    for _, n := range ns { if o := p.info.Defs[n]; o != nil { owner[o] = prefix + "." + n.Name }; own(p, prefix+"."+n.Name, f.Type) } } }
func name(o types.Object) string {
  if o == nil { return "nothing" }
  switch t := o.(type) { case *types.Var: o = t.Origin(); case *types.Func: o = t.Origin(); case *types.PkgName: if _, ok := pkgs[t.Imported().Path()]; ok { return t.Imported().Path() }; return "external" }
  if o.Pkg() == nil { return "external" }
  path := o.Pkg().Path(); if _, ok := pkgs[path]; !ok { return "external" }
  if n, ok := owner[o]; ok { return n }
  if f, ok := o.(*types.Func); ok { if r := f.Type().(*types.Signature).Recv(); r != nil { t := r.Type(); if q, ok := t.(*types.Pointer); ok { t = q.Elem() }; if n, ok := t.(*types.Named); ok && n.Obj().Parent() == o.Pkg().Scope() { return path + "." + n.Obj().Name() + "." + f.Name() }; return "local" } }
  if v, ok := o.(*types.Var); ok && v.IsField() { return "local" }
  if o.Parent() == o.Pkg().Scope() { return path + "." + o.Name() }
  return "local" }
func main() {
  root, _ = filepath.EvalSymlinks(os.Args[1]); re := regexp.MustCompile("^(?:" + os.Args[2] + ")$")
  b, _ := os.ReadFile(root + "/go.mod"); mod = regexp.MustCompile(`(?m)^module\s+(\S+)`).FindStringSubmatch(string(b))[1]
  var files []string
  filepath.Walk(root, func(p string, i os.FileInfo, err error) error { r, _ := filepath.Rel(root, p); if i.IsDir() { if i.Name() == "testdata" || i.Name() == "vendor" || strings.HasPrefix(i.Name(), ".") { return filepath.SkipDir }; if _, err := os.Stat(p + "/go.mod"); err == nil && r != "." { return filepath.SkipDir }; return nil }
    if !strings.HasSuffix(p, ".go") || strings.HasSuffix(p, "_test.go") || !re.MatchString(r) { return nil }
    if ok, _ := build.Default.MatchFile(filepath.Dir(p), filepath.Base(p)); !ok { return nil }
    f, err := parser.ParseFile(fset, p, nil, parser.SkipObjectResolution); if err != nil { return nil }
    d := filepath.ToSlash(filepath.Dir(r)); path := mod; if d != "." { path += "/" + d }
    q := pkgs[path]; if q == nil { q = &pkg{}; pkgs[path] = q }
    if len(q.files) > 0 && q.files[0].Name.Name != f.Name.Name { return nil }
    q.files = append(q.files, f); q.names = append(q.names, r); files = append(files, r); return nil })
  os.WriteFile(os.Args[3]+".files", []byte(strings.Join(files, "\n")), 0644)
  out, _ := os.Create(os.Args[3]); w := bufio.NewWriter(out); n := 0
  var ps []string; for k := range pkgs { ps = append(ps, k) }; sort.Strings(ps); for _, k := range ps { check(k, pkgs[k]) }
  for _, k := range ps { p := pkgs[k]; for i, f := range p.files { src, _ := os.ReadFile(root + "/" + p.names[i]); 
    member := map[*ast.Ident]bool{}; skip := map[*ast.Ident]bool{}
    ast.Inspect(f, func(x ast.Node) bool { switch t := x.(type) { case *ast.SelectorExpr: member[t.Sel] = true; if id, ok := t.X.(*ast.Ident); ok { if _, ok := p.info.Uses[id].(*types.PkgName); ok { delete(member, t.Sel) } }; case *ast.KeyValueExpr: if id, ok := t.Key.(*ast.Ident); ok { if v, ok := p.info.Uses[id].(*types.Var); ok && v.IsField() { member[id] = true } } }; return true })
    ast.Inspect(f, func(x ast.Node) bool { id, ok := x.(*ast.Ident); if !ok || skip[id] { return true }; o, used := p.info.Uses[id]; if !used { if !member[id] { return true } }; if id.Name == "_" { return true }
      if o != nil { if _, ok := o.(*types.PkgName); ok { return true } }
      pos := fset.Position(id.Pos()); ls := pos.Offset - (pos.Column - 1); col := len(utf16.Encode([]rune(string(src[ls:pos.Offset])))); kind := "name"; if member[id] { kind = "member" }
      fmt.Fprintf(w, "%s\t%d\t%d\t%s\t%s\t%s\n", p.names[i], pos.Line, col, id.Name, kind, name(o)); n++; return true }) } }
  w.Flush(); fmt.Println(len(files), "files", n, "identifiers", errs, "errors", mod) }
