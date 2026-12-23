// Where javac finds what names refer to: java JavaReferences.java project regex out
import com.sun.source.tree.*; import com.sun.source.util.*; import javax.lang.model.element.*; import javax.lang.model.type.*; import javax.tools.*; import java.nio.file.*; import java.util.*; import java.util.stream.*; import java.io.*;
public class JavaReferences {
  static Trees trees; static Set<Element> ours = new HashSet<>();
  static String name(Element e) {
    if (e == null) return "nothing";
    ElementKind k = e.getKind();
    if (e.asType().getKind() == TypeKind.ERROR) return "nothing";
    if (k == ElementKind.PACKAGE || k == ElementKind.MODULE) return "nothing";
    Element t = e; while (t.getEnclosingElement() != null && t.getEnclosingElement().getKind() != ElementKind.PACKAGE) { t = t.getEnclosingElement(); }
    if (!ours.contains(t)) return "external";
    StringBuilder b = new StringBuilder(); Element x = e;
    while (x.getKind() != ElementKind.PACKAGE) {
      if (x.getKind() == ElementKind.TYPE_PARAMETER || x.getSimpleName().length() == 0) return "local";
      if (x != e && !(x instanceof TypeElement)) return "local";
      String n = x.getKind() == ElementKind.CONSTRUCTOR ? x.getEnclosingElement().getSimpleName().toString() : x.getSimpleName().toString();
      if (x instanceof VariableElement && !x.getKind().isField()) return "local";
      b.insert(0, "." + n); x = x.getEnclosingElement();
    }
    String p = ((PackageElement) x).getQualifiedName().toString();
    return p.isEmpty() ? b.toString() : p + b;
  }
  public static void main(String[] a) throws Exception {
    Path root = Paths.get(a[0]).toRealPath(); String rx = a[1]; String out = a[2];
    List<Path> files; try (Stream<Path> s = Files.walk(root)) { files = s.filter(p -> p.toString().endsWith(".java") && root.relativize(p).toString().matches(rx) && !p.endsWith("module-info.java") && !p.endsWith("package-info.java")).sorted().collect(Collectors.toList()); }
    Files.write(Paths.get(out + ".files"), files.stream().map(p -> root.relativize(p).toString()).collect(Collectors.toList()));
    JavaCompiler c = ToolProvider.getSystemJavaCompiler(); StandardJavaFileManager fm = c.getStandardFileManager(null, null, null);
    DiagnosticCollector<JavaFileObject> d = new DiagnosticCollector<>();
    JavacTask task = (JavacTask) c.getTask(null, fm, d, List.of("-proc:none", "-XDshould-stop.ifError=FLOW", "-Xmaxerrs", "10000"), null, fm.getJavaFileObjectsFromPaths(files));
    trees = Trees.instance(task); List<CompilationUnitTree> us = new ArrayList<>(); for (CompilationUnitTree u : task.parse()) us.add(u);
    task.analyze(); for (CompilationUnitTree u : us) for (Tree t : u.getTypeDecls()) { Element e = trees.getElement(TreePath.getPath(u, t)); if (e != null) ours.add(e); }
    long errs = d.getDiagnostics().stream().filter(x -> x.getKind() == Diagnostic.Kind.ERROR).count();
    int[] n = {0};
    try (PrintWriter w = new PrintWriter(Files.newBufferedWriter(Paths.get(out)))) {
      for (CompilationUnitTree u : us) { SourcePositions sp = trees.getSourcePositions(); LineMap lm = u.getLineMap(); String rel = root.relativize(Paths.get(u.getSourceFile().toUri())).toString(); String text = u.getSourceFile().getCharContent(true).toString();
        new TreePathScanner<Void, Void>() {
          void put(long pos, String nm, String kind, Element e) { if (pos < 0) return; if (!text.startsWith(nm, (int) pos)) return; long l = lm.getLineNumber(pos); long col = pos - lm.getStartPosition(l); w.println(rel + "\t" + l + "\t" + col + "\t" + nm + "\t" + kind + "\t" + name(e)); n[0]++; }
          @Override public Void visitImport(ImportTree t, Void v) { return null; }
          @Override public Void visitPackage(PackageTree t, Void v) { return null; }
          @Override public Void visitIdentifier(IdentifierTree t, Void v) { String nm = t.getName().toString(); if (!nm.equals("this") && !nm.equals("super")) put(sp.getStartPosition(u, t), nm, "name", trees.getElement(getCurrentPath())); return super.visitIdentifier(t, v); }
          @Override public Void visitMemberSelect(MemberSelectTree t, Void v) { String nm = t.getIdentifier().toString(); if (!nm.equals("this") && !nm.equals("class") && !nm.equals("super")) put(sp.getEndPosition(u, t) - nm.length(), nm, "member", trees.getElement(getCurrentPath())); return super.visitMemberSelect(t, v); }
          @Override public Void visitMemberReference(MemberReferenceTree t, Void v) { String nm = t.getName().toString(); if (!nm.equals("<init>")) put(sp.getEndPosition(u, t) - nm.length(), nm, "member", trees.getElement(getCurrentPath())); return super.visitMemberReference(t, v); }
        }.scan(u, null); } }
    System.out.println(files.size() + " files " + n[0] + " identifiers, errors " + errs + " " + d.getDiagnostics().stream().filter(x -> x.getKind() == Diagnostic.Kind.ERROR).limit(3).map(x -> x.getMessage(null).replace("\n", " ")).collect(Collectors.toList()));
  }
}
