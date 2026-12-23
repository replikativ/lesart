// Where the TypeScript compiler finds what names refer to: node typescript.js project regex out [paths of tsconfig]
// TYPESCRIPT is the directory of the npm package, or it is found as usual.
const ts=require(process.env.TYPESCRIPT||'typescript'),fs=require('fs'),path=require('path');
const [,,root0,rx,out,pj]=process.argv,root=fs.realpathSync(root0),re=new RegExp(rx);
const files=[];(function walk(d){for(const e of fs.readdirSync(d,{withFileTypes:true})){if(e.name=='node_modules'||e.name=='.git'||e.name=='dist')continue;const p=d+'/'+e.name;if(e.isDirectory())walk(p);else if(/\.[cm]?[jt]sx?$/.test(p)&&re.test(p.slice(root.length+1))&&!/(__tests__|\.test\.|\.spec\.|\/tests?\/|__mocks__|\.min\.js)/.test(p))files.push(p)}})(root);
fs.writeFileSync(out+'.files',files.map(f=>f.slice(root.length+1)).join('\n'));
const mod=p=>{let n=p.replace(/(\.d)?\.[cm]?[jt]sx?$/,'');return n=='index'?n:n.replace(/\/index$/,'')};
const prog=ts.createProgram(files,{allowJs:true,checkJs:false,strict:true,target:99,module:99,moduleResolution:100,jsx:4,noEmit:true,skipLibCheck:true,experimentalDecorators:true,baseUrl:root,paths:JSON.parse(pj||'{}'),allowImportingTsExtensions:true,types:[]});
const ck=prog.getTypeChecker(),S=ts.SyntaxKind;
function nm(n){if(!n)return null;if(ts.isIdentifier(n)||ts.isPrivateIdentifier(n)||ts.isStringLiteral(n)||ts.isNumericLiteral(n))return n.text;return null}
function declName(d){ // name | 'local' | 'external'
  const f=d.getSourceFile();if(!f.fileName.startsWith(root+'/')||f.fileName.includes('node_modules'))return 'external';
  const parts=[];let n=d;
  if(ts.isSourceFile(n))return mod(f.fileName.slice(root.length+1));
  if(ts.isExportAssignment(n))return mod(f.fileName.slice(root.length+1))+'.default';
  if(ts.isParameter(n)&&!(ts.isParameterPropertyDeclaration(n,n.parent)))return 'local';
  if(ts.isTypeParameterDeclaration(n))return 'local';
  while(!ts.isSourceFile(n)){
    if(ts.isParameter(n)&&ts.isParameterPropertyDeclaration(n,n.parent)){parts.unshift(nm(n.name));n=n.parent.parent;continue}
    if(ts.isVariableDeclaration(n)||ts.isClassLike(n)||ts.isInterfaceDeclaration(n)||ts.isTypeAliasDeclaration(n)||ts.isEnumDeclaration(n)||ts.isModuleDeclaration(n)||ts.isFunctionDeclaration(n)||ts.isMethodDeclaration(n)||ts.isMethodSignature(n)||ts.isPropertyDeclaration(n)||ts.isPropertySignature(n)||ts.isPropertyAssignment(n)||ts.isShorthandPropertyAssignment(n)||ts.isEnumMember(n)||ts.isGetAccessor(n)||ts.isSetAccessor(n)||ts.isBindingElement(n)){
      if(ts.isBindingElement(n)&&n!==d){n=n.parent;continue}
      if(!(ts.isModuleDeclaration(n)&&(ts.isStringLiteral(n.name)||n.name.text=='global'))){
        let x=nm(n.name);if(!x&&ts.isClassLike(n)&&n.modifiers&&n.modifiers.some(m=>m.kind==S.DefaultKeyword))x='default';
        if(!x&&ts.isFunctionDeclaration(n))x='default';
        if(!x&&(ts.isVariableDeclaration(n)&&n!==d)){n=n.parent;continue}
        if(!x)return 'local';parts.unshift(x);}
    } else if(ts.isParameter(n)||ts.isBlock(n)&&!ts.isModuleBlock(n)&&ts.isFunctionLike(n.parent)||ts.isFunctionExpression(n)||ts.isArrowFunction(n)||ts.isConstructorDeclaration(n))return 'local';
    if(n!==d&&(ts.isFunctionDeclaration(n)||ts.isMethodDeclaration(n)))return 'local';
    n=n.parent}
  return mod(f.fileName.slice(root.length+1))+'.'+parts.join('.')}
const w=[];let errs=0;
for(const p of files){const f=prog.getSourceFile(p);if(!f)continue;const rel=p.slice(root.length+1);
 (function visit(n){
  if(ts.isIdentifier(n)||ts.isPrivateIdentifier(n)){
    const pa=n.parent;let sym,kind='name';
    const isDecl=pa.name===n&&(ts.isDeclaration?ts.isDeclaration(pa):true);
    if(ts.isBindingElement(pa)&&((!pa.propertyName&&pa.name===n&&ts.isObjectBindingPattern(pa.parent)&&!pa.dotDotDotToken)||pa.propertyName===n)){kind='member';try{sym=ck.getTypeAtLocation(pa.parent).getProperty(n.text)}catch(e){}}
    else if(ts.isShorthandPropertyAssignment(pa))sym=ck.getShorthandAssignmentValueSymbol(pa);
    else if(ts.isImportSpecifier(pa)||ts.isImportClause(pa)||ts.isNamespaceImport(pa)||ts.isExportSpecifier(pa)||ts.isImportEqualsDeclaration(pa)){sym=null;return}
    else if(ts.isPropertyAccessExpression(pa)&&pa.name===n){kind='member';sym=ck.getSymbolAtLocation(n)}
    else if(ts.isQualifiedName(pa)&&pa.right===n){kind='member';sym=ck.getSymbolAtLocation(n)}
    else if(isDecl||ts.isPropertyAssignment(pa)&&pa.name===n||ts.isJsxAttribute(pa)||ts.isJsxClosingElement(pa)||(ts.isPropertyAccessExpression(pa)&&pa.parent&&ts.isJsxClosingElement(pa.parent))||ts.isLabeledStatement(pa)||ts.isBreakOrContinueStatement(pa)||ts.isMetaProperty(pa)||ts.isNamedTupleMember&&ts.isNamedTupleMember(pa)&&pa.name===n)return;
    else sym=ck.getSymbolAtLocation(n);
    let names;
    if(sym&&(sym.flags&ts.SymbolFlags.Alias)){const a=ck.getAliasedSymbol(sym);if(ck.isUnknownSymbol&&ck.isUnknownSymbol(a)||a.escapedName=='unknown')names=['external'];else sym=a}
    if(!names){if(!sym)names=['nothing'];else names=[...new Set((sym.declarations||[]).map(declName))];if(!names.length)names=['nothing']}
    const lc=f.getLineAndCharacterOfPosition(n.getStart(f));
    w.push([rel,lc.line+1,lc.character,n.text,kind,names.join(' ')].join('\t'))}
  else if((n.flags&ts.NodeFlags.JSDoc)==0||true)ts.forEachChild(n,visit)})(f)}
fs.writeFileSync(out,w.join('\n')+'\n');console.log(files.length,'files',w.length,'identifiers');
