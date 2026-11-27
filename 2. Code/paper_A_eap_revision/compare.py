"""Traffic-light comparison against this task's frozen working manuscript.

Tables, figures and displayed equations are atomic: removed versions remain red,
while only current versions own live labels and numbering. No scientific fits.
"""
from pathlib import Path
import hashlib,json,os,re,subprocess

R=Path(__file__).resolve().parents[2];D=R/'4. Latex/paper_A_eap_2026-11-27';O=R/'3. Output/paper_A_eap_revision_2026_11_27';T=R/'tmp/paper_A_eap_revision';T.mkdir(exist_ok=True)
oldsource=(D/'baseline_snapshot.tex').read_text(encoding='utf8');newsource=(D/'paper_A_EAP_content.tex').read_text(encoding='utf8')
assets={};inventory={'old':[],'new':[]}
def arg(s,pos):
    assert s[pos]=='{';depth=1;k=pos+1
    while depth:
        escaped=(len(s[:k])-len(s[:k].rstrip('\\')))%2==1
        if not escaped:
            if s[k]=='{':depth+=1
            elif s[k]=='}':depth-=1
        k+=1
    return s[pos+1:k-1],k
def atom(a,side):
    comparable={k:v for k,v in a.items() if k not in ('number',)}
    key='EAPASSET'+hashlib.sha256(json.dumps(comparable,sort_keys=True).encode()).hexdigest()[:18].upper()+'END'
    assets.setdefault(key,{'asset':a,'sides':set()})['sides'].add(side)
    inventory[side].append({'token':key,**a})
    return '\n\n'+key+'\n\n'

# Preserve word-for-word paragraphs relocated with the variance derivation.
prefixes=('Finally, we bring together the information examined throughout the paper to assess','where $f(x_i)$ contains','The main specification estimates a separate variance','The total contains three parts.','Student attributes, professional characteristics, beliefs and harshness share information')
oldparas=oldsource.split('\n\n');newparas=set(newsource.split('\n\n'))
moved=[p for p in oldparas if p.startswith(prefixes) and p in newparas and not re.search(r'\\begin\{equation\}|\\\[',p)]
def prepare(source,side):
    source=re.sub(r'\\input\{preamble_(?:content|eap)\}','',source)
    for p in moved:source=source.replace(p,atom({'kind':'paragraph','body':p},side),1)
    source=source.replace(r'{\scriptsize\inputtab',r'\inputtab').replace('{tab:alternatives}}','{tab:alternatives}')
    source=re.sub(r'\\color\{(?:reused|revised|added|black)\}','',source)
    source=re.sub(r'\\begin\{figure\}.*?\\end\{figure\}',lambda m:atom({'kind':'inline','name':'timeline','body':m[0]},side),source,flags=re.S)
    ntable=0;nfigure=1
    while (m:=re.search(r'\\(inputtab|plot)\{',source)):
        values=[];end=m.end()-1
        for _ in range(4):v,end=arg(source,end);values.append(v)
        _,name,caption,label=values
        if m[1]=='inputtab':
            ntable+=1;root=R/'4. Latex/paper_A' if side=='old' else D
            body=(root/'tables'/f'{name}.tex').read_text(encoding='utf8')
            body=re.sub(r'\\color\{(?:reused|revised|added)\}','',body)
            a={'kind':'table','name':name,'label':label,'caption':caption,'body':body,'number':ntable}
        else:
            nfigure+=1
            a={'kind':'figure','name':name,'label':label,'caption':caption,'path':'../../3. Output/paper_A/figures/'+name+'.png','number':nfigure}
        source=source[:m.start()]+atom(a,side)+source[end:]
    count=0
    def math_atom(m):
        nonlocal count
        text=m[0];labels=re.findall(r'\\label\{([^}]+)\}',text)
        if text.startswith(r'\begin{equation}'):count+=1
        return atom({'kind':'equation','body':text,'label':labels[0] if labels else None,'number':count if labels else None},side)
    source=re.sub(r'\\begin\{equation\}.*?\\end\{equation\}|\\\[.*?\\\]',math_atom,source,flags=re.S)
    refs=(D/('references_baseline.tex' if side=='old' else 'references_eap.tex')).read_text(encoding='utf8')
    source=re.sub(r'\\input\{references_(?:A|eap)\}',lambda _:refs,source)
    return source

old=prepare(oldsource,'old');new=prepare(newsource,'new')
pre=(D/'preamble_eap.tex').read_text(encoding='utf8')
for name,source in [('old',old),('new',new)]:(T/f'{name}.tex').write_text(pre+'\n'+source,encoding='utf8')
perl='C:/Program Files/Git/usr/bin/perl.exe';diff=str(Path.home()/'AppData/Local/Programs/MiKTeX/scripts/latexdiff/latexdiff-so')
p=subprocess.run([perl,diff,'--encoding=utf8','--type=UNDERLINE','--math-markup=whole','--graphics-markup=none',str(T/'old.tex'),str(T/'new.tex')],cwd=D,stdout=subprocess.PIPE,stderr=subprocess.PIPE,check=True)
(O/'latexdiff_log.txt').write_text(p.stderr.decode('utf8',errors='replace'),encoding='utf8')
result=p.stdout.decode('utf8').replace('\r\n','\n')
(T/'raw_diff.tex').write_text(result,encoding='utf8')
# Adjacent deletion/replacement is orange. Standalone inserted passages are green.
result=re.sub(r'(\\DIFdelend\s*)\\DIFaddbegin',lambda m:m[1]+r'\DIFeditbegin',result)
old_by_label={a.get('label'):a for a in inventory['old'] if a.get('label')}
old_numbers={a.get('label'):str(a.get('number')) for a in inventory['old'] if a.get('label') and a.get('number') is not None}
render_log=[]
def render(key,deleted=False):
    item=assets[key];a=item['asset'];kind=a['kind']
    if deleted:color='reviewred'
    elif 'old' in item['sides']:color='black'
    elif a.get('label') in old_by_label:color='revieworange'
    else:color='reviewgreen'
    render_log.append({'token':key,'kind':kind,'label':a.get('label'),'deleted':deleted,'color':color})
    if kind=='paragraph':
        body=a['body']
        if deleted:
            body=re.sub(r'\$[^$]+\$',lambda m:r'\mbox{'+m[0]+'}',body)
            body=re.sub(r'\\(?:citep|citet|citeyearpar)\{[^}]+\}',lambda m:r'\mbox{'+m[0]+'}',body)
            return '\n\n'+r'\DIFdel{'+body+'}\n\n'
        return '\n\n'+body+'\n\n'
    if kind=='equation':
        body=a['body']
        if deleted:
            body=re.sub(r'\\label\{[^}]+\}','',body).replace(r'\begin{equation}',r'\begin{equation*}').replace(r'\end{equation}',r'\end{equation*}')
            body=re.sub(r'\n\s*\n','\n',body)
            return '\n{\\color{reviewred}\n'+body+'\n}\n'
        return '\n'+body+'\n'
    if kind=='inline':
        if not deleted:return a['body']
        body=a['body'];body=re.sub(r'\\label\{[^}]+\}','',body)
        return '{\\color{reviewred}\n'+body+'\n}'
    if kind=='figure':
        content=r'\includegraphics[width=.94\linewidth]{'+a['path']+'}'
        if deleted:content=r'\fcolorbox{reviewred}{white}{\includegraphics[width=.90\linewidth]{'+a['path']+'}}'
    else:content='\\small\n'+a['body']
    if deleted:
        caption=r'\caption*{\textcolor{reviewred}{\textbf{Original '+kind.title()+' '+str(a['number'])+r' --- removed or relocated.} '+a['caption']+'}}'
        # Freeze old exhibit references and suppress any active labels in old material.
        content=re.sub(r'\\ref\{([^}]+)\}',lambda m:old_numbers.get(m[1],m[0]),content)
        content=re.sub(r'\\label\{[^}]+\}','',content)
    else:caption=r'\caption{\textcolor{'+color+'}{'+a['caption']+'}}\\label{'+a['label']+'}'
    body=content+'\n'+caption if kind=='figure' else caption+'\n'+content
    return '\n\\begin{'+kind+'}[!htbp]\n\\centering\\begingroup\\color{'+color+'}\n'+body+'\n\\endgroup\\end{'+kind+'}\n'

# Render assets outside text-highlighting arguments so floats/equations stay valid.
pos=0
while (m:=re.search(r'\\(DIF(?:add|del)(?:FL)?)\{',result[pos:])):
    start=pos+m.start();brace=pos+m.end()-1;value,end=arg(result,brace)
    if 'EAPASSET' in value:
        chunks=re.split(r'(EAPASSET[A-F0-9]+END)',value)
        replacement=''.join(render(c,deleted=m[1].startswith('DIFdel')) if c in assets else ('\\'+m[1]+'{'+c+'}' if c.strip() else c) for c in chunks)
        result=result[:start]+replacement+result[end:];pos=start+len(replacement)
    else:pos=end
for key in assets:
    if key in result:result=result.replace(key,render(key))
assert 'EAPASSET' not in result

# Deleted headings do not increment section numbering or take live labels.
result=re.sub(r'\\(subsection|section)\{(\\DIFdel\{[^{}]*\})\}',r'\\\1*{\2}',result)
result=result.replace(r'\addtocounter{section}{-1}%DIFAUXCMD','').replace(r'\addtocounter{subsection}{-1}%DIFAUXCMD','')
# Freeze old references in deleted running text to the baseline exhibit numbers.
pos=0
while (m:=re.search(r'\\DIFdel(?:FL)?\{',result[pos:])):
    start=pos+m.start();brace=pos+m.end()-1;value,end=arg(result,brace)
    value=re.sub(r'\\ref\{([^}]+)\}',lambda m:old_numbers.get(m[1],m[0]),value)
    repl=result[start:brace+1]+value+'}';result=result[:start]+repl+result[end:];pos=start+len(repl)

style=r'''
% Four-state review markup, local to this separate comparison.
\sloppy
\definecolor{reviewred}{HTML}{B3261E}
\definecolor{revieworange}{HTML}{B85B00}
\definecolor{reviewgreen}{HTML}{18733C}
\newcommand{\reviewaddcolor}{reviewgreen}
\renewcommand{\DIFaddbegin}{\def\reviewaddcolor{reviewgreen}}
\newcommand{\DIFeditbegin}{\def\reviewaddcolor{revieworange}}
\renewcommand{\DIFaddend}{\def\reviewaddcolor{reviewgreen}}
\renewcommand{\DIFadd}[1]{{\color{\reviewaddcolor}#1}}
\renewcommand{\DIFdel}[1]{{\color{reviewred}\sout{#1}}}
\renewcommand{\DIFaddFL}[1]{{\color{\reviewaddcolor}#1}}
\renewcommand{\DIFdelFL}[1]{{\color{reviewred}\sout{#1}}}
\pdfstringdefDisableCommands{\def\DIFadd#1{#1}\def\DIFdel#1{}\def\DIFaddFL#1{#1}\def\DIFdelFL#1{}\def\DIFeditbegin{}\def\DIFaddbegin{}\def\DIFaddend{}\def\DIFdelbegin{}\def\DIFdelend{}}
'''
cover=r'''
\pagenumbering{roman}\thispagestyle{empty}
\begin{center}
{\Large\bfseries Revisi\'on para Economic Analysis and Policy\par}
\medskip
{\large Resumen de cambios respecto al manuscrito actual\par}
\smallskip
27 de noviembre de 2026
\end{center}
\medskip
\noindent Esta copia compara la propuesta revisada con el manuscrito de trabajo al comenzar esta tarea, incluidas las ediciones recientes del autor. El manuscrito original se conserva intacto. La revisi\'on utiliza exclusivamente resultados ya calculados.

\begin{enumerate}
\item \textbf{Contribuci\'on y estilo.} T\'itulo m\'as informativo y resumen centrado en recomendaciones, conflicto entre suspensos y competencias y diferencias docentes. Se preserva el primer p\'arrafo de la introducci\'on y se reduce la repetici\'on del recorrido anal\'itico.
\item \textbf{Contexto y dise\~no.} Se a\~nade el papel de la recomendaci\'on individual en la decisi\'on colegiada de promoci\'on, se aclaran los contextos informativos agrupados y se explica en M\'etodos la reconstrucci\'on de 618 campos compartidos con ejemplos.
\item \textbf{Resultados.} Se mantienen los tres bloques y los seis atributos. Cada bloque desarrolla qu\'e aprendemos. La comparaci\'on acad\'emica sobre soporte com\'un pasa al cuerpo y su versi\'on de composici\'on observada al anexo. Los terciles conservan una interpretaci\'on descriptiva.
\item \textbf{S\'intesis y comprobaciones.} Se conserva la figura de descomposici\'on como s\'intesis secundaria y se traslada su derivaci\'on al anexo C. Se incorporan brevemente las comparaciones complementarias ya realizadas sobre etapa y patr\'on acad\'emico del historial; el detalle queda en los anexos. Las sensibilidades de atributos ya calculadas se re\'unen en una tabla.
\item \textbf{Discusi\'on y conclusiones.} Se desarrolla la interpretaci\'on de se\~nales acad\'emicas contradictorias, el papel de conducta y asistencia y la limitada capacidad de las caracter\'isticas observadas. Se preserva el contraste con las brechas poblacionales como interpretaci\'on posible y se concreta la relevancia para criterios de promoci\'on.
\end{enumerate}
\medskip
\noindent\textbf{C\'odigo de lectura:}\quad
\textcolor{black}{negro: conservado};\quad
\textcolor{reviewred}{\sout{rojo tachado: eliminado}};\quad
\textcolor{revieworange}{naranja: sustituido o editado};\quad
\textcolor{reviewgreen}{verde: a\~nadido}.

\smallskip
\noindent\small Las tablas, figuras y ecuaciones retiradas o trasladadas se conservan en rojo cuando el tachado dificulta su lectura; sus r\'otulos indican la numeraci\'on original. Solo las versiones vigentes reciben numeraci\'on activa. Los elementos trasladados sin cambios pueden aparecer en negro en su nueva ubicaci\'on. La numeraci\'on de esta copia incorpora dos tablas complementarias de resultados existentes.
\clearpage\pagenumbering{arabic}
'''
result=result.replace(r'\begin{document}',style+'\n'+r'\begin{document}'+'\n'+cover,1)
result='\n'.join(line.rstrip() for line in result.split('\n')).rstrip()+'\n'
(D/'paper_A_EAP_comparison.tex').write_text(result,encoding='utf8',newline='\n')
summary={'baseline':'frozen current working manuscript; no historical Git baseline','color_rules':{'unchanged':'black','deleted':'red struck','replacement':'orange','inserted':'green'},'old_exhibits':[a for a in inventory['old'] if a['kind'] in ('table','figure','inline')],'new_exhibits':[a for a in inventory['new'] if a['kind'] in ('table','figure','inline')],'rendered_assets':render_log,'unchanged_relocated_paragraphs':len(moved)}
(O/'comparison_manifest.json').write_text(json.dumps(summary,indent=2,ensure_ascii=False)+'\n',encoding='utf8')
print('Traffic-light comparison written; baseline/current exhibits:',len(summary['old_exhibits']),len(summary['new_exhibits']))
