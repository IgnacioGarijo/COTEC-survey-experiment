"""Closure checks for the editorial-only, separate EAP comparison."""
from pathlib import Path
import ast,hashlib,json,re
from collections import Counter
import pdfplumber
from pypdf import PdfReader

R=Path(__file__).resolve().parents[2];D=R/'4. Latex/paper_A_eap_2026-11-27';O=R/'3. Output/paper_A_eap_revision_2026_11_27';T=R/'tmp/paper_A_eap_revision'
checks=[]
def check(name,condition):
    if not condition: raise AssertionError(name)
    checks.append(name)
manifest=json.loads((O/'baseline_manifest.json').read_text())
changed=[name for name,sha in manifest['sha256'].items() if hashlib.sha256((R/name).read_bytes()).hexdigest()!=sha]
check('All 48 protected original files unchanged',not changed and len(manifest['sha256'])==48)
check('Baseline snapshot equals current author source',hashlib.sha256((D/'baseline_snapshot.tex').read_bytes()).hexdigest()==manifest['sha256'][str(Path('4. Latex/paper_A/paper_A_teacher_decisions.tex'))])
for p in (R/'2. Code/paper_A_eap_revision').glob('*.py'):ast.parse(p.read_text(encoding='utf8'))
check('Build source syntax',True)
base=(D/'baseline_snapshot.tex').read_text(encoding='utf8');s=(D/'paper_A_EAP_content.tex').read_text(encoding='utf8');review=(D/'paper_A_EAP_comparison.tex').read_text(encoding='utf8')
for prefix in ['Grade repetition has been widely debated','The student-profile decision task and the harshness measure were documented','We present the distribution of $H^b$']:
    paragraph=next(p for p in base.splitlines() if p.startswith(prefix))
    check('Preserved author passage: '+prefix[:36],paragraph in s)
framework=base[base.index('A recommendation to repeat depends'):base.index(r'\subsection{Within-teacher')]
check('Conceptual framework retained verbatim',framework in s)
check('No historical redline marks in accepted target',r'\DIF' not in s)
check('Correct abstract units and distinct Brier comparators','With identical weights for the other attributes, the repetition-recommendation rate is 51.7' in s and 'In a separate comparison' in s and 'a further 5.0' not in s)
check('Derivation moved after appendix begins',s.index(r'\label{eq:decomposition}')>s.index(r'\appendix'))
check('Decomposition remains secondary body figure',s.index('{variance_partition}')<s.index(r'\section{Discussion}'))
check('Headline 79.87 share removed from main text','79.87' not in s[:s.index(r'\appendix')])
check('Four color definitions and deletion strikeout',all(x in review for x in ['{B3261E}','{B85B00}','{18733C}',r'\sout{#1}']))
tables=re.findall(r'\\inputtab\{[^}]+\}\{([^}]+)\}\{.*?\}\{([^}]+)\}',s)
alltext=s+'\n'+(D/'references_eap.tex').read_text(encoding='utf8')
for name,_ in tables:
    p=D/'tables'/f'{name}.tex';check('Table input exists: '+name,p.is_file());alltext+='\n'+p.read_text(encoding='utf8')
labels=re.findall(r'\\label\{([^}]+)\}',alltext)+[lab for _,lab in tables]
plotlabels=re.findall(r'\\plot\{[^}]+\}\{[^}]+\}\{.*?\}\{([^}]+)\}',s)
labels+=plotlabels
refs=set(re.findall(r'\\ref\{([^}]+)\}',alltext))
check('Accepted references resolve',refs<=set(labels))
check('Accepted labels unique',len(labels)==len(set(labels)))
citations={key.strip() for group in re.findall(r'\\(?:citep|citet|citeyearpar)\{([^}]+)\}',alltext) for key in group.split(',')}
keys=re.findall(r'\\bibitem\[[^\n]*?\]\{([^}]+)\}',alltext)
check('All 25 references cited and unique',len(keys)==25 and len(keys)==len(set(keys)) and citations==set(keys))
for name in [n for n,_ in tables if n not in ('context_comparison','academic_moderation','academic_prediction')]:
    check('Existing numerical table preserved: '+name,(D/'tables'/f'{name}.tex').read_bytes()==(R/'4. Latex/paper_A/tables'/f'{name}.tex').read_bytes())
c=json.loads((O/'comparison_manifest.json').read_text())
check('All 20 original exhibits retained in comparison',len(c['old_exhibits'])==20 and all(any(r['token']==a['token'] for r in c['rendered_assets']) for a in c['old_exhibits']))
check('All 22 current exhibits rendered',len(c['new_exhibits'])==22 and all(any(r['token']==a['token'] and not r['deleted'] for r in c['rendered_assets']) for a in c['new_exhibits']))
rlabs=[lab for lab in re.findall(r'\\label\{([^}]+)\}',review) if not lab.startswith('#')]
check('Comparison live labels unique',len(rlabs)==len(set(rlabs)))
for name in ['paper_A_EAP_content','paper_A_EAP_comparison']:
    log=(T/name/'pass2.txt').read_text(encoding='utf8',errors='replace')
    check(name+': clean final compile',not re.search(r'Overfull|undefined|multiply defined|destination with the same|Fatal error',log))
    check(name+': readable complete PDF',len(PdfReader(T/name/f'{name}.pdf').pages)>=20)
pdf=D/'paper_A_EAP_comparison.pdf';doc=PdfReader(pdf)
cover=doc.pages[0].extract_text();title=doc.pages[1].extract_text()
check('Exactly one summary page before title','Resumen de cambios' in cover and 'Student Information and Teacher Judgment' in title)
check('Published PDF matches reviewed compile',pdf.read_bytes()==(T/'paper_A_EAP_comparison/paper_A_EAP_comparison.pdf').read_bytes())
colors=Counter()
with pdfplumber.open(pdf) as p:
    for page in p.pages:
        for ch in page.chars:
            color=ch.get('non_stroking_color')
            if isinstance(color,(tuple,list)) and len(color)==3:
                colors[''.join(f'{round(float(x)*255):02X}' for x in color)]+=1
            elif color in (0,None) or color==(0,):colors['000000']+=1
check('All four text colors present',all(colors[c]>100 for c in ['000000','B3261E','B85B00','18733C']))
result={'status':'PASS','date':'2026-11-27','checks':checks,'original_files_unchanged':len(manifest['sha256']),'accepted_pages':len(PdfReader(T/'paper_A_EAP_content/paper_A_EAP_content.pdf').pages),'comparison_pages':len(doc.pages),'current_tables':len(tables),'current_figures':len(plotlabels)+1,'text_color_characters':dict(colors),'comparison_pdf_sha256':hashlib.sha256(pdf.read_bytes()).hexdigest(),'scope':'Editorial-only revision; all estimates from preexisting aggregate outputs. Independent scientific review and visual QA recorded separately.'}
(O/'final_audit.json').write_text(json.dumps(result,indent=2)+'\n',encoding='utf8')
print('PASS',len(checks),'checks;',result['accepted_pages'],'clean pages;',len(doc.pages),'comparison pages; colors',dict(colors))
