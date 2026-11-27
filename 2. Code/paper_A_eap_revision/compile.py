"""Compile the separate target and comparison; publish only the comparison PDF."""
from pathlib import Path
import shutil,subprocess
R=Path(__file__).resolve().parents[2];D=R/'4. Latex/paper_A_eap_2026-11-27';T=R/'tmp/paper_A_eap_revision'
tex=shutil.which('pdflatex');assert tex
for name in ['paper_A_EAP_content','paper_A_EAP_comparison']:
    out=T/name;out.mkdir(exist_ok=True)
    for k in range(2):
        p=subprocess.run([tex,'-interaction=nonstopmode','-halt-on-error','-output-directory='+str(out),name+'.tex'],cwd=D,stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
        (out/f'pass{k+1}.txt').write_bytes(p.stdout)
        if p.returncode:raise RuntimeError(p.stdout.decode(errors='replace')[-4500:])
    print(name,'compiled twice')
shutil.copyfile(T/'paper_A_EAP_comparison/paper_A_EAP_comparison.pdf',D/'paper_A_EAP_comparison.pdf')
print('Separate comparison PDF published')
