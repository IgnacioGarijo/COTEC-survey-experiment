"""Build a standalone internal HTML report from aggregate exploratory results."""
from pathlib import Path
import base64, html, json
import pandas as pd
import numpy as np
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt

ROOT=Path(__file__).resolve().parents[2]
O=ROOT/'3. Output/paper_A_academic_conflict_2026_11_27'
def read(name): return pd.read_csv(O/'tables'/f'{name}.csv',dtype={'academic_cell':str,'fc':str})
def fmt(x,d=2): return f'{x:,.{d}f}'.replace(',','@').replace('.',',').replace('@','.')
def pp(x,d=2): return fmt(100*x,d)
def pval(x): return '<0,001' if x<.001 else fmt(x,3)
def table(rows,headers):
    return '<div class="scroll"><table><thead><tr>'+''.join(f'<th>{html.escape(str(v))}</th>' for v in headers)+'</tr></thead><tbody>'+''.join('<tr>'+''.join(f'<td>{html.escape(str(v))}</td>' for v in row)+'</tr>' for row in rows)+'</tbody></table></div>'
def img(name,alt):
    path=O/'figures'/name
    return f'<figure><img src="data:image/png;base64,{base64.b64encode(path.read_bytes()).decode()}" alt="{html.escape(alt)}"></figure>'
plt.rcParams.update({'font.family':'DejaVu Sans','font.size':10,'axes.spines.top':False,'axes.spines.right':False,'figure.dpi':150})
stage=read('stage_standardized');common=read('common_support');mods=read('moderator_tests')
pred=read('prediction_primary');boot=read('prediction_bootstrap');parts=read('prediction_partition_summary')
ordered=read('prediction_ordered');stpred=read('prediction_stage_criteria');support=read('history_support')
verification=json.loads((O/'verification.json').read_text())
labels=['Sin suspensos\nni bajas competencias','Bajas competencias\nsin suspensos','Suspensos con\ncompetencias adecuadas','Suspensos y\nbajas competencias']
colors={'Primary':'#246b8e','Secondary':'#bc5735'}
fig,axes=plt.subplots(1,2,figsize=(12.3,4.7),sharex=True)
for ax,metric,title in zip(axes,['rate','disagreement'],['Recomendación de repetición','Desacuerdo ante el mismo perfil']):
    for shift,g in zip([-.07,.07],['Primary','Secondary']):
        a=stage[(stage.stage==g)&(stage.metric==metric)].set_index('academic_cell').loc[['00','01','10','11']]
        ax.errorbar(np.arange(4)+shift,100*a.estimate,yerr=np.array([100*(a.estimate-a.lo),100*(a.hi-a.estimate)]),fmt='o-',capsize=3,color=colors[g],label='Primaria' if g=='Primary' else 'Secundaria',lw=1.3)
    ax.set_xticks(range(4),labels,fontsize=8);ax.set_title(title);ax.set_ylabel('Porcentaje');ax.grid(axis='y',alpha=.2)
axes[0].set_ylim(0,100);axes[1].set_ylim(0,55);axes[0].legend(frameon=False)
fig.suptitle('Mismos perfiles, distinto contexto docente',fontweight='bold')
fig.tight_layout();fig.savefig(O/'figures/academic_profiles_by_stage.png',bbox_inches='tight');plt.close(fig)
fig,ax=plt.subplots(figsize=(9,4.3))
for offset,fam,col,label in [(-.09,'primary_separate','#6d8290','Cada característica por separado'),(.09,'joint_age','#af4d30','Ajuste conjunto, incluida edad')]:
    for j,m in enumerate(['stage','experience','resources']):
        a=mods[(mods.family==fam)&(mods.moderator==m)&(mods.test=='relative_F_vs_C')].iloc[0]
        ax.errorbar(100*a.estimate,j+offset,xerr=[[100*(a.estimate-a.lo)],[100*(a.hi-a.estimate)]],fmt='o',capsize=3,color=col,label=label if j==0 else None)
ax.axvline(0,color='black',lw=.8);ax.set_yticks(range(3),['Secundaria frente a primaria','Experiencia: +9,69 años','Exceso de recursos: +2,88 puntos']);ax.invert_yaxis()
ax.set_xlabel('Variación de la diferencia entre los dos perfiles contradictorios (pp)')
ax.set_title('Respuesta relativa a suspensos y bajas competencias');ax.legend(frameon=False,loc='lower right',fontsize=8)
ax.grid(axis='x',alpha=.2);fig.tight_layout();fig.savefig(O/'figures/moderator_contrasts.png',bbox_inches='tight');plt.close(fig)
fig,axes=plt.subplots(1,2,figsize=(10.8,2.9))
for ax,metric,title in zip(axes,['brier','brier_conflict'],['Todas las tarjetas reservadas','Solo información académica contradictoria']):
    for j,(base,full,label) in enumerate([('M2','M3','Severidad general flexible'),('M4','M5','Número de repeticiones en historial')]):
        a=pred.loc[pred.model==base,metric].iloc[0];b=pred.loc[pred.model==full,metric].iloc[0]
        v=boot[boot.comparison==f'{base}__{full}__{metric}'].iloc[0]
        ax.errorbar(100*(a-b)/a,j,xerr=[[100*((a-b)-v.lo)/a],[100*(v.hi-(a-b))/a]],fmt='o',capsize=4,color='#246b8e')
    ax.set_yticks([0,1],['Severidad flexible','Recuento flexible']);ax.invert_yaxis();ax.axvline(0,color='black',lw=.8);ax.grid(axis='x',alpha=.2);ax.set_title(title,fontsize=10);ax.set_xlabel('Reducción relativa de pérdida Brier (%)')
fig.suptitle('Qué perfiles motivan la repetición aporta información adicional',fontweight='bold')
fig.tight_layout();fig.savefig(O/'figures/predictive_gain.png',bbox_inches='tight');plt.close(fig)

rate=common[common.metric=='rate'];dis=common[common.metric=='disagreement']
academic_rows=[]
for k,label in zip(['00','01','10','11'],['Ninguna dificultad académica','Bajas competencias, sin suspensos','Suspensos, competencias adecuadas','Ambas dificultades']):
    r=rate[rate.academic_cell==k].iloc[0];d=dis[dis.academic_cell==k].iloc[0]
    academic_rows.append([label,pp(r.estimate),pp(r.se),pp(d.estimate),pp(d.se)])
moderator_rows=[]
for m,label in [('stage','Secundaria frente a primaria'),('experience','Experiencia: una DE = 9,69 años'),('resources','Exceso de recursos: una DE = 2,88 puntos')]:
    a=mods[(mods.family=='primary_separate')&(mods.moderator==m)&(mods.test=='relative_F_vs_C')].iloc[0]
    b=mods[(mods.family=='joint_age')&(mods.moderator==m)&(mods.test=='relative_F_vs_C')].iloc[0]
    moderator_rows.append([label,pp(a.estimate),pp(a.se),pval(a.p_holm),pp(b.estimate),pp(b.se),pval(b.p_holm)])
prediction_rows=[]
for base,full,label in [('M2','M3','Severidad flexible → añade patrón académico'),('M4','M5','Recuento flexible → añade patrón académico')]:
    for metric,scope_label in [('brier','Todas'),('brier_conflict','Académicamente contradictorias')]:
        a=pred.loc[pred.model==base,metric].iloc[0];b=pred.loc[pred.model==full,metric].iloc[0];v=boot[boot.comparison==f'{base}__{full}__{metric}'].iloc[0]
        prediction_rows.append([label,scope_label,fmt(a,5),fmt(b,5),fmt(100*(a-b)/a,1)+'%',fmt(v.se,5),f'[{fmt(v.lo,5)}; {fmt(v.hi,5)}]'])
partition_rows=[]
for a in parts.itertuples():
    partition_rows.append([a.comparison,fmt(a.min,5),fmt(a.median,5),fmt(a.max,5),f'{a.positive}/{a.partitions}'])
ordered_rows=[]
for base,full,label in [('M2','M3','Severidad flexible'),('M4','M5','Recuento flexible')]:
    for dataset,desc in [(ordered,'Primeras cuatro → últimas cuatro'),(stpred,'Incluye etapa × criterios en ambos modelos')]:
        a=dataset[dataset.model==base].iloc[0];b=dataset[dataset.model==full].iloc[0]
        ordered_rows.append([label,desc,fmt(a.brier-b.brier,5),fmt(100*(a.brier-b.brier)/a.brier,1)+'%'])
numeric_summary={
 'stage_joint_age_relative_pp':float(100*mods[(mods.model=='joint_age')&(mods.moderator=='stage')&(mods.test=='relative_F_vs_C')].estimate.iloc[0]),
 'resources_joint_age_relative_pp':float(100*mods[(mods.model=='joint_age')&(mods.moderator=='resources')&(mods.test=='relative_F_vs_C')].estimate.iloc[0]),
 'primary_pattern_gain':float(pred[pred.model=='M2'].brier.iloc[0]-pred[pred.model=='M3'].brier.iloc[0]),
 'interpretation':'Exploratory academic criterion associations and within-encounter incremental prediction. No manuscript modifications.'}
(O/'results_summary.json').write_text(json.dumps(numeric_summary,indent=2)+'\n')

body=f'''
<header><p class="eyebrow">ANÁLISIS COMPLEMENTARIO · PAPER A · 27 NOVIEMBRE 2026</p>
<h1>Suspensos, competencias y diferencias de criterio docente</h1>
<p class="lead">Resultados exploratorios para decidir qué merece incorporarse. El manuscrito permanece intacto.</p></header>
<div class="takeaway"><strong>Valoración:</strong> la ampliación aporta dos resultados útiles: la diferencia entre primaria y secundaria se concentra en los suspensos cuando las competencias son adecuadas; además, el patrón de qué tarjetas motivan respuestas contiene información predictiva adicional a la severidad general. La experiencia pierde su asociación específica al ajustar por edad.</div>
<nav><a href="#academic">Comparaciones académicas</a> · <a href="#moderation">Características docentes</a> · <a href="#prediction">Validación</a> · <a href="#decision">Recomendación</a> · <a href="#technical">Detalles y archivos</a></nav>
<p>La cohorte principal contiene <strong>2.520 profesores y 20.160 decisiones</strong>, con ocho respuestas por profesor. Los modelos conjuntos de características utilizan los <strong>2.164 casos completos y 17.312 decisiones</strong> que ya emplea el artículo. Se mantienen reconstrucción B y reglas de exclusión actuales. Las asociaciones con características docentes describen grupos; la validación anticipa respuestas reservadas dentro de la misma encuesta.</p>
<h2 id="academic">1. El conflicto académico: localizar y precisar la división</h2>
<p>Se comparan las cuatro combinaciones de suspensos y bajas competencias, asignando el mismo peso a cada una de las doce configuraciones de género, contexto social, absentismo y disciplina que admiten las cuatro combinaciones. Son 48 perfiles y 17.636 decisiones; participan los 2.520 docentes. El desacuerdo se calcula entre profesores distintos que evalúan exactamente el mismo perfil, antes de promediar.</p>
{table(academic_rows,['Situación académica','Repetición (%)','SE (pp)','Desacuerdo (%)','SE (pp)'])}
<p>Los dos perfiles con información contradictoria reúnen un desacuerdo medio del <strong>{pp((dis[dis.academic_cell=='01'].estimate.iloc[0]+dis[dis.academic_cell=='10'].estimate.iloc[0])/2)}%</strong>, frente al <strong>{pp((dis[dis.academic_cell=='00'].estimate.iloc[0]+dis[dis.academic_cell=='11'].estimate.iloc[0])/2)}%</strong> en los otros dos: una diferencia de <strong>27,49 pp</strong> (IC bootstrap 95%: 25,96–28,73). Los suspensos con competencias adecuadas generan <strong>13,49 pp más desacuerdo</strong> que la situación inversa (IC: 11,80–15,07). Ambos contrastes tienen p de Holm &lt;0,001.</p>
<p><strong>Qué añade:</strong> una síntesis explícita de dónde se concentra la división. La comparación de los dos perfiles contradictorios ya estaba en el anexo y se reproduce exactamente. El desacuerdo es una función de la proporción de respuestas: se aproxima al 50% cuando ambas recomendaciones están equilibradas. Para establecer si las diferencias contienen un patrón entre decisiones se necesita la validación del apartado 3.</p>
<h2 id="moderation">2. La etapa educativa distingue cómo se resuelve ese conflicto</h2>
{img('academic_profiles_by_stage.png','Tasas de recomendación y desacuerdo para cuatro perfiles académicos, en primaria y secundaria, con intervalos bootstrap al 95%.')}
<p>Entre profesores de primaria, la repetición recomendada pasa del <strong>24,49%</strong> con bajas competencias sin suspensos al <strong>44,36%</strong> con suspensos y competencias adecuadas. En secundaria pasa del <strong>22,96%</strong> al <strong>59,19%</strong>. Cuando ambas dificultades están presentes, las tasas son muy próximas: <strong>84,84% y 85,59%</strong>. Los promedios conservan idéntica distribución de los demás atributos.</p>
<p>La diferencia de criterios se contrasta mediante modelos con efectos fijos de profesor y del perfil completo. Se permite que etapa, experiencia y opinión sobre recursos modifiquen la respuesta a suspensos, bajas competencias y su combinación. El contraste de la tabla mide cuánto cambia, con cada característica docente, la distancia entre los perfiles «suspensos solos» y «bajas competencias solas».</p>
{table(moderator_rows,['Característica','Separado (pp)','SE','p Holm','Conjunto + edad (pp)','SE','p Holm'])}
<p>Los modelos separados constituyen el análisis principal; el ajuste conjunto con edad es una sensibilidad prevista. Todos estos modelos comparados utilizan los mismos 2.164 profesores. Cada familia de seis pruebas comprende tres contrastes de ponderación relativa y tres contrastes conjuntos de los términos académicos. Los IC del gráfico son nominales al 95%; los valores p de la tabla incorporan Holm.</p>
{img('moderator_contrasts.png','Contrastes entre el peso relativo de suspensos y bajas competencias según etapa, experiencia y opinión sobre recursos, antes y después de ajuste conjunto con edad.')}
<ul><li><strong>Etapa:</strong> el contraste es 18,73 pp mayor en secundaria; se mantiene en 17,89 pp al ajustar simultáneamente por experiencia, recursos y edad (IC 95%: 12,65–23,14). En el modelo separado, la diferencia se concentra en la respuesta a suspensos cuando las competencias son adecuadas (+16,36 pp), mientras que la diferencia ante bajas competencias sin suspensos es pequeña e imprecisa (−2,37 pp). Al coexistir ambas dificultades, el contraste adicional se atenúa.</li>
<li><strong>Experiencia:</strong> una DE adicional (9,69 años) se asocia inicialmente con un contraste 7,18 pp menor. Con los demás moderadores y edad, la estimación es +0,22 pp, SE 2,18, p de Holm 1,00. La evidencia permite describir una asociación inicial, pero ofrece poco respaldo a una contribución específica de experiencia una vez considerado ese solapamiento.</li>
<li><strong>Recursos:</strong> una DE adicional de acuerdo con que se dedican demasiados recursos a repetidores (2,88 puntos de escala) se asocia con un contraste 6,07 pp mayor; el ajuste conjunto con edad deja 4,60 pp (SE 1,23; p de Holm &lt;0,001). La pregunta se responde después de las decisiones: sirve para caracterizar su relación con el criterio observado.</li></ul>
<p><strong>Robustez y alcance.</strong> El contraste por etapa es +17,07 pp en los 2.520 profesores, +18,65 pp al restringir los 2.164 a perfiles de soporte común y +18,74 pp al retirar los campos compartidos con ejemplos. Estas últimas dos sensibilidades corresponden a modelos separados. La etapa puede reflejar diferencias del contexto educativo que cada profesor atribuye a las tarjetas. Los gradientes en la probabilidad de recomendar repetición caracterizan la respuesta de los grupos; umbrales generales distintos también pueden producir gradientes diferentes en una escala de probabilidad.</p>
<h2 id="prediction">3. Saber qué tarjetas motivan la respuesta mejora la predicción</h2>
<p>Dos profesores pueden recomendar repetir el mismo número de veces, pero hacerlo ante perfiles diferentes. Para conservar esa información, calculamos dos resúmenes con sus cuatro tarjetas de historial: uno relaciona las desviaciones frente a otros profesores con los suspensos presentes en esas tarjetas; el otro hace lo mismo con las competencias. Los atributos se centran dentro del historial, de modo que sus covariaciones resumen <em>qué tarjetas</em> suscitaron respuestas relativamente más severas.</p>
<p>Por ejemplo, entre dos docentes con un número similar de recomendaciones de repetición, uno puede concentrarlas en tarjetas con suspensos y otro en tarjetas con bajas competencias. Examinamos si esos patrones ayudan a anticipar sus otras cuatro decisiones, mediante parámetros aprendidos con profesores distintos. Los resúmenes son indicadores ruidosos del patrón del historial. Hay variación de suspensos en 2.347 historiales, de competencias en 2.448 y de ambos en 2.275; cuando un atributo es constante su resumen de covariación vale cero.</p>
<p><strong>Comparadores exigentes.</strong> Ambos modelos de cada pareja contienen la misma información sobre perfiles, asignación, etapa y composición del historial. El primero usa una función flexible de severidad que cambia entre las cuatro categorías académicas. El segundo usa el número de repeticiones en el historial (0 a 4) y permite también una calibración diferente por categoría. La ampliación añade en ambos casos los dos resúmenes académicos y su interacción con el atributo correspondiente de la tarjeta objetivo.</p>
{table(prediction_rows,['Comparación','Tarjetas objetivo','Brier antes','Brier después','Reducción relativa','SE ganancia absoluta','IC 95% ganancia absoluta'])}
{img('predictive_gain.png','Reducción relativa del error Brier al añadir patrones académicos, con intervalos de bootstrap para la ganancia absoluta reescalados por la pérdida base observada.')}
<p>La pérdida Brier es el error cuadrático medio de las probabilidades pronosticadas; disminuye cuando las probabilidades se acercan a las respuestas observadas. La ganancia principal equivale a una reducción de aproximadamente <strong>5,0% del error restante</strong> después de introducir severidad flexible, y del <strong>5,6%</strong> para tarjetas académicamente contradictorias. La alternativa basada en el recuento da <strong>4,6% y 5,2%</strong>. Estos porcentajes son reducciones relativas de error, con el denominador de cada comparador.</p>
<p>También mejora la pérdida logarítmica: 0,34453 → 0,32884 y 0,34693 → 0,33241, respectivamente. Las 399 réplicas remuestrean profesores y repiten referencias, resúmenes y calibraciones completas; los cinco grupos externos y la partición principal de tarjetas se mantienen fijos. En el gráfico, los intervalos reescalan la ganancia absoluta usando el denominador puntual del comparador.</p>
<h3>Estabilidad y comprobaciones</h3>
{table(ordered_rows,['Comparador','Comprobación','Ganancia Brier absoluta','Reducción relativa'])}
<p>Las veinte particiones aleatorias dan mejoras en ambas métricas, tanto para todas las tarjetas como para las académicamente contradictorias. La ganancia Brier global oscila entre 0,00536 y 0,00715 con severidad flexible, y entre 0,00488 y 0,00677 con recuento flexible. Al añadir interacciones de etapa con los criterios académicos a ambos modelos, las mejoras principales persisten, como muestra la tabla. Esta última sensibilidad se añadió tras observar los resultados primarios y se declara como tal en el plan.</p>
<p><strong>Qué aporta:</strong> el historial contiene información sobre la configuración de las respuestas, además de su nivel general. Esto da respaldo predictivo a estudiar criterios docentes diferentes. La prueba evalúa el paquete de resúmenes e interacciones y la calibración especificada; la precisión de pesos individuales y los mecanismos de decisión requieren evidencia adicional. El comparador por recuento conserva momentos de la dificultad del historial, mientras que un modelo de umbral común podría utilizar el vector completo de dificultades.</p>
<h2 id="decision">4. Qué incorporaría y qué dejaría fuera</h2>
<ol><li><strong>Incorporaría la comparación por etapa.</strong> Es el resultado sustantivo nuevo más claro. Puede desarrollar el bloque académico con una figura o tabla compacta: distingue el conflicto que separa a primaria y secundaria y muestra que las diferencias se reducen cuando las señales coinciden.</li>
<li><strong>Ampliaría la validación existente con el patrón académico.</strong> El mensaje sería que tanto el nivel general como la configuración de decisiones contienen información sobre otras recomendaciones. Mantendría los comparadores flexibles, particiones e incertidumbre en el anexo, con una explicación breve en el cuerpo.</li>
<li><strong>Conservaría recursos como evidencia secundaria.</strong> La asociación con el contraste académico tiene contenido, pero no necesita una nueva sección. La experiencia podría describirse junto al ajuste por edad en el material complementario.</li>
<li><strong>Integraría la nueva síntesis de desacuerdo en lo ya existente.</strong> Sirve para clarificar, y la comparación 10 frente a 01 ya estaba calculada. Evitaría duplicar resultados por el hecho de ser significativos.</li>
<li><strong>Mantendría la descomposición como síntesis descriptiva.</strong> Esta ampliación respalda el interés de las diferencias de criterio, pero no valida por sí sola la distribución latente de sus pendientes ni convierte la asignación de varianza en un efecto causal.</li></ol>
<p><strong>Valor editorial.</strong> La ampliación mejora el contenido del artículo: pasa de documentar división ante información académica contradictoria a mostrar una diferencia profesional concreta y una configuración de decisiones con valor predictivo. Refuerza una narrativa sobre criterios profesionales en decisiones educativas. Su encaje y el nivel de contribución para una revista concreta deben valorarse con el manuscrito integrado; estos resultados por sí solos ofrecen una mejora sustantiva, no una predicción de aceptación.</p>
<h2 id="technical">5. Trazabilidad y detalles técnicos</h2>
<p>Plan exploratorio fechado antes de ejecutar estas comparaciones; resultados generales del manuscrito ya conocidos. El archivo del plan identifica también las dos adiciones posteriores: intervalos descriptivos por etapa y ajuste predictivo por etapa × criterios. Las escalas, fórmulas, muestras y todas las estimaciones se exportan, incluidos los resultados que pierden precisión al ajustar.</p>
<p>Las pérdidas globales dan el mismo peso a cada profesor, con cuatro objetivos por docente. Las pérdidas de tarjetas contradictorias promedian las tarjetas objetivo de esas categorías; sus denominadores varían entre profesores. Las referencias se estiman fuera del grupo externo y excluyen todas las copias del docente focal en el entrenamiento bootstrap. Cambiar las 2.016 respuestas reservadas del primer grupo externo modifica sus pronósticos en exactamente <strong>cero</strong>: auditoría directa de ausencia de fuga de esos resultados.</p>
<details><summary>Las veinte particiones completas</summary>{table(partition_rows,['Comparación/métrica','Mínimo','Mediana','Máximo','Mejora positiva'])}</details>
<details><summary>Código, agregados y revisión</summary><ul>
<li><a href="analysis_plan.md">Plan exploratorio y adiciones transparentes</a> · <a href="run_constraints.md">Límites y alcance</a></li>
<li><a href="tables/moderator_coefficients.csv">Coeficientes completos de moderación</a> · <a href="tables/moderator_tests.csv">Todos los contrastes</a></li>
<li><a href="tables/profile_stage_counts.csv">Denominadores por perfil y etapa</a> · <a href="tables/stage_standardized.csv">Promedios por etapa e intervalos</a></li>
<li><a href="tables/prediction_bootstrap.csv">Ganancias e incertidumbre predictiva</a> · <a href="tables/prediction_bootstrap_audit.csv">Auditoría de 399 réplicas</a></li>
<li><a href="verification.json">Comprobaciones de implementación</a> · <a href="review_design.md">Revisión previa</a> · <a href="review_final.md">Revisión independiente final</a></li>
<li>Código: <code>2. Code/paper_A_academic_conflict/analysis.R</code>, <code>prediction.R</code>, <code>audit.R</code> y <code>report.py</code>. Los archivos locales con microdatos y predicciones individuales están excluidos de Git.</li></ul></details>
<footer>Informe interno para revisión de los autores. Manuscritos y resultados oficiales sin modificar.</footer>
'''
css='''body{font-family:system-ui,Segoe UI,sans-serif;color:#20303b;background:#f7f8fa;max-width:1100px;margin:0 auto;padding:40px 30px;line-height:1.65}header{border-bottom:3px solid #246b8e;padding-bottom:20px}h1{font-size:2.25rem;line-height:1.2}h2{margin-top:42px;color:#17475f}h3{margin-top:26px}.eyebrow{letter-spacing:.09em;font-size:.8rem;color:#586d7c}.lead{font-size:1.15rem}.takeaway{background:#e5eff3;border-left:5px solid #246b8e;padding:20px;margin:25px 0}nav{font-size:.9rem}a{color:#216b8a}table{border-collapse:collapse;width:100%;background:white;font-size:.88rem;margin:18px 0}td,th{padding:10px 12px;text-align:left;border-bottom:1px solid #d8e0e5}th{background:#e6edf1}tr:nth-child(even){background:#f4f7f9}.scroll{overflow-x:auto}figure{margin:28px 0}img{max-width:100%;height:auto;background:white}li{margin-bottom:12px}details{margin-top:18px;padding:12px;background:#edf1f4}summary{cursor:pointer;font-weight:600}footer{margin-top:45px;padding-top:18px;border-top:1px solid #ccd6dc;color:#526674;font-size:.85rem}@media print{body{background:white;padding:0}details{display:block}nav{display:none}h2{break-after:avoid}figure,table{break-inside:avoid}}'''
(O/'informe.html').write_text('<!doctype html><html lang="es"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Paper A: conflicto académico y criterios docentes</title><style>'+css+'</style></head><body>'+body+'</body></html>',encoding='utf8')
print(O/'informe.html')
