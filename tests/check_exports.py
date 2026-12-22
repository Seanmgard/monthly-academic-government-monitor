"""Optional independent release check. Uses Python 3.9+ and the standard library only.
Run python tests/check_exports.py [output/Current] from the R project root.
"""
import base64
import csv
import gzip
import hashlib
import math
import posixpath
import re
import sys
from collections import Counter, defaultdict
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile

root = (Path(sys.argv[1]) if len(sys.argv)>1 else
        Path("example/Current"))
data,art=root/'Support'/'data',root/'Note'/'charts'
csv.field_size_limit(2_000_000)
def read(f):
    with (gzip.open if f.suffix=='.gz' else open)(f,'rt',encoding='utf-8-sig',newline='') as stream:
        yield from csv.DictReader(stream)
def table(name):
    return read(next(data.glob(name+'.csv*')))
def eq(x,y,tol=0.000001):
    assert math.isclose(float(x),float(y),abs_tol=tol,rel_tol=1e-11),(x,y)
def months(m,n=3,back=0):
    y,b=map(int,m.split('-'))
    dates=[divmod(y*12+b-1-i-back,12) for i in reversed(range(n))]
    return [f'{yr:04}-{mo+1:02}' for yr,mo in dates]
def prev(m):
    return months(m,1,12)[0]
def first(file):
    folder=root/("Note" if file.endswith((".docx",".html")) else "Europe")
    return next(folder.glob(file))
def day_totals(t,m,n=3):
    return sum(t[q] for q in months(m,n))
def showpass(msg):
    print('PASS  '+msg,flush=True)

manifest=list(table('manifest'))
for row in manifest:
    f=data/row['file']
    assert f.parent==data and hashlib.sha256(f.read_bytes()).hexdigest()==row['sha256'],f
    n=0
    for rec in read(f):
        assert None not in rec and None not in rec.values() and len(rec)==int(row['columns']),f
        n+=1
    assert n==int(row['rows']),(n,row)
assert all(r['result']=='PASS' for r in table("validation"))
assert len(list(table('sources')))==45
showpass(f'{len(manifest)} data files, SHA-256, columns, row counts and release checks')
M={r['month']:r for r in table('monthly')}
end=max(M)
assert sorted(M)==months(end,38)
recent=months(end)
yearago=months(end,3,12)
# Rebuild grant scope directly from source fields without the R classification.
grants,new,multi,new_multi,cohort,base,s10= [Counter() for _ in range(7)]
app,inst=set(),set()
for r in table('nih_notices'):
    m=r['month']
    assert r['appl_id'] not in app and m in M and r['notice'][:7]==m
    app.add(r['appl_id'])
    fiscal=int(m[:4])+(m[5:]>='10')
    include=(r['agency']=='NIH' and not r['sub_id'] and int(r['fy'])==fiscal and
             r['activity'] not in ['OT2','OT3'] and r['mechanism'] in 'CO OR OT RC RP SB TI TR'.split()
             and float(r['amount'] or 0)>0)
    assert include==(r['reason']=='In scope')
    if not include:continue
    amt=float(r['amount'])
    grants[m]+=amt
    if r['myf']=='Y':multi[m]+=amt
    if r['mechanism']=='RP' and r['type']=='1':
        new[m]+=1
        if r['myf']=='Y':new_multi[m]+=1
    if r['org_type']=='10' and r['country']=='UNITED STATES' and r['org_id']:
        cohort[m,r['org_id']]+=amt
        if fiscal==2024:base[r['org_id']]+=amt
    if r['activity']=='S10':
        inst.add(r['appl_id']);s10[m]+=1
ids=[r['org_id'] for r in table('academic_cohort')]
assert len(set(ids))==50
if set(months('2024-09',12))<=set(M):
    assert sorted(base,key=lambda x:(-base[x],x))[:50]==ids
assert {r['appl_id'] for r in table('s10_grants')}==inst
cash={r['month']:float(r['outlays']) for r in table('treasury')}
for m,r in M.items():
    for value,col in [(cash[m],'outlays'),(grants[m],'awards'),(multi[m],'myf_usd'),
                      (new[m],'new_rp'),(new_multi[m],'new_rp_myf'),(s10[m],'s10')]:
        eq(value,r[col])
    if r['higher']:
        higher=sum(sum(cohort[k,g] for k in months(m))>sum(cohort[k,g] for k in months(m,3,12)) for g in ids)
        eq(higher,r['higher'])
showpass('Treasury amounts, NIH scope, types, multiyear funding, S10 and the fixed 50-recipient panel')
nsf=Counter();nsfid=set()
for r in table('nsf_awards'):
    assert r['agency']=='NSF' and r['id'] not in nsfid and r['month']==r['award_date'][:7]
    nsfid.add(r['id']);nsf[r['month']]+=1
obligation=defaultdict(Counter);actions=Counter();key=set()
for r in table('contracts'):
    assert r['department'] in ('HHS','VA') and r['psc']=='6640' and r['action'][:7]==r['month']
    k=(r['key'],r['mod'],r['action']);assert k not in key
    key.add(k);actions[r['month']]+=1
    obligation[r['department']][r['month']]+=float(r['obligation'])
for r in table('contracts_audit'):
    m=r['month']
    eq(actions[m],r['api_actions'])
    eq(obligation['HHS'][m]+obligation['VA'][m],r['api_net'],.015)
    eq(nsf[m],M[m]['nsf'])
showpass('NSF records and signed HHS and VA transactions tied to all monthly API totals')
paper={};screened=Counter();hit=set()
for r in table('papers'):
    p=r['pmid'];m=r['month']
    assert p not in paper and r['edat'][:7]==m
    ok=(r['notice']=='FALSE' and r['preprint']=='FALSE' and r['has_product_or_theme']=='TRUE')
    assert ok==(r['in_panel']=='TRUE')
    paper[p]=(m,ok)
    if ok:screened[m]+=1
queries={r['ID']:r['Scope'] for r in table('query_definitions')}
topics=defaultdict(Counter)
for r in table('pubmed_hits'):
    p=r['pmid'];q=r['ID']
    assert (p,q) not in hit
    hit.add((p,q))
    m,ok=paper[p]
    if ok and queries[q]!='Institution':topics[q][m]+=1
assert set(paper)=={p for p,q in hit}
for r in table('topic_monthly'):
    eq(r['screened'],topics[r['ID']][r['month']])
controls=list(table('pubmed_controls'))
assert set(queries)=={r['ID'] for r in controls} and not any(int(r['only_search'])+int(r['only_xml']) for r in controls)
for r in table('featured'):
    if r['pmid']:assert paper[r['pmid']]==(end,True)
showpass('All topic counts, unique PMIDs, date checks and featured studies')
# Independently recompute the full European chart from individual recipient and award rows.
cut=months(end,1,2)[0]
euwindow=months(cut,48)
eu={r['month']:r for r in table('europe_monthly')}
assert sorted(eu)==euwindow
eugov,health,uk,rec,ukn,bb,mr,unnamed=[Counter() for _ in range(8)]
countries=set("AT BE BG HR CY CZ DK EE FI FR DE EL HU IE IT LV LT LU MT NL PL PT RO SK SI ES SE".split())
allhealth=Counter()
healthprojects=defaultdict(set)
healthorgs=defaultdict(set)
participant=Counter()
country_totals=Counter();project_map=defaultdict(set);institution_map=defaultdict(set);included=set()
for r in table('cordis_allocations'):
    m=r['ecSignatureDate'][:7]
    assert (m in eu)==(r['reason']=='In scope')
    if m not in eu:continue
    assert r['month']==m and r['country'] in countries
    sector=r['activityType']
    assert sector in ('HES','REC')
    amount=float(r['netEcContribution']);assert amount>0
    keyid=(r['projectID'],r['organisationID'],r['order'])
    assert keyid not in included
    included.add(keyid)
    group=(m,r['country'],sector)
    country_totals[group]+=amount
    project_map[group].add(r['projectID']);institution_map[group].add(r['organisationID'])
    if r['health']=='TRUE':
        allhealth[m]+=amount
        healthprojects[m].add(r['projectID'])
        healthorgs[m].add(r['organisationID'])
        participant[m,r['country'],r['organisationID']]+=amount
    if sector=='HES':
        eugov[m]+=amount
        if r['health']=='TRUE': health[m]+=amount
    else:rec[m]+=amount
cs=set()
for r in table('eu_country_months'):
    group=(r['month'],r['country'],r['activityType'])
    assert group not in cs
    cs.add(group)
    eq(country_totals[group],r['eur'],.01)
    eq(len(project_map[group]),r['projects']);eq(len(institution_map[group]),r['institutions'])
assert len(cs)==27*48*2
refs=set()
for r in table('uk_awards'):
    m=r['startDate'][:7]
    code=r['financeAwardId'].removeprefix('UKRI/').split('/')[0]
    assert code in ('MR','BB') and code==r['code']
    assert r['financeAwardId'] not in refs
    refs.add(r['financeAwardId'])
    ok=(m in eu and r['country']=='United Kingdom' and r['type']=='Academic' and
        r['financeAwardId'].endswith('/1') and r['grantCategory'] in ('Research Grant','Research and Innovation') and
        float(r['totalGrantValue'] or 0)>0)
    assert ok==(r['reason']=='In scope')
    if not ok:continue
    v=float(r['totalGrantValue'])
    uk[m]+=v;ukn[m]+=1
    if code=='BB':bb[m]+=v
    if code=='MR':mr[m]+=v
    if r['fundingOrgName']=='UKRI Funder Unavailable':unnamed[m]+=v
for m,r in eu.items():
    for c,col in [(eugov,'eu_eur'),(health,'health_eur'),(rec,'rec_eur'),(uk,'uk_gbp'),(ukn,'starts'),
                  (mr,'mr_gbp'),(bb,'bb_gbp'),(unnamed,'unlabelled_gbp')]:eq(c[m],r[col],.01)
annual=defaultdict(dict)
for r in table('eurostat_herd'):
    assert r['frequency']=='A' and r['sector']=='HES' and r['country'] in countries
    if r['year']<end[:4]:annual[r['year'],r['source']][r['country']]=float(r['eur'])
yrs=sorted({y for y,k in annual if k=='TOTAL' and set(annual[y,k])==countries})
base=yrs[-1];mix=max(y for y in yrs if set(annual[y,'GOV'])==countries)
for r in table('europe_countries'):
    g=r['country']
    assert r['herd_year']==base and r['mix_year']==mix
    eq(r['herd_share'],annual[base,'TOTAL'][g]/sum(annual[base,'TOTAL'].values()))
    eq(r['gov_share'],annual[mix,'GOV'][g]/annual[mix,'TOTAL'][g])
    eq(r['hes_eur'],sum(country_totals[m,g,'HES'] for m in months(cut,12)),.01)
showpass('EU27 allocation and institution counts, UK lead screens, 48 monthly flows and common-year Eurostat weights')
# Verify the domestic filters, legal participants and annual statuses from source-level exports.
from statistics import median
groups=defaultdict(list)
entities={(r["recipient"],r["city"]):r["id"] for r in table("de_lookup") if r["recipient"]}
five={"DKFZ","MDC","HMGU","HZI","DZNE"}
all_ids=set()
for r in table("de_grants"):
    m=r["start"][:7]; money=float(r["eur"]); keyid=r["reference"]
    assert keyid not in all_ids and m==r["month"];all_ids.add(keyid)
    ok=(m in eu and r["code"].startswith("AA") and r["country"]=="Deutschland" and
        r["route"]=="Direkte Projektförderung" and money>0)
    assert ok==(r["reason"]=="In scope")
    inst=entities.get((r["recipient"],r["city"]),"");assert r["id"]==inst
    if ok:
        row=(m,money,keyid,r["recipient"],keyid)
        groups["DE"].append(row)
        if inst:groups[inst].append(row)
        if inst in five:groups["DE5"].append(row)
registry={}
with open("inputs/FR_registry_2026-12-16.csv",encoding="utf-8-sig",newline="") as stream:
    for r in csv.DictReader(stream,delimiter=";"):
        uid=r["numero_national_de_structure"]
        sire={s[:9] for s in r["siret_des_tutelles"].split(",") if len(s)==14}
        ins=("180036048" in sire)
        assert ins==("0755364Y" in r["uai_des_tutelles"].split(","))
        if "5" in r["code_domaine_scientifique"].split(",") and int(r["annee_de_creation"] or 9999)<2024:
            assert uid not in registry
            registry[uid]=(ins,len(sire)>1)
assert len(registry)==1453 and sum(i for i,_ in registry.values())==423
pr={r["project"]:r for r in table("fr_projects")}
partners=Counter();total=Counter();lab=defaultdict(list)
all_ids=set()
for r in table("fr_partner_awards"):
    m=r["start"][:7];money=float(r["eur"] or 0);keyid=r["reference"]
    project=r["project"];site=r["rnsr"]
    assert keyid not in all_ids and m in eu and pr[project]["start"]==r["start"]
    all_ids.add(keyid);partners[project]+=1;total[project]+=money
    ok=(site in registry and r["country"]=="France" and r["source"]=="ANR" and money>0)
    assert ok==(r["reason"]=="In scope")
    if ok:
        row=(m,money,project,site,keyid)
        groups["FR"].append(row);lab[site].append(row)
        assert registry[site][0]==(r["inserm"]=="TRUE")
        if registry[site][0]:groups["INS"].append(row)
for ref,r in pr.items():
    eq(total[ref],r["partners_eur"],.01);eq(partners[ref],r["partners"])
    stat=("No ANR project amount" if not r["project_eur"] else
          "Amounts differ" if abs(float(r["project_eur"])-total[ref])>.01 else "Reconciled")
    assert stat==r["flag"]
both=[("",months(cut,12)),("_prior",months(cut,12,12))]
sets=set()
for r in table("fr_lab_panel"):
    site=r["rnsr"];assert site not in sets;sets.add(site)
    assert (r["inserm"]=="TRUE",r["multiple"]=="TRUE")==registry[site]
    for suffix,dates in both:
        records=[row for row in lab[site] if row[0] in dates]
        eq(len(records),r["records"+suffix])
        eq(len({row[2] for row in records}),r["projects"+suffix])
        eq(sum(row[1] for row in records),r["eur"+suffix],.01)
assert sets==set(registry)
amounts=defaultdict(Counter)
gt={r["id"]:r for r in table("health_grants")}
for series,r in gt.items():
    for m,v,*_ in groups[series]:amounts[series][m]+=v
    for suffix,dates in both:
        records=[row for row in groups[series] if row[0] in dates]
        values=[row[1] for row in records];gross=math.fsum(values)
        eq(len(records),r["records"+suffix]);eq(gross,r["eur"+suffix],.01)
        eq(len({row[2] for row in records}),r["projects"+suffix])
        eq(len({row[3] for row in records}),r["units"+suffix])
        if values:
            eq(median(values),r["median_eur"+suffix])
            eq(max(values),r["top_eur"+suffix])
            eq(gross-max(values),r["ex_largest_eur"+suffix],.01)
            eq(max(values)/gross,r["top_share"+suffix])
for r in table("health_monthly"):
    m=r["month"];v=amounts[r["id"]]
    eq(v[m],r["eur"],.01)
    if set(months(m,12))<=set(eu):eq(day_totals(v,m,12),r["eur_12m"],.01)
    else:assert not r["eur_12m"]
rows=[r for r in table('figure_tables') if r["figure"]=="10"]
assert len(rows)==7
for lag,side in [(0,'current'),(12,'prior')]:
    per=months(cut,12,lag)
    total=sum(allhealth[m] for m in per)
    hers=sum(health[m] for m in per)
    expected=[total/1e6,hers/1e6,(total-hers)/1e6,
              len(set.union(*(healthprojects[m] for m in per))),len(set.union(*(healthorgs[m] for m in per)))]
    for ix,val in zip([1,3,4,5,6],expected):eq(rows[ix][side],val)
de={(r["year"],r["id"]):r for r in table("de_institutional")}
for r in table("de_comparison"):
    ids=(five|{"BIH"}) if r["id"]=="DE6" else [r["id"]]
    for year,field in [(r["year"],"total"),(r["prior_year"],"prior")]:
        parts=[de[year,k] for k in ids]
        assert all(p["basis"]==r["basis"] for p in parts)
        eq(sum(float(p["total"]) for p in parts),r[field],.01)
        for p in parts:assert abs(float(p["states"])+float(p["federal"])-float(p["total"]))<=100001
fr={(r["id"],r["programme"],r["category"]):r for r in table("fr_budget_lines")}
for r in fr.values():
    eq(r["plf_eur"],r["detail_eur"],.01);eq(int(r["lfi_year"])+1,r["plf_year"])
for r in table("fr_comparison"):
    lines=([fr["INCa","172","Transfer"],fr["INCa","204","Operating subsidy"]] if r["tag"]=="INCa_both"
           else [fr[r["id"],r["programme"],r["category"]]])
    for k in ("lfi_eur","plf_eur"):eq(sum(float(a[k]) for a in lines),r[k],.01)
pay=list(table("fr_payments"));eq(sum(float(r["eur"]) for r in pay[:3]),pay[3]["eur"],.01)
gov={(r["country"],r["year"],r["objective"]):r for r in table("health_gbard")}
cb={r["country"]:r for r in table("health_countries")}
assert set(cb)==countries|{"EU27_2020"}
for country,r in cb.items():
    y=r["year"];last=str(int(y)-1)
    now=gov[country,y,"NABS07"];earlier=gov[country,last,"NABS07"]
    assert now["flag"]==r["flag"] and earlier["flag"]==r["prior_flag"]
    eq(now["eur"],r["eur"]);eq(earlier["eur"],r["prior_eur"])
    eq(float(now["eur"])/float(gov[country,y,"TOTAL"]["eur"]),r["health_share"])
panel={r["organisationID"]:r for r in table("horizon_institutes")}
assert len(panel)==16 and len({r["country"] for r in panel.values()})==9
fund=defaultdict(list);proj=Counter()
for r in table("cordis_allocations"):
    oid=r["organisationID"]
    if oid in panel and r["month"] in eu:
        assert r["country"]==panel[oid]["country"]
        fund[oid].append((r["month"],float(r["netEcContribution"]),r["projectID"],r["health"]=="TRUE"))
        proj[oid,r["projectID"],r["order"]]+=1
assert proj==Counter((r['organisationID'],r['projectID'],r['order']) for r in table('horizon_institute_projects'))
for oid,r in panel.items():
    for suffix,dates in both:
        records=[x for x in fund[oid] if x[0] in dates]
        eq(sum(x[1] for x in records),r["eur"+suffix],.01)
        eq(sum(x[1] for x in records if x[3]),r["health_eur"+suffix],.01)
        eq(len({x[2] for x in records}),r["grants"+suffix])
imap=set()
for r in table("horizon_institute_months"):
    oid=r["organisationID"];m=r["month"]
    assert (oid,m) not in imap and m in eu and oid in panel
    imap.add((oid,m))
    eq(sum(x[1] for x in fund[oid] if x[0]==m),r['eur'],.01)
assert len(imap)==16*48
showpass('German and French grant windows, fixed laboratory roster, institute budgets, GBARD and 16 participant histories')

files={}
html=first('*.html').read_text(encoding='utf-8')
for i in range(1,11):
    f=next(f for f in (art/'data').glob(f'{i:02}_*.csv') if not f.stem.endswith('_table'))
    values=list(read(f));files[i]=values
    assert base64.b64encode(f.read_bytes()).decode() in html
    png=art/'png'/(f.stem+'.png');svg=art/'svg'/(f.stem+'.svg')
    assert png.read_bytes()[:8]==b'\x89PNG\r\n\x1a\n'
    assert ET.parse(svg).getroot().tag.endswith('svg') and base64.b64encode(svg.read_bytes()).decode() in html
    assert base64.b64encode((f.parent/(f.stem+'_table.csv')).read_bytes()).decode() in html
    if i not in (5,8):assert [r['period'] for r in values]==months(cut if i==10 else end,len(values))
    for r in values:
        m=r['period']
        if i in (1,6):
            x,scale=(cash,1e9) if i==1 else (nsf,1)
            eq(r['latest'],x[m]/scale);eq(r['prior'],x[prev(m)]/scale)
        if i==2:
            eq(r['multiyear'],multi[m]/1e9);eq(r['other'],(grants[m]-multi[m])/1e9)
        if i==3:eq(r['records'],screened[m])
        if i==4:
            eq(r['multiyear'],day_totals(new_multi,m))
            eq(r['other'],day_totals(new,m)-day_totals(new_multi,m))
        if i==7:
            for k in ('HHS','VA'):eq(r[k],day_totals(obligation[k],m)/1e6)
        if i==8:
            q=next(z['ID'] for z in table('chart_topics') if z['Label']==m and z['Chart']=='Themes')
            eq(r['prior'],day_totals(topics[q],prev(end)))
            eq(r['latest'],day_totals(topics[q],end))
        if i==10:
            for series,k in [(eugov,'eu27_yoy'),(allhealth,'health_yoy'),(uk,'uk_yoy')]:
                eq(day_totals(series,m,12)/day_totals(series,prev(m),12)-1,r[k])
        if i==9:
            for q in set(r)-{'period'}:eq(r[q],day_totals(topics[q],m))
for r in list(table("figure_tables")):
    if r["figure"]=="10":
        assert r["unit"] in ("eurB","eurM","gbpM","count")
assert first("*European_Academic_Funding*.pdf").read_bytes().startswith(b"%PDF")
assert first("*Health_Institute_Funding*.pdf").read_bytes().startswith(b"%PDF")
assert all(name+'.csv' in html for name in ['EU27_exposure','UK_grants','Health_grants','Health_monthly','German_institutes','French_institutes','French_investment','Inserm_plan','Horizon_institutes','Institute_history','Health_budgets'])
for label,lag in [('latest',0),('prior',12)]:
    included=months(end,12,lag)
    cats=[r['period'] for r in files[5]]
    counts=Counter(r['technology'] if r['technology'] in cats else 'All other' for r in table('s10_grants') if r['month'] in included)
    for r in files[5]:eq(r[label],counts[r['period']])
for r in table('figure_tables'):
    if r['prior'] and r['current'] and float(r['prior'])>0:
        eq(float(r['current'])/float(r['prior'])-1,r['yoy'])
    else:assert not r['yoy']
showpass('All ten plotted series, year-over-year calculations, artwork and HTML downloads')
# Check country funding without using the R grouping or aggregation code.
def unique_country(name):
    r=list(table(name))
    assert len(r)==27 and {x['country'] for x in r}==countries,name
    return {x['country']:x for x in r}
horiz=unique_country('health_country_totals')
example=unique_country('health_examples')
local=unique_country('local_institutes')
assert len({r['organisationID'] for r in example.values()})==27
for lag,suffix in [(0,'now'),(12,'prior')]:
    per=months(cut,12,lag)
    bycountry=Counter()
    bypic=Counter()
    recips=defaultdict(set)
    for (m,c,pic),v in participant.items():
        if m not in per:continue
        bycountry[c]+=v
        bypic[pic]+=v
        recips[c].add(pic)
    for c in countries:
        eq(bycountry[c],horiz[c]['eur_'+suffix],.01)
        eq(len(recips[c]),horiz[c]['orgs_'+suffix])
        assert local[c]['organisationID']==example[c]['organisationID']
        if example[c]['eur_'+suffix]:
            eq(bypic[example[c]['organisationID']],example[c]['eur_'+suffix],.01)
yr=unique_country('eu27_summary')
cells={}
for r in table('eu27_values'):
    i=(r['country'],r['year'],r['sector'],r['detail'])
    assert i not in cells
    cells[i]=float(r['eur']) if r['eur'] else None
for c,r in yr.items():
    for field,detail,yy in [('public_both','GOV','year'),('total_both','TOTAL','year'),
                             ('medical_both','FORD3','year'),('equipment_both','CAP_INSTRM','year'),
                             ('recent_total','TOTAL','total_year')]:
        v=[cells.get((c,r[yy],m,detail)) for m in ['HES','GOV']]
        if None in v:assert not r[field]
        else:eq(sum(v),r[field],.01)
    eq(float(r['public_both'])/float(r['total_both']),r['public_share'])
csums=defaultdict(Counter)
fields=defaultdict(Counter)
groups=defaultdict(Counter)
for r in table('cohesion_lines'):
    assert r['field'] in ('004','008','012') and r['fund'] in ('ERDF','JTF')
    pk=(r['period'],r['country'])
    group=pk+(r['field'],)
    groups[group]['records']+=1
    for metric in ('plan','selected','declared'):
        v=float(r[metric])
        csums[pk][metric]+=v
        groups[group][metric]+=v
    fields[pk][r['field']]+=float(r['selected'])
for r in table('cohesion_checks'):
    assert r['match']=='TRUE'
    g=groups.pop((r['period'],r['country'],r['field']))
    for k,v in g.items():eq(v,r[k+'_api'],.015)
assert not groups
for c,r in unique_country('cohesion_countries').items():
    pk=(r['period'],c)
    for k,v in csums[pk].items():eq(v,r[k],.015)
    eq(csums[pk]['selected']-csums[r['prior_period'],c]['selected'],r['delta_selected'],.015)
    for code,keyname in zip(['004','008','012'],['fixed_selected','intangibles','activity']):
        if code not in fields[pk]:assert not r[keyname]
        else:eq(fields[pk][code],r[keyname],.015)
national=unique_country('national_countries')
tested=Counter()
values=Counter()
for r in table('national_data'):
    keyname=(r['series'],r['currency'],r['period'])
    if r['amount']:
        values[keyname]+=float(r['amount'])
        tested[keyname]+=1
for r in table('national_comparisons'):
    if r['primary']=='TRUE':assert r==national[r['country']]
    if r['country'] in ('DE','FR'):
        eq(r['value'],gt[r['country']]['eur'],.01)
        eq(r['prior'],gt[r['country']]['eur_prior'],.01)
        continue
    if r['loaded']=='FALSE':
        assert not r['value'] and not r['prior'] and r['message']
        continue
    for period_key,value_key in [('period','value'),('prior_period','prior')]:
        p=r[period_key]
        if not p:
            assert not r[value_key]
            continue
        ps=months(p,12) if r['frequency']=='Rolling year' else [p]
        keys=[(r['series'],r['currency'],i) for i in ps]
        assert sum(tested[k] for k in keys)>0
        eq(sum(values[k] for k in keys),r[value_key],.01)
    if r['yoy']:
        assert int(r['period'][:4])-int(r['prior_period'][:4])==1 and r['period'][4:]==r['prior_period'][4:]
        eq(float(r['value'])/float(r['prior'])-1,r['yoy'])
assert all(r['url'].startswith('https://') and re.fullmatch('[0-9a-f]{64}',r['sha256']) for r in table('national_files'))
aliases=defaultdict(set)
for r in table('local_keys'):aliases[r['country']].add(r['key'])
matched=Counter()
for r in table('national_data'):
    c=r['country']
    a=local[c]
    if not (a['period'] and r['series']==a['series'] and r['amount']):continue
    k=r['institution_id'] if a['method']=='ID' else r['institution']
    if k not in aliases[c]:continue
    for side,label in [('period','value'),('prior_period','prev')]:
        p=a[side]
        if p and r['period'] in (months(p,12) if len(p)==7 else [p]):
            matched[c,label]+=float(r['amount'])
for (c,k),val in matched.items():eq(local[c][k],val,.01)
for c,r in local.items():
    if r['value'] and c not in ('DE','FR'):assert (c,'value') in matched
showpass('EU27 member states, allocation shares, institutional matches, national programmes and cohesion costs')

def verify_eu_workbook(z):
    sheets=[s.get('name') for s in ET.fromstring(z.read('xl/workbook.xml')).findall('.//{*}sheet')]
    assert sheets[0]=='EU27 view' and 'Local institutes' in sheets and 'EU charts' in sheets
    view=ET.fromstring(z.read("xl/worksheets/sheet1.xml"))
    assert len(view.findall('.//{*}c/{*}f'))==44
    dropdown=view.find('.//{*}dataValidation')
    assert dropdown.get('sqref')=='B5' and set(dropdown.findtext('{*}formula1').strip('"').split(','))=={r['name'] for r in yr.values()}
    cells={}
    labels=[''.join(el.itertext()) for el in ET.fromstring(z.read("xl/sharedStrings.xml"))]
    grid=ET.fromstring(z.read(f"xl/worksheets/sheet{sheets.index('EU charts')+1}.xml"))
    for el in grid.findall('.//{*}c'):
        t=el.findtext('{*}v')
        if t is not None:cells[el.get('r')]=labels[int(t)] if el.get('t')=='s' else t
    for i in [1,2]:
        chart=ET.fromstring(z.read(f'xl/charts/chart{i}.xml'))
        series=chart.findall('.//{*}ser')
        assert len(series)==2
        for seriesel in series:
            for parent in ('tx','cat','val'):
                e=seriesel.find('{*}'+parent)
                formula=e.find('.//{*}f').text
                ref=re.match(r"'EU charts'!\$([A-Z]+)\$(\d+)",formula)
                assert ref
                col,fst=ref.groups()
                for off,v in enumerate(e.findall('.//{*}pt/{*}v')):
                    actual=cells[col+str(int(fst)+off)]
                    if parent=='val':eq(actual,v.text)
                    else:assert actual==v.text
    showpass('EU27 spreadsheet dropdown, country formulas and native chart references')


def check_office(f):
    with ZipFile(f) as z:
        assert z.testzip() is None
        members=set(z.namelist())
        for name in members:
            if name.endswith(('.xml','.rels')):
                xml=ET.fromstring(z.read(name))
                if name.endswith('.rels'):
                    for el in xml:
                        if el.get('TargetMode')=='External':continue
                        path=posixpath.normpath(posixpath.join(posixpath.dirname(posixpath.dirname(name)),el.get('Target'))).lstrip('/')
                        assert path in members,(name,path)
        if f.suffix=='.docx':
            assert len([m for m in members if m.startswith('word/media/') and m.endswith('.png')])==10
            return
        if f.name.startswith("EU27_"):
            verify_eu_workbook(z)
            return
        raise ValueError(f)
for f in (first('*.docx'),first('EU27_*.xlsx')):check_office(f)
showpass('Office XML, relationships, separate EU workbook and Word figures')
print('Validated',end,'with',len(app),'applications,',len(paper),'articles and',len(key),'contract actions.')

