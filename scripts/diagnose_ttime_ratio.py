"""Inspect requested centre pairs, OMX times/boardings, and exported network differences."""
from pathlib import Path
import json
import re
import heapq
from collections import defaultdict
import h5py
import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
PAIRS = [(4075,2151),(8315,12263),(14004,4492),(14004,1225),(9301,2282),(12263,8315),(4075,4333),(4075,9301),(2370,9301),(2282,9301),(2151,4075)]
SCENARIOS = ['Vertailupohja_2045_H51','Suunnitelmaluonnos_2045_H51']
MAL = Path.home()/'Helsingin Seudun liikenne - Kuntayhtymä/EXT-MAL 2027 - Vaikutusten arviointi'
NETWORKS = [MAL/'02_Vertailupohja_2045_Ve0/2045_ve0_20261116', MAL/'08_Suunnitelmaskenaario/2045_veSuunnitelma_20261116']

def lines(folder):
    result={}; current=None
    for line in next(folder.glob('transit_lines_*.txt')).read_text(encoding='cp1252').splitlines():
        m=re.match(r"a'([^']+)'\s+(\w)\s+(\d+)\s+([\d.]+)\s+([\d.]+)\s+'([^']*)'",line)
        if m:
            key,mode,veh,hw,speed,desc=m.groups()
            current={'id':key,'mode':mode,'vehicle':veh,'headway':float(hw),'speed':float(speed),'description':desc,'nodes':[],'segments':[]}
            result[key]=current
        elif current and re.match(r'^\s+\d+',line):
            current['nodes'].append(int(line.split()[0]));current['segments'].append(line.strip())
    for line in next(folder.glob('extra_transit_lines_*.txt')).read_text(encoding='utf-8-sig').splitlines():
        m=re.match(r"'([^']+)'\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)",line)
        if m and m[1].strip() in result:
            result[m[1].strip()]['hw_periods']=list(map(float,m.groups()[1:]))
    return result

def network_differences(out):
    base,plan=map(lines,NETWORKS)
    changes=[]
    for key in sorted(base.keys()|plan.keys()):
        a,b=base.get(key),plan.get(key)
        if a!=b:
            changes.append({'id':key,'base':a,'plan':b})
            print('LINE',key, a and a['description'], b and b['description'], 'HW',a and a.get('hw_periods'),b and b.get('hw_periods'),'path_change',bool(a and b and a['nodes']!=b['nodes']),'segment_change',bool(a and b and a['segments']!=b['segments']))
    (out/'line_differences.json').write_text(json.dumps(changes,ensure_ascii=False,indent=2),encoding='utf-8')

def link_differences(out):
    frames=[pd.read_csv(ROOT/'results'/s/'links.txt',sep='\t').set_index(['node_i','node_j']) for s in SCENARIOS]
    a,b=frames
    columns=['modes','length','num_lanes','volume_delay_func','@bus_aht','transit_cap_total_aht','@car_time_aht','@car_time_pt']
    joint=a[columns].join(b[columns],lsuffix='_base',rsuffix='_plan',how='outer')
    mask=pd.Series(False,index=joint.index)
    for c in columns[:6]: mask|=joint[c+'_base'].ne(joint[c+'_plan'])
    joint[mask].to_csv(out/'changed_link_supply.csv',encoding='utf-8-sig')
    def graph_for(frame):
        graph=defaultdict(list)
        for (i,j),row in frame.iterrows():
            if 'c' in row['modes']:graph[i].append((j,float(row['@car_time_aht'])))
        return graph
    def shortest(graph,start,end):
        dist={start:0.};prev={};q=[(0.,start)]
        while q:
            d,i=heapq.heappop(q)
            if d>dist[i]:continue
            if i==end:break
            for j,t in graph[i]:
                nd=d+t
                if nd<dist.get(j,float('inf')):dist[j]=nd;prev[j]=i;heapq.heappush(q,(nd,j))
        path=[];j=end
        while j!=start:i=prev[j];path.append((i,j));j=i
        return list(reversed(path))
    graphs=[graph_for(frame) for frame in frames]
    road=[];new_routes=[]
    for start,end in PAIRS:
        path=shortest(graphs[0],start,end)
        for edge in shortest(graphs[1],start,end):
            if edge not in a.index:
                z=b.loc[edge]
                new_routes.append({'origin':start,'destination':end,'i':edge[0],'j':edge[1],'geometry':z.Link,'length':z.length,'plan_time':z['@car_time_aht']})
        for edge in path:
            if edge in b.index:
                x,y=a.loc[edge],b.loc[edge]
                road.append({'origin':start,'destination':end,'i':edge[0],'j':edge[1],'geometry':x.Link,'base_aht':x['@car_time_aht'],'plan_aht':y['@car_time_aht'],'delta_aht':y['@car_time_aht']-x['@car_time_aht'],'base_pt':x['@car_time_pt'],'plan_pt':y['@car_time_pt'],'base_lanes':x.num_lanes,'plan_lanes':y.num_lanes,'base_vdf':x.volume_delay_func,'plan_vdf':y.volume_delay_func})
    pd.DataFrame(road).to_csv(out/'car_route_link_comparison.csv',index=False,encoding='utf-8-sig')
    pd.DataFrame(new_routes).to_csv(out/'new_links_on_plan_routes.csv',index=False,encoding='utf-8-sig')

def main():
    centers = pd.read_csv(ROOT/'data/centers.tsv', sep='\t').set_index('level').label.to_dict()
    rows=[]
    for i,j in PAIRS:
        row={'origin':centers[i],'destination':centers[j]}
        for suffix,s in zip(['base','plan'],SCENARIOS):
            for period in ['aht','pt']:
                with h5py.File(ROOT/'results'/s/'Matrices'/f'time_{period}.omx') as f:
                    ids=list(f['lookup/zone_number'][:]); a,b=ids.index(i),ids.index(j)
                    for key in ['car_work','transit_work_uncongested','transit_work','transit_transit_work_avg_boardings']:
                        row[f'{key}_{period}_{suffix}']=float(f['data'][key][a,b])
        row['ratio_change_pct']=100*((row['transit_work_uncongested_aht_plan']/row['car_work_aht_plan'])/(row['transit_work_uncongested_aht_base']/row['car_work_aht_base'])-1)
        row['transit_delta']=row['transit_work_uncongested_aht_plan']-row['transit_work_uncongested_aht_base']
        row['car_delta']=row['car_work_aht_plan']-row['car_work_aht_base']
        row['transit_pct']=100*(row['transit_work_uncongested_aht_plan']/row['transit_work_uncongested_aht_base']-1)
        row['car_pct']=100*(row['car_work_aht_plan']/row['car_work_aht_base']-1)
        rows.append(row)
    out=ROOT/'results/ttime_ratio_diagnosis';out.mkdir(exist_ok=True)
    pd.DataFrame(rows).to_csv(out/'pairs.csv', index=False,encoding='utf-8-sig')
    print(pd.DataFrame(rows).to_string(index=False))
    network_differences(out)
    link_differences(out)

if __name__=='__main__': main()
