import glob,json,statistics,collections,sys
data=collections.defaultdict(list)
for f in glob.glob(sys.argv[1]+'/measure-*.jsonl'):
 for line in open(f):
  x=json.loads(line);data[(x['workload'],x['classified'])].append(x)
for k,vs in sorted(data.items()):
 t=sorted(v['latency_ms'] for v in vs)
 print(*k,len(t),round(statistics.median(t),3),round(t[int(.95*len(t))],3),vs[0]['selects'],vs[0]['decodes'],max(v['process_hwm_kib'] for v in vs), round(max([p for v in vs for p in v['gc_pauses_ms']] or [0]),2))
