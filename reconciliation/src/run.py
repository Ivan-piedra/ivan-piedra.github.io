"""E-commerce reconciliation on synthetic inputs. Python 3.10+, standard library."""
from pathlib import Path
from datetime import date, timedelta
import csv, sqlite3, sys

ROOT = Path(__file__).resolve().parents[1]
SCHEMA = {
    'orders': 'order_id,activity_on,order_state,due_cents',
    'refunds': 'refund_id,order_id,activity_on,refund_state,amount_cents',
    'processor': 'line_no,entry_id,kind,ref_id,order_id,posted_on,gross_cents,fee_cents,net_cents',
    'expenses': 'expense_id,posted_on,category,expense_state,amount_cents',
    'windows': 'period_id,lag_days,period_start,period_end,cutoff'
}
def require(ok, message):
    if not ok:
        raise ValueError(message)

def windows():
    for start, end in [('2025-04-01','2025-05-01'),('2025-05-01','2025-06-01')]:
        for lag in [0,1,3,7]:
            yield (start[:7], lag, start, end, str(date.fromisoformat(end)+timedelta(days=lag)))

def numeric(k):
    return k.endswith('_cents') or k in ('lag_days','line_no')

def read(root=ROOT):
    data={'windows':list(windows())}
    for k,header in SCHEMA.items():
        if k=='windows':
            continue
        names=header.split(',')
        with (root/'data'/f'{k}.csv').open(encoding='utf-8',newline='') as fh:
            rows=csv.reader(fh)
            require(next(rows)==names, f'Unexpected header in {k}')
            data[k]=[]
            for n,r in enumerate(rows,2):
                require(len(r)==len(names) and all(x.strip() for x in r), f'Empty field in {k} at {n}')
                for field,x in zip(names,r):
                    if field.endswith('_on'):
                        require(date.fromisoformat(x).isoformat()==x,'Use ISO dates')
                data[k].append(tuple(int(x) if numeric(name) else x for name,x in zip(names,r)))
    return data

def validate(data):
    for k in ('orders','refunds','expenses','processor'):
        rows=data[k]
        require(rows and len({r[0] for r in rows})==len(rows),'Duplicate row key in '+k)
    orders={key:(day,state,value) for key,day,state,value in data['orders']}
    require(all(s in ('void','paid') and v>0 for _,s,v in orders.values()),'Invalid order')
    event_dates={('sale',k,k):v[0] for k,v in orders.items() if v[1]=='paid'}
    totals={}
    for rid,key,day,state,value in data['refunds']:
        require(key in orders and orders[key][1]=='paid' and day>=orders[key][0],f'Invalid parent for {rid}')
        require(state in ('completed','pending','failed') and value>0,'Invalid refund')
        if state=='completed':
            event_dates['refund',rid,key]=day
            totals[key]=totals.get(key,0)+value
            require(totals[key]<=orders[key][2],f'Excess store refunds for {key}')
    seen={}
    for line,eid,kind,ref,key,day,gross,fee,net in data['processor']:
        require(day>=event_dates.get((kind,ref,key),day),f'Posting precedes store activity for {eid}')
        payload=(kind,ref,key,day,gross,fee,net)
        require(seen.setdefault(eid,payload)==payload,f'Conflicting payload for {eid}')
        require((kind=='sale' and gross>0 and ref==key) or
                (kind=='refund' and gross<0), f'Invalid direction for {eid}')
        require(fee>=0 and gross-fee==net,f'Invalid net for {eid}')
    for key,day,category,state,value in data['expenses']:
        require(value>0 and state in ('posted','void'),'Invalid expense')
    return len(data['processor'])-len(seen)

def table_definition(key):
    names=SCHEMA[key].split(',')
    cols=[n+(' BIGINT' if numeric(n) else ' VARCHAR(64)')+' NOT NULL' for n in names]
    pk='period_id,lag_days' if key=='windows' else names[0]
    return f'CREATE TABLE rc_{key} ('+', '.join(cols)+f', PRIMARY KEY ({pk}));'

def sql_text(root=ROOT):
    return (root/'src/reconcile.sql').read_text(encoding='utf-8')

def connect(root=ROOT, data=None):
    if data is None:
        data=read(root)
    validate(data)
    db=sqlite3.connect(':memory:')
    for k,names in SCHEMA.items():
        db.execute(table_definition(k))
        marks=','.join('?' for name in names.split(','))
        db.executemany(f'INSERT INTO rc_{k} VALUES ({marks})',data[k])
    db.executescript(sql_text(root))
    return db

REPORTS={
 'cutoff_summary':'SELECT * FROM rc_summary ORDER BY period_id,lag_days',
 'review_queue':'''SELECT * FROM rc_review WHERE lag_days=3
 ORDER BY period_id, ABS(gap_cents) DESC, kind, ref_id, order_id''',
 'posting_bridge':'SELECT * FROM rc_bridge ORDER BY period_id',
 'expense_summary':'SELECT * FROM rc_costs ORDER BY period_id, cost_cents DESC, category'
}

def export(db,folder):
    folder.mkdir(exist_ok=True,parents=True)
    for name,q in REPORTS.items():
        cur=db.execute(q)
        with (folder/(name+'.csv')).open('w',encoding='utf-8',newline='') as f:
            w=csv.writer(f,lineterminator='\n')
            w.writerow([c[0] for c in cur.description]);w.writerows(cur)

def mysql_demo():
    # Only the bundled fixture is supported. Creates rc_* objects in an empty schema.
    # No live connections. Statements are emitted for review or local execution.
    data=read(); validate(data)
    def literal(x):
        if type(x) is int:return str(x)
        require(all(c.isascii() and (c.isalnum() or c in ' -_') for c in x),'Unsupported demo text')
        return "'"+x+"'"
    for k in SCHEMA:
        yield table_definition(k)
        rows=data[k]
        for j in range(0,len(rows),250):
            values=',\n'.join('('+','.join(map(literal,row))+')' for row in rows[j:j+250])
            yield f'INSERT INTO rc_{k} VALUES\n{values};'
    yield sql_text()
    for query in REPORTS.values():yield query+';'

if __name__=='__main__':
    if sys.argv[1:]==['--mysql']:
        print('\n'.join(mysql_demo()))
    elif not sys.argv[1:]:
        connection=connect()
        export(connection,ROOT/'results')
        for r in connection.execute(REPORTS['cutoff_summary']):print(*r)
        connection.close()
    else:raise SystemExit('Usage: python src/run.py [--mysql]')
