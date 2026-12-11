"""Generate reproducible orders, payments, refunds and expense fixtures in USD."""
from pathlib import Path
from datetime import date, timedelta
import random, csv
ROOT=Path(__file__).resolve().parents[1]
cats=['International freight','Customs brokerage','Local delivery','Storage',
      'Packaging','Fulfillment','Advertising','Software','Return shipping','Supplies']
def generate():
    rng=random.Random(73148)
    orders=[]; refunds=[]; ledger=[]; costs=[]
    def post(kind, key, oid, day, cents, lag=None, fee=None):
        if lag is None:
            lag=rng.choices([0,1,2,3,4,5],[82,11,4,1.7,0.8,0.5])[0]
        if fee is None:
            fee=0 if cents<0 else 25+(cents*27+500)//1000
        ledger.append([f'L{len(ledger)+1:05d}',kind,key,oid,
                       day+timedelta(days=lag),cents,fee,cents-fee])
    def sale(oid,day,cents):
        orders.append([oid,day,'paid',cents])
    def credit(rid,oid,day,cents,state='completed'):
        refunds.append([rid,oid,day,state,cents])
    # Deliberate boundary cases. The other rows use the seeded distributions below.
    a,b=date(2025,4,1),date(2025,5,1)
    sale('S1001',a-timedelta(days=1),12700)
    post('sale','S1001','S1001',a-timedelta(days=1),12700,2)
    sale('S1002',a+timedelta(days=15),8500)
    post('sale','S1002','S1002',a+timedelta(days=15),8100,0)
    for rid,day,want,got in [('R101',b,900,500),('R102',b+timedelta(days=2),1100,1100)]:
        credit(rid,'S1002',day,want)
        post('refund',rid,'S1002',day,-got,0)
    sale('S1003',b,12000)
    for amt in [7000,5000]:post('sale','S1003','S1003',b,amt,0)
    for rid,offset in [('R103',4),('R104',9)]:
        day=b+timedelta(days=offset);credit(rid,'S1003',day,1500)
        post('refund',rid,'S1003',day,-1500,0)
    sale('S1004',b-timedelta(days=1),6430)
    post('sale','S1004','S1004',b-timedelta(days=1),6430,2)
    sale('S1005',b+timedelta(days=29),4590)
    post('sale','S1005','S1005',b+timedelta(days=29),4590,0)
    post('sale','S1005','S1005',b+timedelta(days=29),4590,3)
    for k in range(6,2096):
        oid=f'S{1000+k}'
        day=a+timedelta(days=rng.randrange(61))
        amount=rng.choice([1299,1999,2490,3390,4195,4950,6950,8995,11950])*rng.choices([1,2,3],[72,23,5])[0]+rng.choice([0,0,0,495,695])
        if rng.random()<0.036:
            orders.append([oid,day,'void',amount]);continue
        sale(oid,day,amount)
        t=rng.random()
        if t<.004:continue
        actual=amount
        if t<.010:actual+=rng.choice([-695,-495,-300,500,750])
        if rng.random()<.045:
            first=actual*60//100
            post('sale',oid,oid,day,first);post('sale',oid,oid,day,actual-first)
        else:post('sale',oid,oid,day,actual)
        if rng.random()<.136:
            left=amount
            for n in range(rng.choice([1,1,1,1,2])):
                when=day+timedelta(days=rng.randint(3,19)+n*4)
                if when>=date(2025,6,1) or not left:break
                amt=min(left,rng.choice([495,750,990,1200,1595,amount]))
                rid=f'R{101+len(refunds):04d}'
                state=rng.choices(['completed','pending','failed'],[90,7,3])[0]
                credit(rid,oid,when,amt,state)
                if state=='completed':
                    left-=amt
                    if rng.random()>.017:post('refund',rid,oid,when,-amt)
    # Unlinked statement rows must survive the match.
    for k,(dt,amt) in enumerate([(a,2320),(a,5195),(b,4800),(b,1749)]):
        oid=f'U{7000+k}';post('sale',oid,oid,dt+timedelta(days=8+k),amt,0)
    # Overlapping file extracts replay exact entry IDs, including one split capture.
    ledger += [ledger[4][:]]+[r[:] for r in rng.sample(ledger[10:],26)]
    for month in [4,5]:
        for cat,frequency,base in zip(cats,[3,2,52,2,10,21,31,6,26,9],
                                       [155000,38000,12300,99500,15400,19600,19900,8500,2360,4100]):
            for j in range(frequency+rng.randrange(4)):
                posted=date(2025,month,rng.randint(1,28))
                costs.append([f'E{len(costs)+1:04d}',posted,cat,
                              'void' if rng.random()<.026 else 'posted',
                              rng.randint(base//2,base*3//2)])
    tables=[
        ('orders','order_id,activity_on,order_state,due_cents',orders),
        ('refunds','refund_id,order_id,activity_on,refund_state,amount_cents',refunds),
        ('processor','line_no,entry_id,kind,ref_id,order_id,posted_on,gross_cents,fee_cents,net_cents',
            [[j]+row for j,row in enumerate(ledger,1)]),
        ('expenses','expense_id,posted_on,category,expense_state,amount_cents',costs)]
    (ROOT/'data').mkdir(exist_ok=True)
    for name,header,rows in tables:
        with (ROOT/'data'/f'{name}.csv').open('w',newline='',encoding='utf-8') as fh:
            w=csv.writer(fh,lineterminator='\n')
            w.writerow(header.split(',')); w.writerows(rows)
        print(name,len(rows))
if __name__=='__main__':generate()
