"""Run as python src/test_reconcile.py. No network or third-party packages."""
from collections import defaultdict
from copy import deepcopy
import csv, sqlite3, tempfile, unittest
from pathlib import Path
from run import ROOT, connect, read, validate, export, windows, mysql_demo, REPORTS

def independent(data, start, end, cutoff):
    # Two separate maps instead of the SQL union. Use only material visible by cutoff.
    expected = {('sale',k,k):(t,v) for k,t,state,v in data['orders']
                if state=='paid' and t<cutoff}
    expected.update({('refund',r,k):(t,-v) for r,k,t,state,v in data['refunds']
                     if state=='completed' and t<cutoff})
    seen=set()
    observed=defaultdict(int)
    for _,eid,kind,ref,oid,t,amount,_,_ in data['processor']:
        if t>=cutoff or eid in seen:continue
        seen.add(eid)
        key=(kind,ref,oid)
        when=expected[key][0] if key in expected else t
        if start<=when<end:observed[key]+=amount
    book={k:v for k,(t,v) in expected.items() if start<=t<end}
    return {k:(book.get(k,0),observed.get(k,0)) for k in set(book)|set(observed)}

class Checks(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.data=read()
        cls.db=connect(data=cls.data)

    @classmethod
    def tearDownClass(cls):
        cls.db.close()

    def test_every_key_at_every_cutoff(self):
        for period,lag,start,end,cutoff in windows():
            actual=self.db.execute('''SELECT kind,ref_id,order_id,expected_cents,observed_cents
                 FROM rc_checks WHERE period_id=? AND lag_days=?''',(period,lag)).fetchall()
            ref=independent(self.data,start,end,cutoff)
            self.assertEqual(len(actual),len(ref))
            self.assertEqual({r[:3]:r[3:] for r in actual},ref)

    def test_future_rows_are_not_needed(self):
        for period,lag,start,end,cut in windows():
            subset={k:[x for x in v if x[{'orders':1,'refunds':2,'processor':5,'expenses':1}[k]]<cut]
                    for k,v in self.data.items() if k!='windows'}
            subset['windows']=list(windows())
            short=connect(data=subset)
            q='SELECT * FROM rc_movement WHERE period_id=? AND lag_days=? ORDER BY kind,ref_id,order_id'
            self.assertEqual(self.db.execute(q,(period,lag)).fetchall(),
                             short.execute(q,(period,lag)).fetchall())
            short.close()

    def test_repeated_export_is_idempotent(self):
        d=deepcopy(self.data)
        d['processor'] += [(100000+i,)+r[1:] for i,r in enumerate(d['processor'][:50])]
        db=connect(data=d)
        for q in REPORTS.values():self.assertEqual(db.execute(q).fetchall(),self.db.execute(q).fetchall())
        db.close()
        self.assertEqual(validate(self.data),27)

    def test_conflicting_id_blocks_run(self):
        d=deepcopy(self.data)
        r=d['processor'][0]
        d['processor'].append((99999,)+r[1:6]+(r[6]+1,r[7],r[8]+1))
        with self.assertRaisesRegex(ValueError,'Conflicting payload'):validate(d)

    def test_bad_store_and_fee_controls(self):
        for name,idx,value in [('orders',3,-1),('refunds',4,999999),('refunds',1,'X'),
                               ('processor',8,21),('processor',5,'2023-01-01'),('expenses',4,0)]:
            d=deepcopy(self.data);r=list(d[name][0]);r[idx]=value;d[name][0]=tuple(r)
            with self.assertRaises(ValueError):validate(d)

    def test_split_capture_and_equal_refunds(self):
        q="""SELECT kind,ref_id,ledger_rows,observed_cents FROM rc_checks
             WHERE lag_days=3 AND order_id='S1003' ORDER BY ref_id"""
        self.assertEqual(self.db.execute(q).fetchall(),
                         [('refund','R103',1,-1500),('refund','R104',1,-1500),('sale','S1003',2,12000)])

    def test_offsetting_breaks(self):
        q="""SELECT period_id,gap_cents FROM rc_review WHERE order_id='S1002'
             AND lag_days=3 ORDER BY period_id"""
        self.assertEqual(self.db.execute(q).fetchall(),[('2025-04',-400),('2025-05',400)])

    def test_close_boundary_and_late_duplicate_candidate(self):
        q="""SELECT ref_id, movement, gap_cents FROM rc_movement
             WHERE lag_days=3 AND order_id IN ('S1004','S1005') ORDER BY ref_id"""
        self.assertEqual(self.db.execute(q).fetchall(),[('S1004','cleared',0),('S1005','new',4590)])
        q="""SELECT COUNT(*) FROM rc_review WHERE lag_days=3 AND reason='unlinked'"""
        self.assertEqual(self.db.execute(q).fetchone()[0],4)

    def test_calendar_bridge_and_expenses(self):
        for key,lag,start,end,cut in windows():
            if lag:continue
            got=self.db.execute('SELECT stated_net_cents,residual_cents FROM rc_bridge WHERE period_id=?',(key,)).fetchone()
            reference=sum({r[1]:r[-1] for r in self.data['processor'] if start<=r[5]<end}.values())
            self.assertEqual(got,(reference,0))
            bills=sum(r[-1] for r in self.data['expenses'] if start<=r[1]<end and r[3]=='posted')
            self.assertEqual(self.db.execute('SELECT COUNT(*),SUM(cost_cents) FROM rc_costs WHERE period_id=?',(key,)).fetchone(),(10,bills))

    def test_summary_rollforward(self):
        for r in self.db.execute(REPORTS['cutoff_summary']):
            _,_,_,initial,clear,still,new,total,net,gross=r
            self.assertEqual(initial-clear+new,total)
            self.assertEqual(still+new,total)
            self.assertGreaterEqual(gross,abs(net))

    def test_exports(self):
        with tempfile.TemporaryDirectory() as folder:
            export(self.db,Path(folder))
            for name in REPORTS:
                path=Path(name+'.csv')
                self.assertEqual((Path(folder)/path).read_bytes(),(ROOT/'results'/path).read_bytes())

    def test_standalone_script_in_sqlite(self):
        # Serialization check only. A native MySQL server is a separate integration test.
        db=sqlite3.connect(':memory:')
        db.executescript('\n'.join(mysql_demo()))
        for q in REPORTS.values():self.assertEqual(db.execute(q).fetchall(),self.db.execute(q).fetchall())
        db.close()

if __name__=='__main__':unittest.main(verbosity=2)
