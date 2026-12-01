"""Independent numerical QA, not execution of R/sphet/spatialreg or Quarto.
Run with Python numpy/pandas/scipy. Original clean data match the earlier lab.
The new-outcome ML point estimates independently check expected demo behavior.
"""
from pathlib import Path
import numpy as np,pandas as pd,json
from scipy import linalg,optimize,stats
P=Path(__file__).resolve().parent
d=pd.read_csv(P/'heat_health_clean.csv'); n=len(d)
A=((abs(d.x.to_numpy()[:,None]-d.x.to_numpy())+abs(d.y.to_numpy()[:,None]-d.y.to_numpy()))==1).astype(float)
assert n==736 and d.county_id.nunique()==46 and not d.tract_id.duplicated().any()
assert not d.isna().any().any() and (A.sum(1)>0).all()
W=A/A.sum(1)[:,None]; assert np.allclose(W.sum(1),1) and not np.diag(W).any()
X=np.column_stack([np.ones(n),d.heat_days,d.poverty_pct,d.impervious_c10,d.impervious_c10**2,pd.get_dummies(d.county_id,drop_first=True,dtype=float)])
k=X.shape[1];Q,_=linalg.qr(X,mode='economic');y=d.poor_health_days.to_numpy()
def fit(X,y):
 b=linalg.lstsq(X,y)[0];e=y-X@b
 inv=linalg.inv(X.T@X);h=np.einsum('ij,jk,ik->i',X,inv,X)
 V=inv*(e@e)/(len(y)-X.shape[1]);score=X*(e/(1-h))[:,None]
 return b,e,np.sqrt(np.diag(V)),np.sqrt(np.diag(inv@score.T@score@inv))
def mi(e):
 z=e-e.mean();return float(z@W@z/(z@z))
b,e,se,hc3=fit(X,y)
assert abs(b[1]-.1620001519327)<1e-10 and abs(mi(e)-.2316967318154)<1e-10
state=5311201;u=[]
for _ in range(n):state=16807*state%2147483647;u.append(state/2147483647)
codes=pd.Categorical(d.county_id).codes+1
mu=3+.18*d.heat_days.to_numpy()+.048*d.poverty_pct.to_numpy()+.31*d.impervious_c10.to_numpy()+.20*d.impervious_c10.to_numpy()**2+.4*np.sin(codes/4)
yb=linalg.solve(np.eye(n)-.45*W,mu+.8*stats.norm.ppf(u));wy=W@yb
# Eigenvalues from similar symmetric matrix, for real log determinants.
D=np.sqrt(A.sum(1)); ev=linalg.eigvalsh(A/D[:,None]/D[None,:])
def objective(t,kind):
 yt=yb-t*wy
 Xt=X if kind=='lag' else X-t*(W@X)
 bt=linalg.lstsq(Xt,yt)[0];err=yt-Xt@bt
 return float(n/2*(np.log(2*np.pi)+1+np.log(err@err/n))-np.log(1-t*ev).sum())
refs={}
for kind in ['lag','error']:
 opt=optimize.minimize_scalar(lambda t:objective(t,kind),bounds=(-.95,.95),method='bounded',options={'xatol':1e-10})
 t=opt.x;Xt=X if kind=='lag' else X-t*W@X;bt=linalg.lstsq(Xt,yb-t*wy)[0]
 refs[kind]={'spatial_parameter':float(t),'heat_structural_coefficient':float(bt[1]),'AIC':float(2*opt.fun+2*(k+2))}
 if kind=='lag':
  S=linalg.inv(np.eye(n)-t*W);direct=bt[1]*np.diag(S).mean();total=bt[1]*S.sum(1).mean()
  refs[kind].update(direct=float(direct),indirect=float(total-direct),total=float(total),innovation_I=mi(yb-t*wy-X@bt))
bo,eo,_,_=fit(X,yb);nll=n/2*(np.log(2*np.pi)+1+np.log(eo@eo/n));refs['OLS']={'heat_slope':float(bo[1]),'AIC':float(2*nll+2*(k+1)),'residual_I':mi(eo)}
assert refs['lag']['AIC']<refs['OLS']['AIC']
assert abs(refs['lag']['spatial_parameter']-.45)<.15
assert abs(refs['lag']['direct']+refs['lag']['indirect']-refs['lag']['total'])<1e-12
out={'original_OLS':{'heat':float(b[1]),'SE':float(se[1]),'HC3':float(hc3[1]),'residual_I':mi(e)},'new_outcome_independent_ML_reference':refs,'note':'Not native R or Quarto execution. No sphet GM estimates are asserted.'}
(P/'numerical_reference.json').write_text(json.dumps(out,indent=2));print(json.dumps(out,indent=2))
