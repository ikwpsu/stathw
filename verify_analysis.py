"""Independent verification and fallback figure export when R is unavailable.
Run from project root with Python, numpy, pandas, scipy, matplotlib.
Uses the same equations and lag settings as Final_Project_Code.R.
"""
from pathlib import Path
import platform
import numpy as np
import pandas as pd
from scipy.stats import t
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import matplotlib.dates as mdates

out = Path("results")
out.mkdir(exist_ok=True)
a = pd.read_csv("data/raw/UMCSENT.csv", parse_dates=["observation_date"])
b = pd.read_csv("data/raw/RSXFS.csv", parse_dates=["observation_date"])
expected = pd.date_range("2016-01-01", "2026-11-01", freq="MS")
def audit_series(d, col, other):
    q = d.observation_date
    v = d[col]
    assert q.notna().all() and (q.dt.day == 1).all()
    return [len(d), v.isna().sum(), q.duplicated().sum(),
            len(expected.difference(q)), len(pd.DatetimeIndex(q).difference(expected)),
            (~q.isin(other.observation_date)).sum(), ((v.notna()) & (~np.isfinite(v) | (v<=0))).sum()]
aa, bb = audit_series(a, "UMCSENT", b), audit_series(b, "RSXFS", a)
assert aa == bb == [131,0,0,0,0,0,0]
d = a.merge(b, on="observation_date", validate="one_to_one").sort_values("observation_date")
d = d.rename(columns={"observation_date":"date","UMCSENT":"sentiment","RSXFS":"sales_millions"})
assert list(d.date) == list(expected)
d["sales_billions"] = d.sales_millions/1000
d["month_index"] = np.arange(len(d))
checks = ["Rows (sentiment / sales)", "Missing values", "Duplicate dates",
          "Months missing from planned period", "Dates outside planned period",
          "Unmatched dates", "Nonpositive or nonfinite nonmissing values",
          "Joined months", "Excluded months"]
pd.DataFrame({"Check":checks,"Result":[f"{x} / {y}" for x,y in zip(aa,bb)]+["131","0"]}).to_csv(out/"data_checks.csv",index=False)
s = d.sentiment.to_numpy(); y = d.sales_billions.to_numpy(); month=d.month_index.to_numpy(); n=len(y)
desc = pd.DataFrame([[v.min(),np.median(v),v.mean(),v.max(),v.std(ddof=1)] for v in [s,y]],
    index=["Sentiment (index points)","Retail sales ($ billions)"],columns=["Minimum","Median","Mean","Maximum","SD"])
desc.to_csv(out/"descriptive_summary.csv")
X = np.column_stack([np.ones(n),s,month])
Z = X[:,[0,2]]
beta = np.linalg.lstsq(X,y,rcond=None)[0]; fitted=X@beta; e=y-fitted
trend_y = y-Z@np.linalg.lstsq(Z,y,rcond=None)[0]
trend_s = s-Z@np.linalg.lstsq(Z,s,rcond=None)[0]
def nw(lag):
    z=X*e[:,None]; meat=z.T@z
    for j in range(1,lag+1):
        g=z[j:].T@z[:-j]; meat+=(1-j/(lag+1))*(g+g.T)
    bread=np.linalg.inv(X.T@X)
    se=np.sqrt(np.diag(bread@meat@bread*n/(n-X.shape[1])))
    df=n-X.shape[1]; crit=t.ppf(.975,df)
    return pd.DataFrame({"Term":["(Intercept)","sentiment","month_index"],"Estimate":beta,"NW_SE":se,
        "Lower_95":beta-crit*se,"Upper_95":beta+crit*se,"P_value":2*t.sf(abs(beta/se),df)})
coefs=nw(4); sens=nw(12)
coefs.to_csv(out/"model_coefficients.csv",index=False)
sens.to_csv(out/"model_coefficients_lag12.csv",index=False)
acf = np.array([e[j:]@e[:n-j]/(e@e) for j in range(25)])
metrics=pd.DataFrame({"Measure":["Months","Pearson correlation","R-squared","Trend-only R-squared","RMSE ($ billions)",
    "Residual ACF at lag 1","Correlation of monthly changes"],
    "Value":[n,np.corrcoef(s,y)[0,1],1-e@e/np.sum((y-y.mean())**2),
             1-trend_y@trend_y/np.sum((y-y.mean())**2),np.sqrt(np.mean(e**2)),acf[1],np.corrcoef(np.diff(s),np.diff(y))[0,1]]})
metrics.to_csv(out/"model_metrics.csv",index=False)
d["fitted_sales"]=fitted; d["residual"]=e
d.to_csv(out/"joined_data.csv",index=False)
d.iloc[np.argsort(-abs(e))[:3]].to_csv(out/"largest_residuals.csv",index=False)
print(desc.round(3)); print(coefs); print(sens); print(metrics); print(d.iloc[np.argsort(-abs(e))[:3]])
(out/"verification_environment.txt").write_text(f"Python {platform.python_version()}; numpy {np.__version__}; pandas {pd.__version__}; matplotlib {matplotlib.__version__}\nR / Quarto not available; R script was not executed.\n")
plt.rcParams.update({"font.family":"DejaVu Sans","font.size":10,"axes.spines.top":False,
                     "axes.spines.right":False,"axes.labelcolor":"#333333","axes.edgecolor":"#888888",
                     "axes.grid":True,"grid.alpha":.22,"axes.axisbelow":True})
teal="#176D78"; orange="#B65C34"
def save(fig, name):
    fig.tight_layout()
    fig.savefig(out/name,dpi=220,bbox_inches="tight",facecolor="white")
    plt.close(fig)
def time_axis(ax):
    ax.xaxis.set_major_locator(mdates.YearLocator(2)); ax.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
fig, ax=plt.subplots(2,1,figsize=(7.2,4.4),sharex=True)
ax[0].plot(d.date,s,color=teal,lw=1.8); ax[0].set_ylabel("Sentiment (index)")
ax[1].plot(d.date,y,color=teal,lw=1.8); ax[1].set_ylabel("Sales ($ billions)"); ax[1].set_xlabel("Month")
time_axis(ax[1]); save(fig,"time_series.png")
def scatter(x,y,xlab,ylab,name):
    fig, ax=plt.subplots(figsize=(7.2,3.1)); ax.scatter(x,y,c=teal,s=19,alpha=.8,linewidths=0)
    xx=np.linspace(x.min(),x.max(),100); ax.plot(xx,np.polyval(np.polyfit(x,y,1),xx),color=orange,lw=2)
    ax.set(xlabel=xlab,ylabel=ylab); save(fig,name)
scatter(s,y,"Consumer sentiment (index points)","Retail sales ($ billions)","scatterplot.png")
scatter(trend_s,trend_y,"Sentiment after removing linear trend (points)","Sales after trend ($ billions)","adjusted_relationship.png")
fig,ax=plt.subplots(2,1,figsize=(7.2,4.6))
ax[0].plot(d.date,e,color=teal,lw=1.5);ax[0].axhline(0,color="#777777",ls="--");ax[0].set(ylabel="Residual ($ billions)",title="Residuals over time");time_axis(ax[0])
ax[1].vlines(np.arange(1,25),0,acf[1:],color=teal,lw=2)
ax[1].axhline(0,color="#888888");ax[1].axhline(1.96/np.sqrt(n),color="#777777",ls="--");ax[1].axhline(-1.96/np.sqrt(n),color="#777777",ls="--")
ax[1].set(xlabel="Lag (months)",ylabel="Autocorrelation",title="Residual autocorrelation",xticks=[1,4,8,12,16,20,24])
save(fig,"diagnostics.png")
