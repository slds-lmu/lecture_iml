"""Saliency maps on a small ReLU network (scikit-learn digits, 8x8 pixels).

Produces the figures and numbers used in the chapter "Interpretation of Deep
Neural Networks". Everything is plain numpy so that each method is visible
as a few lines of code. Run:  python dnn_saliency.py
"""
import json
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from scipy.stats import spearmanr
from sklearn.datasets import load_digits
from sklearn.model_selection import train_test_split
from sklearn.neural_network import MLPClassifier

rng = np.random.default_rng(0)
X, y = load_digits(return_X_y=True)
X = X / 16.0                                   # pixel intensities in [0, 1]
Xtr, Xte, ytr, yte = train_test_split(X, y, test_size=0.3, random_state=0, stratify=y)
clf = MLPClassifier(hidden_layer_sizes=(64, 32), activation="relu",
                    max_iter=2000, random_state=0).fit(Xtr, ytr)
W = [w.copy() for w in clf.coefs_]
B = [b.copy() for b in clf.intercepts_]
acc = clf.score(Xte, yte)


def forward(x, W=W, B=B):
    """Return logits and the list of pre-activations for a single input x."""
    a, zs = x, []
    for l, (w, b) in enumerate(zip(W, B)):
        z = a @ w + b
        zs.append(z)
        a = np.maximum(z, 0) if l < len(W) - 1 else z
    return a, zs


def grad(x, c, W=W, B=B, guided=False):
    """Gradient of logit c w.r.t. x. guided=True gives Guided Backprop."""
    _, zs = forward(x, W, B)
    g = np.zeros(W[-1].shape[1]); g[c] = 1.0
    for l in range(len(W) - 1, -1, -1):
        if l < len(W) - 1:
            g = g * (zs[l] > 0)                # standard ReLU backward rule
            if guided:
                g = np.maximum(g, 0)           # additionally drop negative signal
        g = W[l] @ g
    return g


def smoothgrad(x, c, n=50, noise=0.15, W=W, B=B):
    sigma = noise * (x.max() - x.min())
    return np.mean([grad(x + rng.normal(0, sigma, x.shape), c, W, B) for _ in range(n)], axis=0)


def integrated_gradients(x, c, baseline, m=50, W=W, B=B):
    alphas = np.arange(1, m + 1) / m           # right Riemann sum, as in the paper
    g = np.mean([grad(baseline + a * (x - baseline), c, W, B) for a in alphas], axis=0)
    return (x - baseline) * g


def show(ax, v, signed=True):
    if signed:
        lim = np.abs(v).max() + 1e-12
        ax.imshow(v.reshape(8, 8), cmap="bwr", vmin=-lim, vmax=lim)
    else:
        ax.imshow(v.reshape(8, 8), cmap="gray_r", vmin=0, vmax=1)
    ax.set_xticks([]); ax.set_yticks([])


pred = clf.predict(Xte)
idx = [int(np.where((yte == d) & (pred == d))[0][0]) for d in (3, 7, 0, 8)]
black = np.zeros(64)

# ---- Figure 1: gradient family --------------------------------------------
cols = ["input", "gradient", "gradient $\\times$ input", "SmoothGrad"]
fig, axes = plt.subplots(len(idx), 4, figsize=(4.4, 4.4))
for r, i in enumerate(idx):
    x, c = Xte[i], pred[i]
    g = grad(x, c)
    for k, (v, s) in enumerate([(x, False), (g, True), (g * x, True), (smoothgrad(x, c), True)]):
        show(axes[r, k], v, s)
        if r == 0:
            axes[r, k].set_title(cols[k], fontsize=8)
fig.tight_layout(pad=0.3)
fig.savefig("dnn_saliency_digits.pdf", bbox_inches="tight"); plt.close(fig)

# ---- Title figure ------------------------------------------------------------
i0 = idx[0]; x0, c0 = Xte[i0], pred[i0]
fig, axes = plt.subplots(2, 2, figsize=(2.8, 2.75))
axes = axes.ravel()
show(axes[0], x0, False); axes[0].set_title("input", fontsize=8)
show(axes[1], grad(x0, c0)); axes[1].set_title("gradient", fontsize=8)
show(axes[2], grad(x0, c0) * x0); axes[2].set_title("gradient $\\times$ input", fontsize=8)
show(axes[3], integrated_gradients(x0, c0, black, 100)); axes[3].set_title("integrated gradients", fontsize=8)
fig.tight_layout(pad=0.3, h_pad=1.6)
fig.savefig("dnn_front.pdf", bbox_inches="tight"); plt.close(fig)

# ---- Figure 2: IG completeness gap vs number of steps ----------------------
ms = [1, 2, 5, 10, 20, 50, 100, 300]
sub = rng.choice(len(Xte), 200, replace=False)
gap = {m: [] for m in ms}
for i in sub:
    x, c = Xte[i], pred[i]
    delta = forward(x)[0][c] - forward(black)[0][c]
    for m in ms:
        gap[m].append(abs(integrated_gradients(x, c, black, m).sum() - delta) / abs(delta))
med = [float(np.median(gap[m])) for m in ms]
q90 = [float(np.quantile(gap[m], 0.9)) for m in ms]
fig, ax = plt.subplots(figsize=(2.9, 2.3))
ax.loglog(ms, med, "o-", color="#4D88FF", label="median")
ax.loglog(ms, q90, "s--", color="#D55E00", label="90% quantile")
ax.axhline(0.05, color="gray", lw=0.8, ls=":")
ax.text(1.1, 0.058, "5%", fontsize=9, color="gray")
ax.set_xlabel("number of steps $m$", fontsize=10)
ax.set_ylabel("relative completeness gap", fontsize=10)
ax.tick_params(labelsize=9); ax.legend(fontsize=9, frameon=False)
fig.tight_layout(pad=0.3)
fig.savefig("dnn_ig_convergence.pdf", bbox_inches="tight"); plt.close(fig)

# ---- Figure 3: IG depends on the baseline ---------------------------------
baselines = {"all 0": black, "all 1": np.ones(64), "mean image": Xtr.mean(0)}
fig, axes = plt.subplots(2, 4, figsize=(4.6, 2.4))
for r, i in enumerate(idx[:2]):
    x, c = Xte[i], pred[i]
    show(axes[r, 0], x, False)
    if r == 0:
        axes[r, 0].set_title("input", fontsize=8)
    for k, (name, b) in enumerate(baselines.items(), start=1):
        show(axes[r, k], integrated_gradients(x, c, b, 100))
        if r == 0:
            axes[r, k].set_title("baseline: " + name, fontsize=7)
fig.tight_layout(pad=0.3)
fig.savefig("dnn_ig_baselines.pdf", bbox_inches="tight"); plt.close(fig)

# ---- Figure 4: cascading model randomization -------------------------------
def randomized(k):
    """Re-draw the top k layers (weights and biases) at their trained scale."""
    r = np.random.default_rng(1)
    Wr, Br = [w.copy() for w in W], [b.copy() for b in B]
    for l in range(len(W) - 1, len(W) - 1 - k, -1):
        Wr[l] = r.normal(0, W[l].std(), W[l].shape)
        Br[l] = r.normal(0, B[l].std(), B[l].shape)
    return Wr, Br

methods = {
    "gradient": lambda x, c, W, B: grad(x, c, W, B),
    "gradient $\\times$ input": lambda x, c, W, B: grad(x, c, W, B) * x,
    "integrated gradients": lambda x, c, W, B: integrated_gradients(x, c, black, 50, W, B),
    "guided backprop": lambda x, c, W, B: grad(x, c, W, B, guided=True),
}
i = idx[0]; x, c = Xte[i], pred[i]
fig, axes = plt.subplots(len(methods), 5, figsize=(5.2, 4.2))
titles = ["input", "trained", "top 1 random", "top 2 random", "all random"]
for r, (name, f) in enumerate(methods.items()):
    show(axes[r, 0], x, False)
    for k in range(4):
        Wr, Br = randomized(k)
        show(axes[r, k + 1], f(x, c, Wr, Br))
    for k in range(5):
        if r == 0:
            axes[r, k].set_title(titles[k], fontsize=8)
    axes[r, 0].set_ylabel(name, fontsize=6.5)
fig.tight_layout(pad=0.3)
fig.savefig("dnn_randomization.pdf", bbox_inches="tight"); plt.close(fig)

# rank correlation of |map| between the trained and the randomized model
corr = {}
for name, f in methods.items():
    corr[name] = []
    for k in (1, 2, 3):
        Wr, Br = randomized(k)
        rs = [spearmanr(np.abs(f(Xte[j], pred[j], W, B)), np.abs(f(Xte[j], pred[j], Wr, Br)))[0] for j in sub]
        corr[name].append(round(float(np.nanmean(rs)), 2))
# reference: how similar is |map| of a fully random model to the input itself?
Wr, Br = randomized(3)
to_input = {name: round(float(np.nanmean([spearmanr(Xte[j], np.abs(f(Xte[j], pred[j], Wr, Br)))[0] for j in sub])), 2)
            for name, f in methods.items()}

out = {"test_accuracy": round(float(acc), 3), "ig_steps": ms, "ig_gap_median": med, "ig_gap_q90": q90,
       "randomization_spearman_top1_top2_all": corr, "random_model_spearman_with_input": to_input}
print(json.dumps(out, indent=1))
json.dump(out, open("dnn_saliency_numbers.json", "w"), indent=1)
