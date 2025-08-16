from gtperf import (
    compressor_dp, cd_nozzle_dp,
    set_system_id, set_funcv, funcv_eval
)
import numpy as np
import os, json
from pathlib import Path

# -------------------------
# Phase 1 smoke: component wrappers
# -------------------------

comp_out, rc = compressor_dp(
    T1=288.15, P1=101325.0, PR=1.5, ETA=0.85, XM2=0.3,
    W1=10.0, FAR=0.0, WAR=0.0
)
print("compressor_dp rc:", rc)
print("all outputs:", comp_out)

noz_out, rc = cd_nozzle_dp(
    T7=1200.0, P7=300000.0, W7=10.0, FAR7=0.02, WAR7=0.0,
    PAMB=101325.0, A9Q8=1.6, CD8=0.98
)
print("cd_nozzle_dp rc:", rc)
print("all outputs:", noz_out)

# -------------------------
# Phase 2 smoke: FUNCV dispatcher
# -------------------------

# Example Python FUNCV callbacks
def _py_funcv_zero(n, x_ptr, f_ptr):
    nx = n
    X = np.ctypeslib.as_array(x_ptr, shape=(nx,))
    F = np.ctypeslib.as_array(f_ptr, shape=(nx,))
    F[:] = 0.0


def _py_funcv_shift(n, x_ptr, f_ptr):
    nx = n
    X = np.ctypeslib.as_array(x_ptr, shape=(nx,))
    F = np.ctypeslib.as_array(f_ptr, shape=(nx,))
    F[:] = X - 2.0


x = np.array([0.5, 1.0, 1.5], dtype=np.float64)

set_system_id(1)          # built-in zeros
set_funcv(None)
print("ID=1:", funcv_eval(x))   # -> [0, 0, 0]

set_system_id(2)          # built-in (x-1)
print("ID=2:", funcv_eval(x))   # -> [-0.5, 0.0, 0.5]

set_system_id(0)          # use Python callback
set_funcv(_py_funcv_shift)
print("Python cb:", funcv_eval(x))  # -> [-1.5, -1.0, -0.5]

set_funcv(None)           # clear back to zeros
print("Default:", funcv_eval(x))    # -> [0, 0, 0]


# -------------------------
# Phase 3 smoke: minimal graph (Compressor → CD Nozzle)
# -------------------------
from gtperf_phase3_engine import (
    GTPerfLib, EngineGraph, Compressor, CDNozzle, MODE_DP,
    IDX_W, IDX_T, IDX_P, IDX_FAR, IDX_WAR, IDX_PS, IDX_TS, IDX_XM
)

# 1) Load the native lib (expects ../build/libgtperf.* relative to this file)
lib = GTPerfLib()

# 2) Build a tiny graph
g = EngineGraph()
comp = g.add(Compressor("COMP", PR=1.6, ETA=0.85, XM2=0.30))         # DP params
noz  = g.add(CDNozzle("NZ", PAMB=101325.0, A9Q8=1.6, CD8=0.98))      # Nozzle params
g.connect("COMP", "out1", "NZ", "in1")

# 3) Seed inlet station (COMP.in1)
s_in = comp.in1.station
s_in[IDX_W]   = 10.0         # kg/s
s_in[IDX_T]   = 288.15       # K
s_in[IDX_P]   = 101325.0     # Pa
s_in[IDX_FAR] = 0.0
s_in[IDX_WAR] = 0.0
s_in[IDX_PS]  = 101325.0     # if you have a static available; ok to leave 0
s_in[IDX_TS]  = 288.15
s_in[IDX_XM]  = 0.30         # Mach at compressor exit target (used as default)

# 4) Run DP
g.run(lib, MODE_DP)

# 5) Inspect results
s_comp_out = comp.out1.station
s_nz_8     = noz.last_outputs["stn8"]  # station at plane 8
s_nz_9     = noz.out1.station  # station at plane 9

print("\n--- Phase 3: Compressor → CD Nozzle (DP) ---")
print("Compressor out (W,T,P,FAR):",
      s_comp_out[IDX_W], s_comp_out[IDX_T], s_comp_out[IDX_P], s_comp_out[IDX_FAR])
print("  extra:", comp.last_outputs)  # includes A2 and PWR_DMD
#print("Nozzle 8-plane (W,T,P,PS,TS,M,FAR):",
#      s_nz_8[IDX_W], s_nz_8[IDX_T], s_nz_8[IDX_P],
#      s_nz_8[IDX_PS], s_nz_8[IDX_TS], s_nz_8[IDX_XM], s_nz_8[IDX_FAR])

print("Nozzle 9-plane (W,T,P,PS,TS,M,FAR):",
      s_nz_9[IDX_W], s_nz_9[IDX_T], s_nz_9[IDX_P],
      s_nz_9[IDX_PS], s_nz_9[IDX_TS], s_nz_9[IDX_XM], s_nz_9[IDX_FAR])

print("  extra:", noz.last_outputs)   # includes A8, A9, V9, retcode


print("\n=== Phase 4: code-gen user FUNCV ===")

# 1) Prepare equations.json (algebraic prototype)
eq_dir = Path(__file__).parent
eq_path = eq_dir / "equations.json"
if not eq_path.exists():
    eq_data = {
        "indep": ["PR_COMP", "N_HP"],
        "eqs":   ["X[1] - 1.60", "X[2] - 9500.0"]
    }
    eq_path.write_text(json.dumps(eq_data, indent=2), encoding="utf-8")
    print(f"wrote {eq_path.name}")

# 2) Generate funcv_user.f90 into ./generated/
try:
    from gtperf_phase4_codegen import generate
except ImportError:
    # Allow running smoke_test from repo root where this file also lives
    import importlib.util, sys
    gen_path = eq_dir / "gtperf_phase4_codegen.py"
    spec = importlib.util.spec_from_file_location("gtperf_phase4_codegen", gen_path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)  # type: ignore
    generate = mod.generate

out_file = generate(str(eq_path), out_dir=str(eq_dir / "generated"))
print(f"generated: {out_file}")

# 3) Build instructions (user action)
print("\n[BUILD] Now rebuild the native library so ID=10 becomes available:")
print(f"  cmake -S {eq_dir} -B {eq_dir.parent / 'build'}")
print(f"  cmake --build {eq_dir.parent / 'build'} -j")
print("Then re-run this smoke to exercise ID=10.\n")

# 4) Try the new system id (works after rebuild)
try:
    from gtperf import set_system_id, funcv_eval
    set_system_id(10)  # routes to funcv_user
    # For our algebraic system, the root is X = [1.60, 9500.0]
    x_test = np.array([1.60, 9500.0], dtype=np.float64)
    print("ID=10 (funcv_user) at the presumed root:", funcv_eval(x_test))
    x_off  = np.array([1.70, 9400.0], dtype=np.float64)
    print("ID=10 (funcv_user) off-root:", funcv_eval(x_off))  # expect [0.10, -100.0]
except Exception as e:
    print("Note: ID=10 will work after you rebuild with generated/funcv_user.f90.")
    print("Loader error (expected before rebuild):", repr(e))


print("\n=== Phase 5: shafts & balances (OD) ===")

# Build a tiny OD system:
#   X = [ PR_COMP , PWR_SUPP_HP , W7 ]
#   eq1: shaft_balance('HP')         → PWR_SUPP_HP - COMP.PWR_DMD = 0
#   eq2: flowmatch([COMP.out1],[NZ.in1]) → COMP W - W7 = 0
#   eq3: eq_tol(X[1] - 1.60, 1e-3)   → pins PR to 1.60 with scaling
eq5_path = (eq_dir / "equations_od.json")
eq5_data = {
    "shafts": ["HP"],
    "components": [
        {
            "type": "CompressorDP",
            "name": "COMP",
            "shaft": "HP",
            "params": {"PR": "X[1]", "ETA": 0.85, "XM2": 0.30},
            "in1": {"W": 10.0, "T": 288.15, "P": 101325.0, "FAR": 0.0, "WAR": 0.0}
        },
        {
            "type": "CDNozzleDP",
            "name": "NZ",
            "params": {"PAMB": 101325.0, "A9Q8": 1.6, "CD8": 0.98, "W7": "X[3]"},
            "in1": {"T": "[COMP.out1.T]", "P": "[COMP.out1.P]", "FAR": "[COMP.out1.FAR]", "WAR": "[COMP.out1.WAR]"}
        }
    ],
    "indep": ["PR_COMP", "PWR_SUPP_HP", "W7"],
    "eqs": [
        "shaft_balance('HP')",
        "flowmatch([COMP.out1], [NZ.in1])",
        "eq_tol(X[1] - 1.60, 1e-3)"
    ],
    # For Phase 5 smoke, define the power map explicitly:
    "power": {
        "HP": {
            "supply": ["X[2]"],              # solver chooses supply
            "demand": ["[COMP.out1.PWR_DMD]","[COMP.PWR_DMD]"]  # allow either form; generator maps to COMP_pwr_dmd
        }
    }
}
eq5_path.write_text(json.dumps(eq5_data, indent=2), encoding="utf-8")

# Generate funcv_user.f90 for OD
out_file = generate(str(eq5_path), out_dir=str(eq_dir / "generated"))
print(f"generated: {out_file}")

print(
    "\n[BUILD] Rebuild to enable the new intrinsics:"
    f"\n  cmake -S {eq_dir} -B {eq_dir.parent / 'build'}"
    f"\n  cmake --build {eq_dir.parent / 'build'} -j"
)

# Try to solve (works after rebuild)
try:
    from gtperf import set_system_id, funcv_eval, broydn
    set_system_id(10)  # funcv_user

    # Initial guess: PR close to 1.6, power ballpark for COMP demand, W7 ~ W from COMP inlet
    x0 = np.array([1.55, 4.9e5, 9.5], dtype=np.float64)
    x_sol, check = broydn(x0.copy())
    print("Broyden check (0=OK):", check)
    print("X* (PR, PWR_SUPP_HP, W7):", x_sol)
    print("F(X*):", funcv_eval(x_sol))
except Exception as e:
    print("Note: run the build steps above so ID=10 with Phase 5 intrinsics is compiled.")
    print("Solve attempt error (expected before rebuild):", repr(e))


# -------------------------
# Phase 7 — packaging / tests / samples smokes
# -------------------------
import subprocess, shutil, sys, textwrap, time

print("\n=== Phase 7: packaging / CLI / samples ===")

# 1) Station vector layout invariants (length, dtype, order)
try:
    from gtperf_phase3_engine import Station, IDX_W, IDX_T, IDX_P
    stn = Station()  # zeros by default
    assert stn.dtype == np.float64, "Station dtype must be float64"
    assert stn.size == 17, "Station length must be 17"
    assert stn.flags['F_CONTIGUOUS'], "Station must be Fortran-contiguous"
    # quick poke
    stn[IDX_W] = 12.34
    stn[IDX_T] = 321.0
    stn[IDX_P] = 123456.0
    print("Station layout OK:", dict(dtype=str(stn.dtype), size=stn.size, F_order=stn.flags['F_CONTIGUOUS']))
except Exception as e:
    print("Station layout check FAILED:", repr(e))

# 2) Dispatcher ID behavior (redundant sanity beyond Phase 2 section)
try:
    set_system_id(1); set_funcv(None)
    y1 = funcv_eval(np.array([1.0, 2.0], dtype=np.float64))
    set_system_id(2)
    y2 = funcv_eval(np.array([1.0, 2.0], dtype=np.float64))
    set_system_id(0); set_funcv(None)  # default to zeros
    y0 = funcv_eval(np.array([3.0, 4.0], dtype=np.float64))
    print("Dispatcher IDs OK:",
          {"ID=1": y1.tolist(), "ID=2": y2.tolist(), "default": y0.tolist()})
except Exception as e:
    print("Dispatcher check FAILED:", repr(e))

# 3) Numeric smokes for additional components (best-effort; components may be stubbed)
try:
    from gtperf import turbine_dp, combustor, mixer_dp, condi_nozzle_od, turbine_od  # type: ignore
    # Minimal, very forgiving placeholders; these may use safe stubs depending on your build.
    tb_out, rc_tb = turbine_dp(TIN=1100.0, PIN=3.0e5, W=10.0, FAR=0.02, WAR=0.0, ETA=0.9, PR=3.0)
    print("turbine_dp rc:", rc_tb, "outs head:", tuple(tb_out)[:6])
except Exception as e:
    print("turbine_dp smoke skipped:", repr(e))

try:
    cb_out, rc_cb = combustor(T3=900.0, P3=2.5e5, W3=10.0, FAR3=0.015, WAR3=0.0, dP_frac=0.05)
    print("combustor rc:", rc_cb, "outs head:", tuple(cb_out)[:6])
except Exception as e:
    print("combustor smoke skipped:", repr(e))

try:
    mix_out, rc_mx = mixer_dp(
        W1=8.0, T1=500.0, P1=2.0e5, FAR1=0.01, WAR1=0.0,
        W2=2.0, T2=300.0, P2=1.8e5, FAR2=0.0, WAR2=0.0
    )
    print("mixer_dp rc:", rc_mx, "outs head:", tuple(mix_out)[:6])
except Exception as e:
    print("mixer_dp smoke skipped:", repr(e))

try:
    cdo_out, rc_cdo = condi_nozzle_od(
        T7=1200.0, P7=300000.0, W7=10.0, FAR7=0.02, WAR7=0.0,
        PAMB=101325.0, A8=0.03, A9=0.045, CD8=0.98, CD9=0.99
    )
    print("condi_nozzle_od rc:", rc_cdo, "outs head:", tuple(cdo_out)[:6])
except Exception as e:
    print("condi_nozzle_od smoke skipped:", repr(e))

try:
    tbo_out, rc_tbo = turbine_od(
        TIN=1100.0, PIN=3.0e5, W=10.0, FAR=0.02, WAR=0.0,
        NMECH=9500.0, MAP_SEL=0, RE_CORR=1.0
    )
    print("turbine_od rc:", rc_tbo, "outs head:", tuple(tbo_out)[:6])
except Exception as e:
    print("turbine_od smoke skipped:", repr(e))

# 4) CLI smokes against sample JSONs (requires Phase 7 packaging/entrypoint)
samples_dir = (eq_dir / "samples")
tj_json = samples_dir / "turbojet_dp.json"
ts_json = samples_dir / "twinspool_od.json"

def _which_cli():
    exe = shutil.which("gtperf-cli")
    if exe:
        return [exe]
    # fallback: module form (editable install)
    return [sys.executable, "-m", "gtperf_cli"]

def _run_cli(args, cwd=None):
    cmd = _which_cli() + args
    print("\n[CLI] running:", " ".join(cmd))
    t0 = time.time()
    proc = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True)
    dt = time.time() - t0
    print("[CLI] exit:", proc.returncode, f"({dt:.2f}s)")
    if proc.stdout:
        print("[CLI] stdout (tail):\n", "\n".join(proc.stdout.strip().splitlines()[-15:]))
    if proc.stderr:
        print("[CLI] stderr (tail):\n", "\n".join(proc.stderr.strip().splitlines()[-15:]))
    return proc.returncode

repo_root = eq_dir.parent  # assuming this file lives in repo/python/

# DP sample
if tj_json.exists():
    rc_cli = _run_cli(["run", "--json", str(tj_json), "--mode", "dp"], cwd=repo_root)
    if rc_cli != 0:
        print("Turbojet DP sample FAILED via CLI (nonzero exit).")
else:
    print("Turbojet DP sample not found at:", tj_json)

# OD sample
if ts_json.exists():
    rc_cli = _run_cli(["run", "--json", str(ts_json), "--mode", "od", "--tol", "1e-6"], cwd=repo_root)
    if rc_cli != 0:
        print("Twin-spool OD sample FAILED via CLI (nonzero exit).")
else:
    print("Twin-spool OD sample not found at:", ts_json)

print("\n=== Phase 7 smokes done ===\n")



# Our own tests:
print("==========================")
print("\n====== TESTS BY ME ======")
print("==========================")

print("\n=== Compressor OD smoke ===")

try:
    from gtperf_phase3_engine import GTPerfLib, Compressor, Station, IDX_W, IDX_T, IDX_P, IDX_FAR, IDX_WAR

    lib = GTPerfLib()

    # 1) Load a compressor map (80x80 allocated; nrow/ncol tell actual used size)
    #    Adjust the path to your map file:
    from gtperf import read_map_file  # your Phase-1 wrapper
    map_path = "../src/maps/HighPqPCompr.map" 
    maps, rc = read_map_file(map_path)
    if rc != 0:
        print("read_map_file retcode:", rc)
        raise RuntimeError("Map load failed")
    nrow, ncol = maps["nrow"], maps["ncol"]
    # Pick a mid-grid operating point that is safely inside the map
    i = max(0, min(nrow//2, nrow-1))
    j = max(0, min(ncol//2, ncol-1))
    XNR  = float(maps["xnr"][i])
    BETA = float(maps["beta"][j])

    # 2) Build the compressor node with OD params and the map dict
    comp = Compressor(
        "COMP_OD",
        A2=0.11,         # exit area [m^2] (pick your geometry)
        XNR=XNR,
        BETA=BETA,
        map=maps,
    )
    # 3) Seed inlet station (NO W NEEDED)
    s_in = comp.in1.station
    s_in[IDX_T]   = 288.15     # K
    s_in[IDX_P]   = 101325.0   # Pa
    s_in[IDX_FAR] = 0.0
    s_in[IDX_WAR] = 0.0
    # Leave s_in[IDX_W] = 0.0; compressor OD computes W1 from map.
    
    # 4) Run OD directly on the component (no solver needed for the smoke)
    rc = comp.run_od(lib)
    if rc != 0:
        print("compressor_od_c returned rc:", rc)

    # 5) Inspect results
    s_out = comp.out1.station
    W1   = comp.in1.station[IDX_W]  # OD may write inlet W1 back
    W2   = s_out[IDX_W]
    PR   = comp.last_outputs.get("PR")
    ETA  = comp.last_outputs.get("ETA")
    SM   = comp.last_outputs.get("SM")
    XN   = comp.last_outputs.get("XN")
    ret  = comp.last_outputs.get("retcode")

    print("retcode:", ret)
    print(f"W1 (from map): {W1:.6f} kg/s")
    print(f"W2 (out):      {W2:.6f} kg/s")
    print(f"P2/P1 (PR):    {PR:.6f}")
    print(f"ETA:           {ETA:.6f}")
    print(f"Surge margin:  {SM:.3f} %")
    print(f"XN (rpm):      {XN:.3f}")
    print("A2 used:", comp.last_outputs.get("A2"))

    # 6) Basic sanity checks (tune thresholds to your map)
    assert W1 > 0.0, "Computed inlet mass flow must be > 0"
    assert abs(W2 - W1) < 1e-6, "Continuity W2≈W1 failed"
    assert PR is None or PR > 1.0, "Pressure ratio should be > 1 in compression"
    if ETA is not None:
        assert -0.5 < ETA < 1.1, "Efficiency out of expected sanity bounds"
    print("Compressor OD smoke: OK")

except Exception as e:
    print("Compressor OD smoke FAILED:", repr(e))

