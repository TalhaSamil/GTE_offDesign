# gtperf_phase4_codegen.py
"""
Phase 4/5 code generator: DSL/JSON -> funcv_user.f90

Input formats supported:

1) Algebraic JSON (Phase 4-compatible):
   {
     "indep": ["PR_COMP", "N_HP"],
     "eqs":   ["X[1] - 1.6", "X[2] - 9500.0"]
   }

2) Mini-DSL (Phase 4-compatible; comments start with '#'):
   var PR_COMP
   var N_HP
   eq  X[1] - 1.6
   eq  X[2] - 9500.0

3) Graph-mode JSON (Phase 5 minimal):
   {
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
     "power": {
       "HP": {
         "supply": ["X[2]"],
         "demand": ["[COMP.out1.PWR_DMD]"]  // or "[COMP.PWR_DMD]"
       }
     }
   }

Rules:
- No control flow.
- Allowed tokens in expressions:
  X[i], numbers, + - * / ^, parentheses, bracket refs [COMP.port.FIELD]
  intrinsics: shaft_balance("NAME"), flowmatch([A.port],[B.port]), eq_tol(expr,tol)
- Output subroutine: funcv_user (no bind(C)).
- Signature: subroutine funcv_user(n,x,fvec)
  integer(C_INT), intent(in) :: n; real(C_DOUBLE), intent(in) :: x(n); real(C_DOUBLE) :: fvec(n)

Generated file: ./generated/funcv_user.f90
"""

from __future__ import annotations
import json
import os
import re
from pathlib import Path
from typing import List, Tuple, Dict
from textwrap import indent

# ---------- Phase 4 algebraic scaffolding (unchanged) ----------

FORTRAN_HEADER = """\
! AUTO-GENERATED FILE — DO NOT EDIT BY HAND
! User equations (funcv_user)
module gtperf_funcv_user_mod
  use, intrinsic :: iso_c_binding, only: C_INT, C_DOUBLE
  implicit none
  private
  public :: funcv_user
contains
  subroutine funcv_user(n, x, fvec)
    integer(C_INT), intent(in) :: n
    real(C_DOUBLE), intent(in) :: x(n)
    real(C_DOUBLE)             :: fvec(n)
"""

FORTRAN_FOOTER = """\
  end subroutine funcv_user
end module gtperf_funcv_user_mod
"""

def _parse_mini(lines: List[str]) -> Tuple[List[str], List[str]]:
    indep: List[str] = []
    eqs:   List[str] = []
    for raw in lines:
        s = raw.strip()
        if not s or s.startswith('#'):
            continue
        if s.startswith("var "):
            indep.append(s[4:].strip())
        elif s.startswith("eq "):
            eqs.append(s[3:].strip())
        else:
            raise ValueError(f"Unrecognized line: {raw}")
    if not indep:
        raise ValueError("No 'var' lines found.")
    if not eqs:
        raise ValueError("No 'eq' lines found.")
    return indep, eqs

_X_TOKEN = re.compile(r"\bX\[(\d+)\]")
_FLOAT_LIT = re.compile(r'(?<!\w)(?:\d+\.\d*|\.\d+|\d+(?:\.\d*)?[eE][+\-]?\d+)(?!\w)')  # floats only

def _to_fortran_expr_phase4(expr: str) -> str:
    """Phase-4: simple translator (no intrinsics)."""
    out = _X_TOKEN.sub(lambda m: f"x({int(m.group(1))})", expr)  # X[i] -> x(i)
    out = out.replace("^", "**")                                  # ^ -> **
    out = _FLOAT_LIT.sub(lambda m: f"{m.group(0)}_C_DOUBLE", out) # floats -> double kind
    return out

def _emit_fortran_phase4(indep, eqs):
    body = []
    body.append("    ! Independent variables (registry order)")
    for i, name in enumerate(indep, 1):
        body.append(f"    !   {i}: {name}")
    body.append("")
    body.append("    fvec(:) = 0.0_C_DOUBLE")
    body.append("")
    body.append("    ! Residual equations")
    for i, e in enumerate(eqs, 1):
        fexpr = _to_fortran_expr_phase4(e)
        body.append(f"    if ({i} <= n) fvec({i}) = {fexpr}")
    return FORTRAN_HEADER + "\n".join(body) + "\n" + FORTRAN_FOOTER

# ---------- Phase 5 helpers (graph-mode + intrinsics) ----------

# Station vector field indices (1-based Fortran) aligned with your spec
_FIELD_IDX: Dict[str, int] = {
    "W": 1, "T": 2, "TS": 3, "P": 4, "PS": 5, "M": 6, "XM": 6,
    "RHO": 8, "CP": 9, "CPS": 10, "H": 11, "HS": 12, "FI": 13, "FIS": 14,
    "R": 15, "FAR": 16, "WAR": 17,
    # Power fields are scalars, not part of station vectors:
    "PWR_DMD": -1, "PWR_SUPP": -1,
}

# Float normalization: force all numeric literals (ints and floats) to _C_DOUBLE
# (also keep Phase-4 behavior for floats; we just broaden here to make life easy)
_ANY_NUM = re.compile(r'(?<!\w)(?:\d+\.\d*|\.\d+|\d+(?:\.\d*)?(?:[eE][+\-]?\d+)?)(?!\w)')

def _force_double_literals(expr: str) -> str:
    # Only suffix real literals, not integers (avoids x(1_C_DOUBLE))
    return _FLOAT_LIT.sub(lambda m: f"{m.group(0)}_C_DOUBLE", expr)

def _expand_x(expr: str) -> str:
    return _X_TOKEN.sub(lambda m: f"x({int(m.group(1))})", expr)

def _map_pow(expr: str) -> str:
    return expr.replace("^", "**")

def _expand_brackets(expr: str) -> str:
    """
    [COMP.out1.W] -> COMP_out1(1)
    [COMP.in1]    -> COMP_in1
    """
    def rep(m):
        inner = m.group(1).strip()
        # NEW: if it's not a component ref (e.g. it's X[1]), leave it unchanged
        if "." not in inner:
            return "[" + inner + "]"

        parts = inner.split(".")
        if len(parts) == 2:
            comp, port = parts
            return f"{comp}_{port.lower()}"
        if len(parts) != 3:
            raise ValueError(f"Bad bracket ref: [{inner}]")
        comp, port, field = parts
        field = field.upper()
        if field not in _FIELD_IDX:
            raise ValueError(f"Unknown field [{field}] in [{inner}]")
        idx = _FIELD_IDX[field]
        if idx == -1:
            return f"{comp}_{field.lower()}"   # scalar power field
        return f"{comp}_{port.lower()}({idx})"
    return re.sub(r"\[([^\]]+)\]", rep, expr)

def _expand_intrinsics(expr: str, power_map: Dict[str, Dict[str, List[str]]]) -> str:
    s = expr.strip()
    # eq_tol(expr, tol) -> (expr)/(tol)
    s = re.sub(r"eq_tol\s*\((.+)\s*,\s*([^)]+)\)", r"(\1)/(\2)", s)

    # shaft_balance("NAME"): (sum(supply) - sum(demand))
    def _sb(m):
        name = m.group(1)
        pm = power_map.get(name)
        if not pm:
            raise ValueError(f"shaft_balance('{name}') has no 'power' entry in JSON.")
        sup_terms = pm.get("supply", [])
        dmd_terms = pm.get("demand", [])
        # Expand bracket refs inside terms
        st = " + ".join(_expand_brackets(t) for t in sup_terms) or "0_C_DOUBLE"
        dt = " + ".join(_expand_brackets(t) for t in dmd_terms) or "0_C_DOUBLE"
        return f"(({st}) - ({dt}))"
    s = re.sub(r"shaft_balance\(\s*['\"]([^'\"]+)['\"]\s*\)", _sb, s)

    # flowmatch([A.out1], [B.in1]) -> (A_out1(1) - B_in1(1))
    s = re.sub(
        r"flowmatch\(\s*(\[[^\]]+\])\s*,\s*(\[[^\]]+\])\s*\)",
        lambda m: f"({_expand_brackets(m.group(1))}(1) - {_expand_brackets(m.group(2))}(1))",
        s,
    )
    return s

def _fx(expr: str, power_map: Dict[str, Dict[str, List[str]]]) -> str:
    s = _expand_brackets(expr)
    s = _expand_intrinsics(s, power_map)
    s = _map_pow(s)
    s = _expand_x(s)
    s = _force_double_literals(s)
    return s

def _emit_graph_mode(spec: dict) -> str:
    """
    Minimal graph-mode emitter to support Phase-5 smoke:
    - Supports CompressorDP and CDNozzleDP as lightweight analytic models.
    - Populates station arrays and simple power scalars so intrinsics can evaluate.
    - Does NOT call your native Fortran wrappers (keeps build simple).
      You can swap the 'model' blocks with real wrapper calls later.
    """
    comps  = spec.get("components", [])
    indep  = spec["indep"]
    eqs    = spec["eqs"]
    power  = spec.get("power", {})
    shafts = spec.get("shafts", [])

    # Determine which stations/scalars are needed from expressions and wiring
    text_blob = "\n".join(eqs)
    for c in comps:
        if "in1" in c:   text_blob += "\n" + json.dumps(c["in1"])
        if "in2" in c:   text_blob += "\n" + json.dumps(c["in2"])
        if "params" in c: text_blob += "\n" + json.dumps(c["params"])

    # Collect referenced stations
    station_names = set()
    for m in re.finditer(r"\[([A-Za-z_]\w*)\.(in1|out1|in2|out2)(?:\.[A-Z_]+)?\]", text_blob, flags=re.I):
        station_names.add(f"{m.group(1)}_{m.group(2).lower()}")

    # Collect scalar power names referenced
    power_scalars = set()
    for m in re.finditer(r"\[([A-Za-z_]\w*)\.(?:PWR_DMD|PWR_SUPP)\]", text_blob, flags=re.I):
        comp = m.group(1)
        field = m.group(0).split(".")[-1].strip("[]").lower()  # pwr_dmd/pwr_supp
        power_scalars.add(f"{comp}_{field}")

    # Begin Fortran
    body: List[str] = []
    body.append("    ! Independent variables (registry order)")
    for i, name in enumerate(indep, 1):
        body.append(f"    !   {i}: {name}")
    body.append("")
    body.append("    ! Stations used by expressions")
    for sn in sorted(station_names):
        body.append(f"    real(C_DOUBLE) :: {sn}(17)")
    for ps in sorted(power_scalars):
        body.append(f"    real(C_DOUBLE) :: {ps}")
    if station_names or power_scalars:
        body.append("    ")
        for sn in sorted(station_names):
            body.append(f"    {sn} = 0.0_C_DOUBLE")
        for ps in sorted(power_scalars):
            body.append(f"    {ps} = 0.0_C_DOUBLE")
    body.append("")
    body.append("    fvec(:) = 0.0_C_DOUBLE")
    body.append("")

    # --- Simple component models (enough for smoke) ---
    # Constants
    body.append("    ! --- Minimal component models (no native calls) ---")
    body.append("    real(C_DOUBLE) :: cp_air, gamma_air")
    body.append("    cp_air   = 1006.0_C_DOUBLE")
    body.append("    gamma_air = 1.4_C_DOUBLE")
    body.append("")
    # Helper to set fields from JSON maps
    def set_field(st_name: str, fld: str, value_expr) -> List[str]:
        fldU = fld.upper()
        if fldU not in _FIELD_IDX or _FIELD_IDX[fldU] <= 0:
            return []  # ignore unknown/non-station fields here
        idx = _FIELD_IDX[fldU]
        fexpr = _fx(str(value_expr), power)
        return [f"    {st_name}({idx}) = {fexpr}"]

    for c in comps:
        ctype = c.get("type","")
        cname = c.get("name","")
        params = c.get("params",{}) or {}
        in1    = c.get("in1",{}) or {}
        in2    = c.get("in2",{}) or {}
        # Declare defaults for used stations if not already declared
        # (we already declared all referenced stations; we only assign here)
        if in1:
            body.append(f"    ! {cname}.in1 seeds")
            for k,v in in1.items():
                body.extend(set_field(f"{cname}_in1", k, v))
            body.append("")
        if in2:
            body.append(f"    ! {cname}.in2 seeds")
            for k,v in in2.items():
                body.extend(set_field(f"{cname}_in2", k, v))
            body.append("")
        # Models
        if ctype.lower() == "compressordp":
            # Inputs we care about
            PR  = params.get("PR", 1.0)
            ETA = params.get("ETA", 0.85)
            # Mass continuity
            body.append(f"    ! {cname}: CompressorDP minimal model")
            body.append(f"    {cname}_out1(1) = {cname}_in1(1)")
            # Simple thermo/power (adiabatic-ish)
            # T2 = T1*(1 + (PR^((k-1)/k) - 1)/ETA)
            PRf  = _fx(str(PR), power)
            ETAf = _fx(str(ETA), power)
            body.append(f"    {cname}_out1(2) = {cname}_in1(2) * ( 1.0_C_DOUBLE + ( {PRf}**((gamma_air-1.0_C_DOUBLE)/gamma_air) - 1.0_C_DOUBLE ) / ({ETAf}) )")
            body.append(f"    {cname}_out1(4) = {cname}_in1(4) * ({PRf})")
            # Pass-through some composition fields (optional)
            body.append(f"    {cname}_out1(16) = {cname}_in1(16)")
            body.append(f"    {cname}_out1(17) = {cname}_in1(17)")
            # Power demand: W*cp*T1*((PR^((k-1)/k) - 1)/ETA)
            body.append(f"    {cname}_pwr_dmd = {cname}_in1(1) * cp_air * {cname}_in1(2) * (( {PRf}**((gamma_air-1.0_C_DOUBLE)/gamma_air) - 1.0_C_DOUBLE)/({ETAf}))")
            body.append("")
        elif ctype.lower() == "cdnozzledp":
            body.append(f"    ! {cname}: CDNozzleDP minimal model (mass pass-through)")
            # If params has W7, set inlet massflow; otherwise keep whatever wired
            if "W7" in params:
                body.append(f"    {cname}_in1(1) = {_fx(str(params['W7']), power)}")
            # Out1 massflow = In1 massflow
            body.append(f"    {cname}_out1(1) = {cname}_in1(1)")
            # Pass-through some fields (optional, nonessential for smoke)
            body.append(f"    {cname}_out1(16) = {cname}_in1(16)")
            body.append(f"    {cname}_out1(17) = {cname}_in1(17)")
            body.append("")
        else:
            body.append(f"    ! {cname}: type '{ctype}' not implemented in minimal model; left as zeros\n")

    # Residual equations
    body.append("    ! --- Residual equations ---")
    for i, e in enumerate(eqs, 1):
        fexpr = _fx(e, power)
        body.append(f"    if ({i} <= n) fvec({i}) = {fexpr}")

    return FORTRAN_HEADER + "\n".join(body) + "\n" + FORTRAN_FOOTER

# ---------- Public API ----------

def generate(input_path: str, out_dir: str = "generated") -> Path:
    p = Path(input_path)
    if not p.exists():
        raise FileNotFoundError(input_path)
    text = p.read_text(encoding="utf-8").strip()

    # Try JSON first
    is_json = False
    try:
        data = json.loads(text)
        is_json = True
    except Exception:
        data = None

    if is_json:
        # Graph-mode if "components" present; otherwise algebraic mode
        if isinstance(data, dict) and "components" in data:
            f90 = _emit_graph_mode(data)
        else:
            indep = list(data["indep"])
            eqs   = list(data["eqs"])
            f90   = _emit_fortran_phase4(indep, eqs)
    else:
        # Mini-DSL (algebraic)
        indep, eqs = _parse_mini(text.splitlines())
        f90 = _emit_fortran_phase4(indep, eqs)

    outp = Path(out_dir)
    outp.mkdir(parents=True, exist_ok=True)
    out_file = outp / "funcv_user.f90"
    out_file.write_text(f90, encoding="utf-8")
    return out_file

if __name__ == "__main__":
    import argparse
    ap = argparse.ArgumentParser()
    ap.add_argument("input", help="Path to equations.json or equations.dsl")
    ap.add_argument("--out", default="generated", help="Output dir (default: generated)")
    args = ap.parse_args()
    out = generate(args.input, args.out)
    print(f"Wrote {out}")

