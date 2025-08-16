"""
GT-PERF — Phase 3: Component graph & execution engine (Python)

This module implements the Phase 3 deliverables described in the
GT-PERF-COMPAT-LOG — Component graph & execution engine.

Highlights
- Pure-ctypes loader for libgtperf (Fortran ⇄ C ABI).
- Station = fixed-layout Fortran-order float64 vector (length=17).
- Node/edge graph with up to two inlets/outlets per component.
- DP runner (topological if acyclic; otherwise requires a system & Broyden).
- OD runner (always requires a system & Broyden).
- Mode 3 prints the required literal: "Not yet defined."

Notes
- Component subclasses are thin wrappers around the C-ABI functions.
- Scalar inputs marked `value` in Fortran are passed by value.
- Outputs are passed as pointers and written back to Port.station fields.
- For outputs that don't exist in the Station layout (e.g., nozzle areas),
  we stash them on the component as `last_outputs`.

Author: Phase 3 implementation scaffold
"""
from __future__ import annotations

from dataclasses import dataclass, field
from typing import Dict, Optional, Tuple, List, Callable
import ctypes as C
import numpy as np
import os

# ---------------------------
# Constants & ABI definitions
# ---------------------------
STATION_LEN = 17  # fixed layout per GT-PERF-COMPAT-LOG
MODE_DP = 1
MODE_OD = 2
MODE_TBD = 3

C_INT = C.c_int
C_DOUBLE = C.c_double
C_SIZE_T = C.c_size_t
C_VOID_P = C.c_void_p

# Station indices (0-based in Python)
IDX_W   = 0
IDX_T   = 1
IDX_TS  = 2
IDX_P   = 3
IDX_PS  = 4
IDX_VEL = 5
IDX_XM  = 6
IDX_RHO = 7
IDX_CP  = 8
IDX_CPS = 9
IDX_H   = 10
IDX_HS  = 11
IDX_FI  = 12
IDX_FIS = 13
IDX_R   = 14
IDX_FAR = 15
IDX_WAR = 16

# ---------------------------------
# Station: fixed-layout state vector
# ---------------------------------
class Station(np.ndarray):
    """A Fortran-contiguous 17-long float64 vector with fixed field order."""
    def __new__(cls, buffer: np.ndarray):
        arr = np.asfortranarray(buffer, dtype=np.float64)
        if arr.ndim != 1:
            raise ValueError("Station must be 1-D")
        if arr.size != STATION_LEN:
            raise ValueError(f"Station length must be {STATION_LEN}")
        return np.asarray(arr).view(cls)

    @staticmethod
    def zeros() -> "Station":
        return Station(np.zeros((STATION_LEN,), dtype=np.float64, order="F"))

# -----------------
# Ports and Edges
# -----------------
@dataclass
class Port:
    name: str
    station: Station = field(default_factory=Station.zeros)

@dataclass
class Edge:
    src: Tuple[str, str]  # (node_name, out_port_name)
    dst: Tuple[str, str]  # (node_name, in_port_name)

# -----------------
# Library loader
# -----------------
class GTPerfLib:
    """ctypes loader for libgtperf and Phase 2 dispatcher helpers."""
    def __init__(self, path: Optional[str] = None):
        # Resolve default: project_root/build/<libname>
        if path is None:
            project_root = os.path.abspath(os.path.join(os.path.dirname(__file__), os.pardir))
            default_path = os.path.join(project_root, "build", self._default_name())
            path = default_path if os.path.exists(default_path) else None
        # Load either explicit path or rely on the linker search path
        self.lib = C.CDLL(path or self._default_name())
        self._bind_phase2()

    def _default_name(self) -> str:
        import sys
        if sys.platform == "win32":
            return "gtperf.dll"
        elif sys.platform == "darwin":
            return "libgtperf.dylib"
        else:
            return "libgtperf.so"

    def _bind_phase2(self):
        # Make helpers resilient if a symbol isn't present yet
        if hasattr(self.lib, "set_system_id_c"):
            self.lib.set_system_id_c.argtypes = [C_INT]
            self.lib.set_system_id_c.restype = C_INT
        if hasattr(self.lib, "set_funcv_c"):
            self.lib.set_funcv_c.argtypes = [C_VOID_P]
            self.lib.set_funcv_c.restype = C_INT
        if hasattr(self.lib, "broydn_c"):
            self.lib.broydn_c.argtypes = [C.POINTER(C_DOUBLE), C_INT, C.POINTER(C_INT)]
            self.lib.broydn_c.restype = C_INT
        if hasattr(self.lib, "funcv_eval_c"):
            self.lib.funcv_eval_c.argtypes = [C_INT, C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE)]
            self.lib.funcv_eval_c.restype = None
        if hasattr(self.lib, "get_last_error_c"):
            self.lib.get_last_error_c.argtypes = []
            self.lib.get_last_error_c.restype = C_INT

    # Convenience wrappers (optional)
    def set_system_id(self, system_id: int) -> int:
        return int(self.lib.set_system_id_c(C_INT(system_id))) if hasattr(self.lib, "set_system_id_c") else -1
    def set_funcv(self, c_funptr: Optional[int]) -> int:
        return int(self.lib.set_funcv_c(C_VOID_P(0 if c_funptr is None else c_funptr))) if hasattr(self.lib, "set_funcv_c") else -1
    def broydn(self, x: np.ndarray) -> Tuple[np.ndarray, int, int]:
        if not hasattr(self.lib, "broydn_c"):
            raise RuntimeError("broydn_c not available in library")
        x = np.asfortranarray(x, dtype=np.float64); n = C_INT(x.size); check = C_INT(0)
        rc = int(self.lib.broydn_c(x.ctypes.data_as(C.POINTER(C_DOUBLE)), n, C.byref(check)))
        return x, rc, int(check.value)
    def funcv_eval(self, x: np.ndarray) -> np.ndarray:
        if not hasattr(self.lib, "funcv_eval_c"):
            raise RuntimeError("funcv_eval_c not available in library")
        x = np.asfortranarray(x, dtype=np.float64); f = np.zeros_like(x, order="F"); n = C_INT(x.size)
        self.lib.funcv_eval_c(n, x.ctypes.data_as(C.POINTER(C_DOUBLE)), f.ctypes.data_as(C.POINTER(C_DOUBLE)))
        return f

# -----------------
# Component classes
# -----------------
class Component:
    """Base class for all components; provides safe default behavior."""
    # bind(C) symbol names (override in subclasses if calling native)
    c_symbol_dp: Optional[str] = None
    c_symbol_od: Optional[str] = None
    # if True, we won't call native (safe passthrough)
    safe_stub: bool = True

    def __init__(self, name: str, *, shaft_name: Optional[str] = None, **params):
        self.name = name
        self.shaft_name = shaft_name
        self.in1 = Port("in1")
        self.in2 = Port("in2")
        self.out1 = Port("out1")
        self.out2 = Port("out2")
        self.params: Dict[str, object] = params
        self.last_outputs: Dict[str, float] = {}

    def _call_component(self, lib: GTPerfLib, *, mode: int) -> int:
        if mode == MODE_TBD:
            print("Not yet defined.")
            return 0

        # Safe stub: copy first available inlet to out1
        if self.safe_stub or lib is None:
            src = None
            if np.any(self.in1.station): src = self.in1.station
            elif np.any(self.in2.station): src = self.in2.station
            if src is not None:
                self.out1.station[:] = src
            return 0

        # Native path
        sym = self.c_symbol_dp if mode == MODE_DP else (self.c_symbol_od or self.c_symbol_dp)
        if not sym:
            raise RuntimeError(f"{self.name}: no C symbol defined for mode {mode}")
        func = getattr(lib.lib, sym, None)
        if func is None:
            raise RuntimeError(f"{self.name}: symbol '{sym}' not found in library")
        argtypes, restype, c_args, after = self.build_call_args(lib, func, mode)
        func.argtypes = argtypes
        func.restype = restype
        func(*c_args)
        if after: after()
        return 0

    def run_dp(self, lib: GTPerfLib) -> int: return self._call_component(lib, mode=MODE_DP)
    def run_od(self, lib: GTPerfLib) -> int: return self._call_component(lib, mode=MODE_OD)

    # Override in subclasses that call native:
    def build_call_args(self, lib: GTPerfLib, func: C.CFUNCTYPE, mode: int):
        raise NotImplementedError

# --------- Wired with your bind(C) blocks ---------

class Compressor(Component):
    """DP wired; OD now (12 Aug 2025) wired to compressor_od_c using map tables."""
    c_symbol_dp = "compressor_dp_c"
    c_symbol_od = "compressor_od_c"
    safe_stub = False  # we call native for DP; OD falls back to stub only if maps missing

    def _get_map(self):
        m = self.params.get("map")
        if not m:
            return None
        # minimal sanity
        req = ["w1rstd", "eta", "pr", "xnr", "beta", "sl_pr", "sl_w", "rni1", "f1", "rni2", "f2", "nrow", "ncol", "n_sl"]
        missing = [k for k in req if k not in m]
        if missing:
            raise ValueError(f"{self.name}: map dict missing keys: {missing}")
        return m

    def build_call_args(self, lib: GTPerfLib, func, mode: int):
        # ---------- OFF-DESIGN ----------
        if mode == MODE_OD:
            m = self._get_map()
            if m is None:
                self.safe_stub = True
                return [C.c_void_p], None, tuple(), None
            self.safe_stub = False
        
            s_in = self.in1.station
            T1 = C_DOUBLE(float(s_in[IDX_T]))
            P1 = C_DOUBLE(float(s_in[IDX_P]))
            A2 = C_DOUBLE(float(self.params.get("A2", self.last_outputs.get("A2", 0.03))))
            FAR = C_DOUBLE(float(s_in[IDX_FAR]))
            WAR = C_DOUBLE(float(s_in[IDX_WAR]))
            BETA = C_DOUBLE(float(self.params.get("BETA", 0.5)))
            XNR  = C_DOUBLE(float(self.params.get("XNR", 1.0)))
        
            def _ptr(a: np.ndarray):
                arr = np.asfortranarray(a, dtype=np.float64)
                arr = arr.T
                return arr, arr.ctypes.data_as(C.POINTER(C_DOUBLE))
                
            def _ptr_2darr(a: np.ndarray):  
            # 2D arrays are manually defined as row-major in FORTRAN codes
            # This is the new pointer definition for those 2D arrays.
                arr = np.ascontiguousarray(a, dtype=np.float64)
                return arr, arr.ctypes.data_as(C.POINTER(C_DOUBLE))
        
            # 2D tables
            w1rstd_arr, W1RSTDTABLE = _ptr(m["w1rstd"])
            eta_arr, ETATABLE       = _ptr(m["eta"])
            pr_arr, PRTABLE         = _ptr(m["pr"])
        
            # Reynolds correction (value)
            RNI1 = C_DOUBLE(float(m["rni1"]))
            F1   = C_DOUBLE(float(m["f1"]))
            RNI2 = C_DOUBLE(float(m["rni2"]))
            F2   = C_DOUBLE(float(m["f2"]))
        
            # 1D arrays
            xnr_arr, XNR_ARRAY   = _ptr(m["xnr"])
            beta_arr, BETA_ARRAY  = _ptr(m["beta"])
        
            # sizes (value ints)
            NROW = C_INT(int(m["nrow"]))
            NCOL = C_INT(int(m["ncol"]))
        
            # surge line arrays + length
            slpr_arr, SURGELINE_PR      = _ptr(m["sl_pr"])
            slw_arr, SURGELINE_W1RSTD   = _ptr(m["sl_w"])
            N_SL = C_INT(int(m["n_sl"]))
            
            keepalive = [w1rstd_arr, eta_arr, pr_arr, xnr_arr, beta_arr, slpr_arr, slw_arr]
            
            # Outputs
            W1=C_DOUBLE(); W2=C_DOUBLE(); T2=C_DOUBLE(); TS2=C_DOUBLE()
            P2=C_DOUBLE(); PS2=C_DOUBLE(); VEL2=C_DOUBLE(); XM2=C_DOUBLE()
            RHO2=C_DOUBLE(); CP2=C_DOUBLE(); CPS2=C_DOUBLE()
            H2=C_DOUBLE(); HS2=C_DOUBLE()
            FI2=C_DOUBLE(); FIS2=C_DOUBLE()
            R2=C_DOUBLE(); FAR2=C_DOUBLE(); WAR2=C_DOUBLE()
            PWR_DMD=C_DOUBLE(); SM=C_DOUBLE(); W1RSTD=C_DOUBLE()
            ETA=C_DOUBLE(); PR=C_DOUBLE(); XN=C_DOUBLE()
            error_code = C_INT(0); retcode = C_INT(0) 
        
            # ctypes signature (exact order from gtperf_c_bindings.f90)
            argtypes = (
                [C_DOUBLE]*7 +                      # T1..XNR
                [C.POINTER(C_DOUBLE)]*3 +           # W1RSTDTABLE,ETATABLE,PRTABLE
                [C_DOUBLE]*4 +                      # RNI1,F1,RNI2,F2
                [C.POINTER(C_DOUBLE)]*2 +           # XNR_ARRAY,BETA_ARRAY
                [C_INT]*2 +                         # NROW,NCOL
                [C.POINTER(C_DOUBLE)]*2 + [C_INT] + # SURGELINE_PR,SURGE_W1RSTD,N_SL
                [C.POINTER(C_DOUBLE)]*24 +          # all double outputs
                [C.POINTER(C_INT)]*2                # error_code
            )
            restype = None
            
            c_args = (
                T1,P1,A2,FAR,WAR,BETA,XNR,
                W1RSTDTABLE,ETATABLE,PRTABLE,
                RNI1,F1,RNI2,F2,
                XNR_ARRAY,BETA_ARRAY,
                NROW,NCOL,
                SURGELINE_PR,SURGELINE_W1RSTD,N_SL,
                C.byref(W1), C.byref(W2), C.byref(T2), C.byref(TS2),
                C.byref(P2), C.byref(PS2), C.byref(VEL2), C.byref(XM2),
                C.byref(RHO2), C.byref(CP2), C.byref(CPS2),
                C.byref(H2), C.byref(HS2),
                C.byref(FI2), C.byref(FIS2),
                C.byref(R2), C.byref(FAR2), C.byref(WAR2),
                C.byref(PWR_DMD), C.byref(SM), C.byref(W1RSTD),
                C.byref(ETA), C.byref(PR), C.byref(XN),
                C.byref(error_code), C.byref(retcode)
            )
        
            def after(_keepalive=keepalive):
                s_out = self.out1.station
                s_out[IDX_W]   = W2.value
                s_out[IDX_T]   = T2.value
                s_out[IDX_TS]  = TS2.value
                s_out[IDX_P]   = P2.value
                s_out[IDX_PS]  = PS2.value
                s_out[IDX_VEL] = VEL2.value
                s_out[IDX_XM]  = XM2.value
                s_out[IDX_RHO] = RHO2.value
                s_out[IDX_CP]  = CP2.value
                s_out[IDX_CPS] = CPS2.value
                s_out[IDX_H]   = H2.value
                s_out[IDX_HS]  = HS2.value
                s_out[IDX_FI]  = FI2.value
                s_out[IDX_FIS] = FIS2.value
                s_out[IDX_R]   = R2.value
                s_out[IDX_FAR] = FAR2.value
                s_out[IDX_WAR] = WAR2.value
        
                # Inlet mass flow is computed by OD
                self.in1.station[IDX_W] = W1.value
        
                self.last_outputs = {
                    "A2": float(A2.value),
                    "PWR_DMD": PWR_DMD.value,
                    "SM": SM.value,
                    "W1RSTD": W1RSTD.value,
                    "ETA": ETA.value,
                    "PR": PR.value,
                    "XN": XN.value,
                    "error_code": int(error_code.value),
                    "retcode": int(retcode.value),
                }
        
            return argtypes, restype, c_args, after

        # ---------- DESIGN POINT (unchanged) ----------
        # Inputs (value): T1,P1,PR,ETA,XM2,W1,FAR,WAR
        s_in = self.in1.station
        T1  = C_DOUBLE(float(s_in[IDX_T]))
        P1  = C_DOUBLE(float(s_in[IDX_P]))
        PR  = C_DOUBLE(float(self.params.get("PR", 1.0)))
        ETA = C_DOUBLE(float(self.params.get("ETA", 0.9)))
        XM2 = C_DOUBLE(float(self.params.get("XM2", s_in[IDX_XM])))
        W1  = C_DOUBLE(float(s_in[IDX_W]))
        FAR = C_DOUBLE(float(s_in[IDX_FAR]))
        WAR = C_DOUBLE(float(s_in[IDX_WAR]))

        # Outputs (pointers)
        W2=C_DOUBLE(); T2=C_DOUBLE(); TS2=C_DOUBLE(); P2=C_DOUBLE(); PS2=C_DOUBLE()
        VEL2=C_DOUBLE(); A2=C_DOUBLE(); RHO2=C_DOUBLE(); CP2=C_DOUBLE(); CPS2=C_DOUBLE()
        H2=C_DOUBLE(); HS2=C_DOUBLE(); FI2=C_DOUBLE(); FIS2=C_DOUBLE(); R2=C_DOUBLE()
        FAR2=C_DOUBLE(); WAR2=C_DOUBLE(); PWR_DMD = C_DOUBLE(); retcode = C_INT()

        argtypes = (
            [C_DOUBLE]*8 +                # value inputs
            [C.POINTER(C_DOUBLE)]*18 +    # outputs
            [C.POINTER(C_INT)]            # retcode
        )
        restype = None
        c_args = (
            T1,P1,PR,ETA,XM2,W1,FAR,WAR,
            C.byref(W2),C.byref(T2),C.byref(TS2),C.byref(P2),C.byref(PS2),C.byref(VEL2),
            C.byref(A2),C.byref(RHO2),C.byref(CP2),C.byref(CPS2),C.byref(H2),C.byref(HS2),
            C.byref(FI2),C.byref(FIS2),C.byref(R2),C.byref(FAR2),C.byref(WAR2),C.byref(PWR_DMD),
            C.byref(retcode)
        )

        def after():
            s_out = self.out1.station
            s_out[IDX_W]   = W2.value
            s_out[IDX_T]   = T2.value
            s_out[IDX_TS]  = TS2.value
            s_out[IDX_P]   = P2.value
            s_out[IDX_PS]  = PS2.value
            s_out[IDX_VEL] = VEL2.value
            s_out[IDX_RHO] = RHO2.value
            s_out[IDX_CP]  = CP2.value
            s_out[IDX_CPS] = CPS2.value
            s_out[IDX_H]   = H2.value
            s_out[IDX_HS]  = HS2.value
            s_out[IDX_FI]  = FI2.value
            s_out[IDX_FIS] = FIS2.value
            s_out[IDX_R]   = R2.value
            s_out[IDX_FAR] = FAR2.value
            s_out[IDX_WAR] = WAR2.value
            self.last_outputs = {
                "A2": A2.value,
                "PWR_DMD": PWR_DMD.value,
                "retcode": int(retcode.value),
            }

        return argtypes, restype, c_args, after


class CDNozzle(Component):
    """DP wired for cd_nozzle_dp_c.

    Single outlet:
      - out1 = station 9 (downstream)
    Station 8 is computed for completeness and stored in last_outputs["stn8"].
    """
    c_symbol_dp = "cd_nozzle_dp_c"
    safe_stub = False

    def build_call_args(self, lib: GTPerfLib, func, mode: int):
        if mode != MODE_DP:
            self.safe_stub = True
            return [C.c_void_p], None, tuple(), None

        # Inputs (value): T7,P7,W7,FAR7,WAR7,PAMB,A9Q8,CD8
        s_in = self.in1.station
        T7    = C_DOUBLE(float(s_in[IDX_T]))
        P7    = C_DOUBLE(float(s_in[IDX_P]))
        W7    = C_DOUBLE(float(s_in[IDX_W]))
        FAR7  = C_DOUBLE(float(s_in[IDX_FAR]))
        WAR7  = C_DOUBLE(float(s_in[IDX_WAR]))
        PAMB  = C_DOUBLE(float(self.params.get("PAMB", 101325.0)))
        A9Q8  = C_DOUBLE(float(self.params.get("A9Q8", 1.0)))
        CD8   = C_DOUBLE(float(self.params.get("CD8", 0.98)))

        # Outputs
        # 8-plane (for completeness)
        T8=C_DOUBLE()
        P8=C_DOUBLE()
        W8=C_DOUBLE()
        PS8=C_DOUBLE()
        TS8=C_DOUBLE()
        XM8=C_DOUBLE()
        A8=C_DOUBLE()
        FAR8=C_DOUBLE()
        WAR8 = C_DOUBLE()
        # 9-plane (true outlet)
        T9=C_DOUBLE()
        P9=C_DOUBLE()
        W9=C_DOUBLE()
        PS9=C_DOUBLE()
        TS9=C_DOUBLE()
        XM9=C_DOUBLE()
        A9=C_DOUBLE()
        V9=C_DOUBLE()
        FAR9=C_DOUBLE()
        WAR9 = C_DOUBLE()
        retcode = C_INT()

        argtypes = (
            [C_DOUBLE]*8 +
            [C.POINTER(C_DOUBLE)]*9 +   # 8-plane
            [C.POINTER(C_DOUBLE)]*10 +  # 9-plane
            [C.POINTER(C_INT)]
        )
        restype = None
        c_args = (
            T7,P7,W7,FAR7,WAR7,PAMB,A9Q8,CD8,
            C.byref(T8),C.byref(P8),C.byref(W8),C.byref(PS8),C.byref(TS8),C.byref(XM8),C.byref(A8),C.byref(FAR8),C.byref(WAR8),
            C.byref(T9),C.byref(P9),C.byref(W9),C.byref(PS9),C.byref(TS9),C.byref(XM9),C.byref(A9),C.byref(V9),C.byref(FAR9),C.byref(WAR9),
            C.byref(retcode)
        )

        def after():
            # Write only station 9 to out1
            s9 = self.out1.station
            s9[IDX_T]   = T9.value
            s9[IDX_P]   = P9.value
            s9[IDX_W]   = W9.value
            s9[IDX_PS]  = PS9.value
            s9[IDX_TS]  = TS9.value
            s9[IDX_XM]  = XM9.value
            s9[IDX_FAR] = FAR9.value
            s9[IDX_WAR] = WAR9.value

            # Keep station 8 + geometry in last_outputs for reference
            self.last_outputs = {
                "retcode": int(retcode.value),
                "A8": A8.value, "A9": A9.value, "V9": V9.value,
                "stn8": {
                    "T": T8.value, "P": P8.value, "W": W8.value,
                    "PS": PS8.value, "TS": TS8.value, "M": XM8.value,
                    "FAR": FAR8.value, "WAR": WAR8.value,
                },
            }

        return argtypes, restype, c_args, after

# --------- Stubs for the rest (safe until you share their bind(C) blocks) ---------
class Combustor(Component):      pass
class Turbine(Component):        pass
class Mixer(Component):          pass
class ConvergingNozzleOD(Component): pass

# -----------------
# Graph container
# -----------------
class EngineGraph:
    def __init__(self):
        self.nodes: Dict[str, Component] = {}
        self.edges: List[Edge] = []
        self.shafts: Dict[str, List[str]] = {}  # shaft_name -> [node_names]

    # --- node/edge management ---
    def add(self, comp: Component) -> Component:
        if comp.name in self.nodes:
            raise ValueError(f"Duplicate node name: {comp.name}")
        self.nodes[comp.name] = comp
        if comp.shaft_name:
            self.shafts.setdefault(comp.shaft_name, []).append(comp.name)
        return comp

    def connect(self, src_node: str, src_port: str, dst_node: str, dst_port: str):
        self.edges.append(Edge((src_node, src_port), (dst_node, dst_port)))

    # --- wiring: apply stations across edges ---
    def _propagate(self):
        for e in self.edges:
            src_comp = self.nodes[e.src[0]]
            dst_comp = self.nodes[e.dst[0]]
            src_port = getattr(src_comp, e.src[1])
            dst_port = getattr(dst_comp, e.dst[1])
            # copy values (distinct buffers)
            dst_port.station[:] = src_port.station

    # --- topo sort & cycle detection ---
    def _topological_order(self) -> Tuple[List[str], bool]:
        adj: Dict[str, List[str]] = {n: [] for n in self.nodes}
        indeg: Dict[str, int] = {n: 0 for n in self.nodes}
        for e in self.edges:
            u, v = e.src[0], e.dst[0]
            if u == v:
                continue  # intra-node ports don’t create graph edges here
            adj[u].append(v)
            indeg[v] += 1
        # Kahn
        q: List[str] = [n for n, d in indeg.items() if d == 0]
        order: List[str] = []
        while q:
            u = q.pop(0)
            order.append(u)
            for v in adj[u]:
                indeg[v] -= 1
                if indeg[v] == 0:
                    q.append(v)
        has_cycle = len(order) != len(self.nodes)
        return order, has_cycle

    # --- runners ---
    def run(self, lib: GTPerfLib, mode: int, system: Optional["SystemDefinition"] = None):
        if mode == MODE_TBD:
            print("Not yet defined.")
            return
        order, has_cycle = self._topological_order()
        if mode == MODE_DP and has_cycle and system is None:
            raise RuntimeError("DP run requires a system definition when cycles exist")
        if mode == MODE_OD and system is None:
            raise RuntimeError("OD run requires a system definition")

        if mode == MODE_DP and not has_cycle:
            for name in order:
                comp = self.nodes[name]
                rc = comp.run_dp(lib)
                if rc != 0:
                    raise RuntimeError(f"{name} DP error code {rc}")
                self._propagate()
            return

        # Otherwise use the solver
        assert system is not None
        system.prepare(lib, self)
        x, rc, check = lib.broydn(system.x0)
        system.x = x
        system.on_solve(lib, self, rc, check)

# -----------------
# SystemDefinition (OD and cyclic DP)
# -----------------
@dataclass
class SystemDefinition:
    """Independent variables X and mapping hooks; residuals are Fortran-side."""
    x0: np.ndarray
    system_id: int = 1
    apply_x: Optional[Callable[["EngineGraph", np.ndarray], None]] = None
    pullback: Optional[Callable[["EngineGraph"], None]] = None
    x: Optional[np.ndarray] = None

    def prepare(self, lib: GTPerfLib, graph: EngineGraph):
        lib.set_system_id(self.system_id)
        if self.apply_x is not None:
            self.apply_x(graph, self.x0)

    def on_solve(self, lib: GTPerfLib, graph: EngineGraph, rc: int, check: int):
        if rc != 0:
            raise RuntimeError(f"BROYDN error rc={rc}, check={check}")
        if self.pullback is not None and self.x is not None:
            self.pullback(graph)

