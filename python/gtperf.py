# gtperf.py
import os, sys, ctypes as C
import numpy as np

def _lib_name():
    if sys.platform.startswith("win"):
        return "gtperf.dll"
    elif sys.platform == "darwin":
        return "libgtperf.dylib"
    else:
        return "libgtperf.so"

LIB_PATH = os.path.join(os.path.dirname(__file__), "..", "build", _lib_name())
_lib = C.CDLL(os.path.abspath(LIB_PATH))

# ctypes aliases
c_int = C.c_int
c_double = C.c_double
c_size_t = C.c_size_t
c_void_p = C.c_void_p

# =========================
# Phase 1: component wrappers
# =========================

# compressor_dp_c: 8 inputs + 18 outputs + 1 int* retcode = 27 args
_lib.compressor_dp_c.argtypes = [c_double]*8 + [C.POINTER(c_double)]*18 + [C.POINTER(c_int)]
_lib.compressor_dp_c.restype = None

# cd_nozzle_dp_c: 8 inputs + 19 outputs + 1 int* retcode = 28 args
_lib.cd_nozzle_dp_c.argtypes = [c_double]*8 + [C.POINTER(c_double)]*19 + [C.POINTER(c_int)]
_lib.cd_nozzle_dp_c.restype = None

# cd_nozzle_od_c: 21 inputs + 24 outputs + 1 int* retcode = 28 args
_lib.compressor_od_c.argtypes = (
    [c_double]*7 +                    # T1,P1,A2,FAR,WAR,BETA,XNR
    [C.POINTER(c_double)]*3 +         # W1RSTDTABLE,ETATABLE,PRTABLE  (2D, F-order)
    [c_double]*4 +                    # RNI1,F1,RNI2,F2
    [C.POINTER(c_double)]*2 +         # XNR_ARRAY,BETA_ARRAY
    [c_int]*2 +                       # NROW,NCOL
    [C.POINTER(c_double)]*2 + [c_int] # SURGELINE_PR,SURGE_W1RSTD,N_SL
    + [C.POINTER(c_double)]*24        # outputs
    + [C.POINTER(c_int)]*2            # retcode
)
_lib.compressor_od_c.restype = None


# read_map_file_c unchanged
_lib.read_map_file_c.argtypes = [
    c_void_p, c_size_t,
    C.POINTER(c_double), C.POINTER(c_double), C.POINTER(c_double), C.POINTER(c_double),
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=2, flags="F_CONTIGUOUS"), 
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=2, flags="F_CONTIGUOUS"), 
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=2, flags="F_CONTIGUOUS"), 
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=1, flags="F_CONTIGUOUS"),
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=1, flags="F_CONTIGUOUS"),
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=1, flags="F_CONTIGUOUS"),
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=1, flags="F_CONTIGUOUS"),
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=1, flags="F_CONTIGUOUS"),
    np.ctypeslib.ndpointer(dtype=np.float64, ndim=1, flags="F_CONTIGUOUS"),
    C.POINTER(c_int), C.POINTER(c_int), C.POINTER(c_int),
    C.POINTER(c_int) # retcode
]
_lib.read_map_file_c.restype = None

# ------------ Convenience wrappers ------------

def compressor_dp(T1,P1,PR,ETA,XM2,W1,FAR,WAR):
    # 18 outputs
    W2 = c_double(); T2 = c_double(); TS2 = c_double()
    P2 = c_double(); PS2 = c_double(); VEL2 = c_double()
    A2 = c_double(); RHO2 = c_double(); CP2 = c_double(); CPS2 = c_double()
    H2 = c_double(); HS2 = c_double(); FI2 = c_double(); FIS2 = c_double()
    R2 = c_double(); FAR2 = c_double(); WAR2 = c_double(); PWR_DMD = c_double()
    ret = c_int(0)
    _lib.compressor_dp_c(
        c_double(T1), c_double(P1), c_double(PR), c_double(ETA),
        c_double(XM2), c_double(W1), c_double(FAR), c_double(WAR),
        C.byref(W2), C.byref(T2), C.byref(TS2), C.byref(P2), C.byref(PS2),
        C.byref(VEL2), C.byref(A2), C.byref(RHO2), C.byref(CP2), C.byref(CPS2),
        C.byref(H2), C.byref(HS2), C.byref(FI2), C.byref(FIS2), C.byref(R2),
        C.byref(FAR2), C.byref(WAR2), C.byref(PWR_DMD),
        C.byref(ret)
    )
    out = (W2.value,T2.value,TS2.value,P2.value,PS2.value,VEL2.value,A2.value,RHO2.value,
           CP2.value,CPS2.value,H2.value,HS2.value,FI2.value,FIS2.value,R2.value,FAR2.value,WAR2.value,PWR_DMD.value)
    return out, int(ret.value)


def cd_nozzle_dp(T7,P7,W7,FAR7,WAR7,PAMB,A9Q8,CD8):
    # 19 outputs
    T8 = c_double(); P8 = c_double(); W8 = c_double(); PS8 = c_double(); TS8 = c_double()
    XM8 = c_double(); A8 = c_double(); FAR8 = c_double(); WAR8 = c_double()
    T9 = c_double(); P9 = c_double(); W9 = c_double(); PS9 = c_double(); TS9 = c_double()
    XM9 = c_double(); A9 = c_double(); V9 = c_double(); FAR9 = c_double(); WAR9 = c_double()
    ret = c_int(0)
    _lib.cd_nozzle_dp_c(
        c_double(T7), c_double(P7), c_double(W7), c_double(FAR7),
        c_double(WAR7), c_double(PAMB), c_double(A9Q8), c_double(CD8),
        C.byref(T8), C.byref(P8), C.byref(W8), C.byref(PS8), C.byref(TS8),
        C.byref(XM8), C.byref(A8), C.byref(FAR8), C.byref(WAR8),
        C.byref(T9), C.byref(P9), C.byref(W9), C.byref(PS9), C.byref(TS9),
        C.byref(XM9), C.byref(A9), C.byref(V9), C.byref(FAR9), C.byref(WAR9),
        C.byref(ret)
    )
    out = (T8.value,P8.value,W8.value,PS8.value,TS8.value,XM8.value,A8.value,FAR8.value,WAR8.value,
           T9.value,P9.value,W9.value,PS9.value,TS9.value,XM9.value,A9.value,V9.value,FAR9.value,WAR9.value)
    return out, int(ret.value)


# Below is written to make FORTRAN and python compatible for 2D arrays.
# The problem was that FORTRAN was trying to read a 80x80 array into NROWxNCOL
# dimension array (let's say 10x15). This caused most of 10x15 array to be 
# filled with zeros (and the array itself turns out to be garbage.)
MAXN = 80

def pack_maps(m):
    """
    From full 80×80/80 Fortran-order buffers + sizes, return:
      - compact views sized to NROW×NCOL (no copies)
      - plus the original full buffers (for passing back to Fortran later)
    """
    nrow = int(m["nrow"]); ncol = int(m["ncol"]); nsl = int(m["n_sl"])

    # sanity checks
    if not (0 < nrow <= MAXN and 0 < ncol <= MAXN and 0 <= nsl <= MAXN):
        raise ValueError(f"Invalid sizes: nrow={nrow}, ncol={ncol}, n_sl={nsl}")

    W_full = m["w1rstd"]; E_full = m["eta"]; P_full = m["pr"]
    xnr_full = m["xnr"]; beta_full = m["beta"]
    sl_pr_full = m["sl_pr"]; sl_w_full = m["sl_w"]
    prmin_full = m["prmin"]; prmax_full = m["prmax"]

    # Must be Fortran-order so Fortran sees the right leading dimension (80)
    for A in (W_full, E_full, P_full):
        if not (A.flags["F_CONTIGUOUS"] and A.shape == (MAXN, MAXN) and A.dtype == np.float64):
            raise ValueError("2D buffers must be (80,80) float64, Fortran-order")
    for v in (xnr_full, beta_full, sl_pr_full, sl_w_full, prmin_full, prmax_full):
        if not (v.flags["F_CONTIGUOUS"] and v.shape == (MAXN,) and v.dtype == np.float64):
            raise ValueError("1D buffers must be (80,) float64, Fortran-order")

    # Compact views (no copy): just slice the active portion
    W = W_full[:nrow, :ncol]
    E = E_full[:nrow, :ncol]
    P = P_full[:nrow, :ncol]
    XNR  = xnr_full[:nrow]
    BETA = beta_full[:ncol]
    SL_PR = sl_pr_full[:nsl]
    SL_W  = sl_w_full[:nsl]
    PRMIN = prmin_full[:nrow]
    PRMAX = prmax_full[:nrow]

    # Return both: compact views for Python work, and full buffers for Fortran calls
    return {
        # compact views (use these in Python)
        "rni1":m["rni1"], "f1":m["f1"], "rni2":m["rni2"], "f2":m["f2"],
        "w1rstd": W, "eta": E, "pr": P,
        "xnr": XNR, "beta": BETA,
        "sl_pr": SL_PR, "sl_w": SL_W,
        "prmin": PRMIN, "prmax": PRMAX,
        "nrow": nrow, "ncol": ncol, "n_sl": nsl,

        # full Fortran-order buffers (use these when calling Fortran again)
        "_full_w1rstd": W_full, "_full_eta": E_full, "_full_pr": P_full,
        "_full_xnr": xnr_full, "_full_beta": beta_full,
        "_full_sl_pr": sl_pr_full, "_full_sl_w": sl_w_full,
        "_full_prmin": prmin_full, "_full_prmax": prmax_full,
    }


#def read_map_file(path:str):
#    b = path.encode("utf-8")
#    buf = C.create_string_buffer(b)  # keep alive
#    rni1 = c_double(0.0)
#    rni2 = c_double(0.0)
#    f1 = c_double(0.0)
#    f2 = c_double(0.0)
#    w1rstd = np.zeros((80,80), order="F", dtype=np.float64) # 2D arrays are manually defined as row-major in FORTRAN codes
#    etat   = np.zeros((80,80), order="F", dtype=np.float64) # 2D arrays are manually defined as row-major in FORTRAN codes
#    prtab  = np.zeros((80,80), order="F", dtype=np.float64) # 2D arrays are manually defined as row-major in FORTRAN codes
#    prmin  = np.zeros((80,),   order="F", dtype=np.float64)
#    prmax  = np.zeros((80,),   order="F", dtype=np.float64)
#    sl_pr  = np.zeros((80,),   order="F", dtype=np.float64)
#    xnr    = np.zeros((80,),   order="F", dtype=np.float64)
#    beta   = np.zeros((80,),   order="F", dtype=np.float64)
#    sl_w   = np.zeros((80,),   order="F", dtype=np.float64)
#    ncol = c_int(0); nrow = c_int(0); nsl = c_int(0); ret = c_int(0)
#    _lib.read_map_file_c(
#        C.cast(buf, c_void_p), c_size_t(len(b)),
#        C.byref(rni1), C.byref(f1), C.byref(rni2), C.byref(f2),
#        w1rstd, etat, prtab, prmin, prmax, sl_pr, sl_w, xnr, beta,
#        C.byref(ncol), C.byref(nrow), C.byref(nsl), C.byref(ret)
#    )
#    
#    return dict(rni1=rni1.value, f1=f1.value, rni2=rni2.value, f2=f2.value,
#                w1rstd=w1rstd, eta=etat, pr=prtab, prmin=prmin, prmax=prmax,
#                sl_pr=sl_pr, sl_w=sl_w, xnr=xnr, beta=beta,
#                ncol=ncol.value, nrow=nrow.value, n_sl=nsl.value), int(ret.value)


C_DOUBLE = C.c_double
C_INT = C.c_int
C_SIZE_T = C.c_size_t
C_VOID_P = C.c_void_p

# declare argtypes/restype once (do this at import time)
# C signature we assume (based on your Fortran bind(C)):
# void read_map_file_c(const char* bytes, size_t nbytes,
#   double* rni1, double* f1, double* rni2, double* f2,
#   double* w1, double* eta, double* pr, double* prmin, double* prmax,
#   double* sl_pr, double* sl_w, double* xnr, double* beta,
#   int* ncol, int* nrow, int* nsl, int* retcode);

_lib.read_map_file_c.argtypes = [
    C_VOID_P, C_SIZE_T,
    C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE),
    C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE),
    C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE),
    C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE),
    C.POINTER(C_DOUBLE), C.POINTER(C_DOUBLE),
    C.POINTER(C_INT), C.POINTER(C_INT), C.POINTER(C_INT), C.POINTER(C_INT),
]
_lib.read_map_file_c.restype = None

def read_map_file(path: str):
    b = path.encode("utf-8")
    buf = C.create_string_buffer(b)  # keepalive

    # scalars
    rni1 = C_DOUBLE(0.0); f1 = C_DOUBLE(0.0)
    rni2 = C_DOUBLE(0.0); f2 = C_DOUBLE(0.0)
    ncol = C_INT(0); nrow = C_INT(0); nsl = C_INT(0); ret = C_INT(0)

    # fixed-size Fortran-order buffers Fortran expects
    w1rstd = np.zeros((80, 80), dtype=np.float64, order="F")
    etat   = np.zeros((80, 80), dtype=np.float64, order="F")
    prtab  = np.zeros((80, 80), dtype=np.float64, order="F")
    prmin  = np.zeros((80,),    dtype=np.float64, order="F")
    prmax  = np.zeros((80,),    dtype=np.float64, order="F")
    sl_pr  = np.zeros((80,),    dtype=np.float64, order="F")
    sl_w   = np.zeros((80,),    dtype=np.float64, order="F")
    xnr    = np.zeros((80,),    dtype=np.float64, order="F")
    beta   = np.zeros((80,),    dtype=np.float64, order="F")

    _lib.read_map_file_c(
        C.cast(buf, C_VOID_P), C_SIZE_T(len(b)),
        C.byref(rni1), C.byref(f1), C.byref(rni2), C.byref(f2),
        w1rstd.ctypes.data_as(C.POINTER(C_DOUBLE)),
        etat.ctypes.data_as(C.POINTER(C_DOUBLE)),
        prtab.ctypes.data_as(C.POINTER(C_DOUBLE)),
        prmin.ctypes.data_as(C.POINTER(C_DOUBLE)),
        prmax.ctypes.data_as(C.POINTER(C_DOUBLE)),
        sl_pr.ctypes.data_as(C.POINTER(C_DOUBLE)),
        sl_w.ctypes.data_as(C.POINTER(C_DOUBLE)),
        xnr.ctypes.data_as(C.POINTER(C_DOUBLE)),
        beta.ctypes.data_as(C.POINTER(C_DOUBLE)),
        C.byref(ncol), C.byref(nrow), C.byref(nsl), C.byref(ret)
    )

    if ret.value != 0:
        raise RuntimeError(f"read_map_file_c returned error {ret.value}")

    raw = dict(
        rni1=rni1.value, f1=f1.value, rni2=rni2.value, f2=f2.value,
        w1rstd=w1rstd, eta=etat, pr=prtab,
        prmin=prmin, prmax=prmax, sl_pr=sl_pr, sl_w=sl_w,
        xnr=xnr, beta=beta, ncol=ncol.value, nrow=nrow.value, n_sl=nsl.value
    )
    return pack_maps(raw), int(ret.value)




# =========================
# Phase 2: Broyden dispatcher bindings
# =========================

# C signatures
# void set_system_id_c(int id);
_lib.set_system_id_c.argtypes = [c_int]
_lib.set_system_id_c.restype  = None

# void set_funcv_c(void* fp);  // C function pointer, or NULL to clear
_lib.set_funcv_c.argtypes = [c_void_p]
_lib.set_funcv_c.restype  = None

# int broydn_c(double* x, int n, int* check);
_lib.broydn_c.argtypes = [C.POINTER(c_double), c_int, C.POINTER(c_int)]
_lib.broydn_c.restype  = c_int

# int funcv_eval_c(int n, const double* x, double* fvec);  // dev helper
_lib.funcv_eval_c.argtypes = [c_int, C.POINTER(c_double), C.POINTER(c_double)]
_lib.funcv_eval_c.restype  = c_int

# Python-callable signature for FUNCV callbacks:
# void funcv(int n, const double* x, double* fvec);
FUNCV_CB = C.CFUNCTYPE(None, c_int, C.POINTER(c_double), C.POINTER(c_double))

# --- Convenience wrappers (dispatcher) ---

def set_system_id(i:int) -> None:
    _lib.set_system_id_c(c_int(i))

def set_funcv(cb_or_none):
    """Install a Python FUNCV callback, or pass None to clear it."""
    if cb_or_none is None:
        _lib.set_funcv_c(c_void_p(0))
        set_funcv._last_cb = None
        return
    cb = FUNCV_CB(cb_or_none)
    # keep reference alive
    set_funcv._last_cb = cb
    _lib.set_funcv_c(C.cast(cb, c_void_p))

def funcv_eval(x_np: np.ndarray) -> np.ndarray:
    """Call current FUNCV once (no solver). Returns residual vector."""
    x = np.ascontiguousarray(x_np, dtype=np.float64)
    f = np.empty_like(x)
    n = c_int(x.size)
    _lib.funcv_eval_c(n, x.ctypes.data_as(C.POINTER(c_double)), f.ctypes.data_as(C.POINTER(c_double)))
    return f

def broydn(x_np: np.ndarray):
    """
    Solve with native BROYDN via dispatcher FUNCV.
    Returns (x, check) to match smoke_test.py.
    """
    x = np.ascontiguousarray(x_np, dtype=np.float64)
    n = c_int(x.size)
    check = c_int(0)
    _ = _lib.broydn_c(x.ctypes.data_as(C.POINTER(c_double)), n, C.byref(check))
    return x, int(check.value)

# Back-compat alias (your previous name)
def broyden(x_np: np.ndarray):
    x, check = broydn(x_np)
    # If you want the numeric error code too, uncomment the C call above and return it.
    return x, check

# --- Example Python FUNCV callbacks (for testing only) ---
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

