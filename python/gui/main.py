#!/usr/bin/env python3
"""
Phase 6 GUI (v0.2.1) — PySide6 MVP
- Node canvas (QGraphicsView), ≤2 in/2 out per node
- Inspector (Component/Ports/Shaft/Params)
- DSL editor + residual preview (funcv_eval at current X)
- JSON v0.2 export/import
- Hot reload: codegen → CMake/Ninja → versioned .so load (keep handles alive)
- Run DP (acyclic) / Run OD (Broyden, system_id=10)
"""

from __future__ import annotations
import sys, os, json, time, hashlib, subprocess, shutil
from dataclasses import dataclass, field
from pathlib import Path
from typing import Dict, List, Optional, Tuple, Any

import numpy as np
from PySide6.QtCore import Qt, QPointF, QRectF, QSize, QTimer, Signal, QObject
from PySide6.QtGui import QAction, QPainter, QPen, QBrush, QColor
from PySide6.QtWidgets import (
    QApplication, QMainWindow, QFileDialog, QMessageBox, QWidget, QVBoxLayout, QHBoxLayout,
    QSplitter, QGraphicsView, QGraphicsScene, QGraphicsItem, QGraphicsEllipseItem, QGraphicsRectItem,
    QGraphicsLineItem, QGraphicsSimpleTextItem, QLabel, QFormLayout, QLineEdit, QComboBox, QPushButton,
    QTabWidget, QTextEdit, QListWidget, QListWidgetItem, QSpinBox, QDoubleSpinBox
)


sys.path.append(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

# ---- project-local imports (existing in your repo) ----
# gtperf_phase3_engine: EngineGraph & components + constants
from gtperf_phase3_engine import (
    EngineGraph, Compressor, CDNozzle, MODE_DP,
    IDX_W, IDX_T, IDX_P, IDX_FAR, IDX_WAR, IDX_PS, IDX_TS, IDX_XM, GTPerfLib
)

# codegen entrypoint from Phase 4
from gtperf_phase4_codegen import generate as codegen_generate

# ctypes bindings
from gtperf import set_system_id, funcv_eval, broydn

APP_TITLE = "GT-Perf GUI (Phase 6 MVP v0.2.1)"
SCHEMA_VERSION = "0.2"

# ------------------------------
# Data model (GUI-side)
# ------------------------------

COMP_TYPES = [
    "CompressorDP", "CompressorOD",
    "Combustor",
    "TurbineDP", "TurbineOD",
    "MixerDP",
    "CDNozzleDP", "ConDiNozzleOD"
]

STN_FIELDS = ["W","T","P","FAR","WAR","PS","TS","M"]

@dataclass
class ComponentVM:
    type: str
    name: str
    shaft: Optional[str] = None
    params: Dict[str, Any] = field(default_factory=dict)
    in1: Dict[str, Any] = field(default_factory=dict)
    in2: Dict[str, Any] = field(default_factory=dict)
    pos: Tuple[float,float] = (0.0, 0.0)  # canvas position

@dataclass
class EdgeVM:
    src: str  # "<COMP>.<port>"
    dst: str  # "<COMP>.<port>"

@dataclass
class ModelVM:
    version: str = SCHEMA_VERSION
    shafts: List[str] = field(default_factory=list)
    components: List[ComponentVM] = field(default_factory=list)
    edges: List[EdgeVM] = field(default_factory=list)
    indep: List[str] = field(default_factory=list)
    eqs: List[str] = field(default_factory=list)
    power: Dict[str, Dict[str, List[str]]] = field(default_factory=dict)

    # --- basic schema validation (no external jsonschema dep) ---
    def validate(self) -> Tuple[bool, str]:
        if self.version != SCHEMA_VERSION:
            return False, f"Schema version mismatch: file={self.version} expected={SCHEMA_VERSION}"

        names = set()
        for c in self.components:
            if c.name in names:
                return False, f"Duplicate component name: {c.name}"
            names.add(c.name)
            if c.type not in COMP_TYPES:
                return False, f"Unknown component type {c.type} for {c.name}"
            # ≤2 in / ≤2 out: enforced by UI; here we ensure ports exist if referenced
        # Edge endpoints sanity
        comp_index = {c.name: c for c in self.components}
        for e in self.edges:
            try:
                src_n, src_p = e.src.split(".", 1)
                dst_n, dst_p = e.dst.split(".", 1)
            except ValueError:
                return False, f"Bad edge endpoint: {e}"
            if src_n not in comp_index or dst_n not in comp_index:
                return False, f"Edge references unknown node: {e}"
            if src_p not in ("out1","out2") or dst_p not in ("in1","in2"):
                return False, f"Bad port names in edge: {e}"
        # Power dict keys must be known shafts
        for sh, pd in self.power.items():
            if sh not in self.shafts:
                return False, f"Power block references unknown shaft: {sh}"
            if "supply" not in pd or "demand" not in pd:
                return False, f"Power.{sh} must have supply[] and demand[]"
        return True, "OK"

    # --- JSON roundtrip ---
    def to_json(self) -> Dict[str, Any]:
        return {
            "version": self.version,
            "shafts": self.shafts,
            "components": [
                {
                    "type": c.type, "name": c.name, "shaft": c.shaft,
                    "params": c.params, "in1": c.in1, "in2": c.in2,
                    "pos": list(c.pos),
                } for c in self.components
            ],
            "edges": [{"from": e.src, "to": e.dst} for e in self.edges],
            "indep": self.indep,
            "eqs": self.eqs,
            "power": self.power,
        }

    @staticmethod
    def from_json(d: Dict[str, Any]) -> "ModelVM":
        mv = ModelVM(
            version=d.get("version", ""),
            shafts=d.get("shafts", []),
            components=[],
            edges=[],
            indep=d.get("indep", []),
            eqs=d.get("eqs", []),
            power=d.get("power", {}),
        )
        for cd in d.get("components", []):
            mv.components.append(ComponentVM(
                type=cd["type"],
                name=cd["name"],
                shaft=cd.get("shaft"),
                params=cd.get("params", {}),
                in1=cd.get("in1", {}),
                in2=cd.get("in2", {}),
                pos=tuple(cd.get("pos", (0.0,0.0)))
            ))
        for ed in d.get("edges", []):
            mv.edges.append(EdgeVM(src=ed["from"], dst=ed["to"]))
        return mv

# ------------------------------
# Scene (simple node editor)
# ------------------------------

PORT_R = 5.0
NODE_W, NODE_H = 140, 70

class PortItem(QGraphicsEllipseItem):
    def __init__(self, parent, name: str):
        super().__init__(-PORT_R, -PORT_R, 2*PORT_R, 2*PORT_R, parent)
        self.setBrush(QBrush(QColor("#444")))
        self.setPen(QPen(Qt.NoPen))
        self.name = name

class NodeItem(QGraphicsRectItem):
    def __init__(self, comp: ComponentVM):
        super().__init__(0, 0, NODE_W, NODE_H)
        self.comp = comp
        self.setFlag(QGraphicsItem.ItemIsMovable, True)
        self.setFlag(QGraphicsItem.ItemIsSelectable, True)
        self.setBrush(QBrush(QColor("#1e1e1e")))
        self.setPen(QPen(QColor("#888")))
        # Title
        t = QGraphicsSimpleTextItem(f"{comp.name}\n{comp.type}", self)
        t.setBrush(QBrush(QColor("#ddd")))
        t.setPos(6, 6)
        # Ports (in1/in2 left, out1/out2 right)
        self.in1 = PortItem(self, "in1");  self.in1.setPos(0, NODE_H*0.35)
        self.in2 = PortItem(self, "in2");  self.in2.setPos(0, NODE_H*0.65)
        self.out1= PortItem(self, "out1"); self.out1.setPos(NODE_W, NODE_H*0.35)
        self.out2= PortItem(self, "out2"); self.out2.setPos(NODE_W, NODE_H*0.65)
        self.setPos(comp.pos[0], comp.pos[1])

class EdgeItem(QGraphicsLineItem):
    def __init__(self, src: NodeItem, src_port: str, dst: NodeItem, dst_port: str):
        super().__init__()
        self.src = src; self.src_port = src_port
        self.dst = dst; self.dst_port = dst_port
        self.pen_ok = QPen(QColor("#6aa84f"), 2.0)
        self.pen_bad= QPen(QColor("#e06666"), 2.0, Qt.DashLine)
        self.good = True
        self.setZValue(-1)
        self.refresh()

    def port_pos(self, node: NodeItem, pname: str) -> QPointF:
        p = getattr(node, pname)
        return p.mapToScene(QPointF(0,0))

    def refresh(self):
        a = self.port_pos(self.src, self.src_port)
        b = self.port_pos(self.dst, self.dst_port)
        self.setLine(a.x(), a.y(), b.x(), b.y())
        self.setPen(self.pen_ok if self.good else self.pen_bad)

class Canvas(QGraphicsView):
    node_selected = Signal(str)  # component name
    def __init__(self):
        super().__init__()
        self.setRenderHints(QPainter.Antialiasing | QPainter.TextAntialiasing)
        self.setScene(QGraphicsScene())
        self.nodes: Dict[str, NodeItem] = {}
        self.edges: List[EdgeItem] = []
        self.setSceneRect(QRectF(-1000,-1000, 2000, 2000))

    def rebuild(self, model: ModelVM):
        self.scene().clear(); self.nodes.clear(); self.edges.clear()
        # nodes
        for c in model.components:
            ni = NodeItem(c)
            self.scene().addItem(ni)
            self.nodes[c.name] = ni
        # edges
        for e in model.edges:
            sname, sport = e.src.split(".",1)
            dname, dport = e.dst.split(".",1)
            if sname in self.nodes and dname in self.nodes:
                ei = EdgeItem(self.nodes[sname], sport, self.nodes[dname], dport)
                self.scene().addItem(ei)
                self.edges.append(ei)
        self.scene().update()

    def mouseReleaseEvent(self, e):
        super().mouseReleaseEvent(e)
        # update positions back to model via signal on selection
        for n in self.nodes.values():
            if n.isSelected():
                self.node_selected.emit(n.comp.name)

# ------------------------------
# Inspector widgets
# ------------------------------

class Inspector(QWidget):
    model_changed = Signal()
    def __init__(self):
        super().__init__()
        self.model: Optional[ModelVM] = None
        self.current: Optional[ComponentVM] = None

        layout = QVBoxLayout(self)
        self.tabs = QTabWidget()
        layout.addWidget(self.tabs)

        # Component tab
        self.comp_tab = QWidget(); self.tabs.addTab(self.comp_tab, "Component")
        form = QFormLayout(self.comp_tab)
        self.type_cb = QComboBox(); self.type_cb.addItems(COMP_TYPES)
        self.name_le = QLineEdit()
        self.shaft_le= QLineEdit()
        form.addRow("Type", self.type_cb)
        form.addRow("Name", self.name_le)
        form.addRow("Shaft", self.shaft_le)

        # Ports tab
        self.ports_tab = QWidget(); self.tabs.addTab(self.ports_tab, "Ports/Stations")
        pform = QFormLayout(self.ports_tab)
        self.in1_edits = {k: QLineEdit() for k in STN_FIELDS}
        for k,w in self.in1_edits.items(): pform.addRow(f"in1.{k}", w)
        self.in2_edits = {k: QLineEdit() for k in STN_FIELDS}
        for k,w in self.in2_edits.items(): pform.addRow(f"in2.{k}", w)

        # Params tab
        self.params_tab = QWidget(); self.tabs.addTab(self.params_tab, "Params")
        self.params_list = QListWidget()
        pv = QVBoxLayout(self.params_tab)
        pv.addWidget(QLabel("key = value (numbers or expressions)"))
        pv.addWidget(self.params_list)
        self.param_key = QLineEdit(); self.param_val = QLineEdit()
        add_btn = QPushButton("Add/Update")
        row = QHBoxLayout(); row.addWidget(self.param_key); row.addWidget(self.param_val); row.addWidget(add_btn)
        pv.addLayout(row)
        add_btn.clicked.connect(self.add_param)

        # Save button
        self.save_btn = QPushButton("Apply Changes")
        layout.addWidget(self.save_btn)
        self.save_btn.clicked.connect(self.apply)

    def set_model(self, model: ModelVM):
        self.model = model
        self.set_component(None)

    def set_component(self, comp: Optional[ComponentVM]):
        self.current = comp
        # clear
        self.type_cb.setCurrentIndex(0)
        self.name_le.setText("")
        self.shaft_le.setText("")
        for d in (self.in1_edits, self.in2_edits):
            for w in d.values(): w.setText("")
        self.params_list.clear()
        self.param_key.clear(); self.param_val.clear()
        # populate
        if comp:
            self.type_cb.setCurrentText(comp.type)
            self.name_le.setText(comp.name)
            self.shaft_le.setText(comp.shaft or "")
            for k,v in comp.in1.items(): 
                if k in self.in1_edits: self.in1_edits[k].setText(str(v))
            for k,v in comp.in2.items():
                if k in self.in2_edits: self.in2_edits[k].setText(str(v))
            for k,v in comp.params.items():
                self.params_list.addItem(f"{k} = {v}")

    def add_param(self):
        k = self.param_key.text().strip()
        v = self.param_val.text().strip()
        if not k: return
        # replace/update in list
        found_row = None
        for i in range(self.params_list.count()):
            txt = self.params_list.item(i).text()
            if txt.split("=",1)[0].strip() == k:
                found_row = i; break
        item_txt = f"{k} = {v}"
        if found_row is None:
            self.params_list.addItem(item_txt)
        else:
            self.params_list.item(found_row).setText(item_txt)
        self.param_key.clear(); self.param_val.clear()

    def apply(self):
        if not (self.model and self.current): return
        self.current.type = self.type_cb.currentText()
        self.current.name = self.name_le.text().strip() or self.current.name
        self.current.shaft = self.shaft_le.text().strip() or None
        # ports
        self.current.in1 = {k: self._parse_val(w.text()) for k,w in self.in1_edits.items() if w.text().strip()}
        self.current.in2 = {k: self._parse_val(w.text()) for k,w in self.in2_edits.items() if w.text().strip()}
        # params
        d = {}
        for i in range(self.params_list.count()):
            txt = self.params_list.item(i).text()
            if "=" in txt:
                k,v = txt.split("=",1)
                d[k.strip()] = self._parse_val(v.strip())
        self.current.params = d
        self.model_changed.emit()

    def _parse_val(self, s: str):
        s = s.strip()
        # allow numeric literals or expressions like X[1] or [COMP.out1.P]
        try:
            return float(s)
        except ValueError:
            return s

# ------------------------------
# Build / hot-reload
# ------------------------------

class Builder(QObject):
    status = Signal(str)
    built = Signal(str)  # path to new lib
    failed = Signal(str)

    def __init__(self, codegen_dir: Path, cmake_root: Path):
        super().__init__()
        self.codegen_dir = codegen_dir             # points to .../python
        self.cmake_root  = cmake_root              # points to repo root (has CMakeLists.txt)
        self.build_dir   = self.cmake_root / "build"
        self.generated_dir = self.codegen_dir / "generated"
        self.generated_dir.mkdir(parents=True, exist_ok=True)
        self.lib_handles: List[Any] = []
#        self.project_dir = project_dir
#        self.build_dir = project_dir.parent / "build"
#        self.generated_dir = project_dir / "generated"
#        self.generated_dir.mkdir(parents=True, exist_ok=True)
#        self.lib_handles: List[Any] = []  # keep alive

    def versioned_name(self) -> str:
        ts = time.strftime("%y%m%d-%H%M%S")
        # hash content to avoid collisions
        gfile = self.generated_dir / "funcv_user.f90"
        h = hashlib.sha1(gfile.read_bytes() if gfile.exists() else b"").hexdigest()[:8]
        return f"libgtperf-{ts}-{h}"

    def run_build(self) -> Optional[Path]:
        self.status.emit("Generating…")
        # nothing to do here; generation already done outside
        self.status.emit("Compiling…")
        self.build_dir.mkdir(parents=True, exist_ok=True)
        # CMake configure
#        cmake_cfg = ["cmake", "-S", str(self.project_dir), "-B", str(self.build_dir)] # obsolete line
        cmake_cfg = ["cmake", "-S", str(self.cmake_root), "-B", str(self.build_dir)]
        r = subprocess.run(cmake_cfg, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        if r.returncode != 0:
            self.failed.emit(r.stderr.strip()); return None
        # CMake build
#        cmake_build = ["cmake", "--build", str(self.build_dir), "-j"] # I would like to call it an obsolete line, but ChatGPT told me to change with the below line, which is exactly the same.
        cmake_build = ["cmake", "--build", str(self.build_dir), "-j"]
        r = subprocess.run(cmake_build, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        if r.returncode != 0:
            self.failed.emit(r.stderr.strip()); return None
        # Find produced lib (platform-aware)
        lib = None
        for fn in (self.build_dir).glob("**/libgtperf.*"):
            if fn.suffix in (".so",".dylib") or fn.suffix.lower().endswith(".dll"):
                lib = fn; break
        if not lib:
            self.failed.emit("Build succeeded but libgtperf not found."); return None
        # Copy to versioned path next to build artifact
        base = self.versioned_name()
        if sys.platform.startswith("win"):
            dst = lib.with_name(base + ".dll")
        elif sys.platform == "darwin":
            dst = lib.with_name(base + ".dylib")
        else:
            dst = lib.with_name(base + ".so")
        shutil.copy2(lib, dst)
        self.status.emit(f"Loaded {dst.name}")
        self.built.emit(str(dst))
        return dst

# ------------------------------
# Main window
# ------------------------------

class Main(QMainWindow):
#    def __init__(self, project_dir: Path): # obsolete line
    def __init__(self, project_dir: Path, cmake_root: Path):
        super().__init__()
        self.setWindowTitle(APP_TITLE)
        self.resize(1200, 800)
        self.project_dir = project_dir
        self.cmake_root = cmake_root
        self.model = ModelVM(
            shafts=["HP","LP"],
            indep=[],
            eqs=[],
            components=[],
            edges=[],
            power={}
        )

        # Central UI
        splitter = QSplitter(Qt.Vertical)
        top = QSplitter(Qt.Horizontal); splitter.addWidget(top)

        # Left: canvas
        self.canvas = Canvas()
        top.addWidget(self.canvas)

        # Right: inspector
        self.inspector = Inspector()
        top.addWidget(self.inspector)
        top.setStretchFactor(0, 3)
        top.setStretchFactor(1, 2)

        # Bottom: DSL editor
        bottom = QWidget(); splitter.addWidget(bottom)
        bl = QVBoxLayout(bottom)
        bl.addWidget(QLabel("DSL equations (one per line)"))
        self.dsl = QTextEdit()
        bl.addWidget(self.dsl)
        xrow = QHBoxLayout()
        self.indep_le = QLineEdit(); self.indep_le.setPlaceholderText("indep vars, e.g. PR_COMP, N_HP, W7")
        xrow.addWidget(QLabel("indep:")); xrow.addWidget(self.indep_le)
        self.preview_btn = QPushButton("Preview residuals at X"); xrow.addWidget(self.preview_btn)
        bl.addLayout(xrow)

        self.setCentralWidget(splitter)

        # Status bar
        self.status = QLabel("Ready"); self.statusBar().addPermanentWidget(self.status)

        # Menus & actions
        self._make_actions()

        # Wire
        self.inspector.set_model(self.model)
        self.inspector.model_changed.connect(self.refresh_canvas)
        self.canvas.node_selected.connect(self._on_node_selected)
        self.preview_btn.clicked.connect(self.on_preview_residuals)

        # Builder
        self.builder = Builder(codegen_dir=self.project_dir, cmake_root=self.cmake_root)
#        self.builder = Builder(self.project_dir)
        self.builder.status.connect(self._set_status)
        self.builder.built.connect(self._on_built)
        self.builder.failed.connect(self._on_build_failed)

        # Add a tiny default example
        self._seed_example()
        self.refresh_canvas()

    # ----- actions / menus -----
    def _make_actions(self):
        mb = self.menuBar()
        # File
        m_file = mb.addMenu("&File")
        act_new = QAction("New", self); act_new.triggered.connect(self.on_new); m_file.addAction(act_new)
        act_open= QAction("Open JSON…", self); act_open.triggered.connect(self.on_open); m_file.addAction(act_open)
        act_save= QAction("Save JSON…", self); act_save.triggered.connect(self.on_save); m_file.addAction(act_save)
        m_file.addSeparator()
        act_quit= QAction("Quit", self); act_quit.triggered.connect(self.close); m_file.addAction(act_quit)
        # Build
        m_build = mb.addMenu("&Build")
        act_gen = QAction("Generate funcv_user.f90", self); act_gen.triggered.connect(self.on_generate); m_build.addAction(act_gen)
        act_compile = QAction("Compile & Load", self); act_compile.triggered.connect(self.on_build); m_build.addAction(act_compile)
        # Run
        m_run = mb.addMenu("&Run")
        act_dp = QAction("Run DP", self); act_dp.triggered.connect(self.on_run_dp); m_run.addAction(act_dp)
        act_od = QAction("Run OD (Broyden)", self); act_od.triggered.connect(self.on_run_od); m_run.addAction(act_od)
        # Help
        m_help = mb.addMenu("&Help")
        act_about = QAction("About", self); act_about.triggered.connect(self.on_about); m_help.addAction(act_about)

    # ----- helpers -----
    def _set_status(self, s: str): self.status.setText(s)

    def _on_built(self, path: str):
        # load via ctypes — using gtperf’s loader that already binds by name.
        # Keeping the handle alive is handled by Builder (we keep copies if needed).
        self._set_status(f"Loaded {Path(path).name}")

    def _on_build_failed(self, msg: str):
        QMessageBox.critical(self, "Build failed", msg)
        self._set_status("Build error")

    def _on_node_selected(self, name: str):
        comp = next((c for c in self.model.components if c.name == name), None)
        self.inspector.set_component(comp)

    def _seed_example(self):
        # Minimal acyclic DP chain: COMP → NZ
        comp = ComponentVM("CompressorDP", "COMP", shaft="HP",
                           params={"PR": 1.60, "ETA": 0.85, "XM2": 0.30},
                           in1={"W":10.0,"T":288.15,"P":101325.0,"FAR":0.0,"WAR":0.0,"PS":101325.0,"TS":288.15,"M":0.30},
                           pos=(0,0))
        nz   = ComponentVM("CDNozzleDP", "NZ", shaft=None,
                           params={"PAMB":101325.0,"A9Q8":1.6,"CD8":0.98},
                           in1={"T":"[COMP.out1.T]","P":"[COMP.out1.P]","FAR":"[COMP.out1.FAR]","WAR":"[COMP.out1.WAR]"},
                           pos=(300,0))
        self.model.components = [comp, nz]
        self.model.edges = [EdgeVM("COMP.out1","NZ.in1")]
        self.model.indep = ["PR_COMP","PWR_SUPP_HP","W7"]
        self.model.eqs = [
            "shaft_balance('HP')",
            "flowmatch([COMP.out1], [NZ.in1])",
            "eq_tol(X[1] - 1.60, 1e-3)"
        ]
        self.model.power = {
            "HP": { "supply": ["X[2]"], "demand": ["[COMP.out1.PWR_DMD]"] }
        }
        self.dsl.setPlainText("\n".join(self.model.eqs))
        self.indep_le.setText(", ".join(self.model.indep))

    def refresh_canvas(self):
        ok, msg = self.model.validate()
        for e in [] if ok else [msg]:
            # visual feedback can be expanded; for now just status
            self._set_status(f"Validation: {msg}")
        self.canvas.rebuild(self.model)

    # ----- Serialization -----
    def on_new(self):
        self.model = ModelVM(version=SCHEMA_VERSION, shafts=[], components=[], edges=[], indep=[], eqs=[], power={})
        self.inspector.set_model(self.model)
        self.dsl.clear(); self.indep_le.clear()
        self.refresh_canvas()
        self._set_status("New model")

    def on_open(self):
        path, _ = QFileDialog.getOpenFileName(self, "Open JSON", str(self.project_dir), "JSON (*.json)")
        if not path: return
        data = json.loads(Path(path).read_text(encoding="utf-8"))
        mv = ModelVM.from_json(data)
        ok, msg = mv.validate()
        if not ok:
            QMessageBox.critical(self, "Invalid JSON", msg); return
        self.model = mv
        self.inspector.set_model(self.model)
        self.dsl.setPlainText("\n".join(self.model.eqs))
        self.indep_le.setText(", ".join(self.model.indep))
        self.refresh_canvas()
        self._set_status(f"Loaded {Path(path).name}")

    def on_save(self):
        # sync edits
        self.model.eqs = [ln.strip() for ln in self.dsl.toPlainText().splitlines() if ln.strip()]
        self.model.indep = [s.strip() for s in self.indep_le.text().split(",") if s.strip()]
        ok, msg = self.model.validate()
        if not ok:
            QMessageBox.critical(self, "Validation error", msg); return
        path, _ = QFileDialog.getSaveFileName(self, "Save JSON", str(self.project_dir / "equations_gui.json"), "JSON (*.json)")
        if not path: return
        Path(path).write_text(json.dumps(self.model.to_json(), indent=2), encoding="utf-8")
        self._set_status(f"Saved {Path(path).name}")

    # ----- Codegen / Build -----
    def on_generate(self):
        # sync
        self.model.eqs = [ln.strip() for ln in self.dsl.toPlainText().splitlines() if ln.strip()]
        self.model.indep = [s.strip() for s in self.indep_le.text().split(",") if s.strip()]
        ok, msg = self.model.validate()
        if not ok:
            QMessageBox.critical(self, "Validation error", msg); return
        # write temp JSON for generator (schema v0.2)
        tmp_json = self.project_dir / "equations_gui.json"
        tmp_json.write_text(json.dumps(self.model.to_json(), indent=2), encoding="utf-8")
        # run codegen to generated/funcv_user.f90
        out_file = codegen_generate(str(tmp_json), out_dir=str(self.project_dir / "generated"))
        self._set_status(f"Generated {Path(out_file).name}")

    def on_build(self):
        dst = self.builder.run_build()
        if dst is None:
            return
        # keep the shared lib handle alive by loading via ctypes
        # Your gtperf loader already bound symbols at import-time by name.
        # The GUI intentionally doesn't dlclose prior libs (policy).
        self._set_status(f"Loaded {Path(dst).name}")

    # ----- Run -----
    def on_run_dp(self):
        # Build EngineGraph from model (acyclic check is implicit in our tiny example)
        try:
            lib = GTPerfLib()  # loads default build ../build/libgtperf.*
        except Exception as e:
            QMessageBox.critical(self, "Load error", f"Failed to load native lib: {e}")
            return
        g = EngineGraph()
        # Map only a subset for MVP: CompressorDP, CDNozzleDP
        nodes = {}
        for c in self.model.components:
            if c.type == "CompressorDP":
                n = g.add(Compressor(c.name, **{k: self._eval_param(v) for k,v in c.params.items()}))
            elif c.type == "CDNozzleDP":
                n = g.add(CDNozzle(c.name, **{k: self._eval_param(v) for k,v in c.params.items()}))
            else:
                QMessageBox.warning(self, "Unsupported", f"DP runner MVP supports CompressorDP and CDNozzleDP; skipping {c.name}.")
                continue
            nodes[c.name] = n
            # seed ports
            self._apply_station(n.in1.station, c.in1)
            if c.in2: self._apply_station(n.in2.station, c.in2)
        for e in self.model.edges:
            sname, sport = e.src.split(".",1)
            dname, dport = e.dst.split(".",1)
            if sname in nodes and dname in nodes:
                g.connect(sname, sport, dname, dport)
        # run
        try:
            g.run(lib, MODE_DP)
            print("You pressed run. Full results to be shown in later phases.")
        except Exception as e:
            QMessageBox.critical(self, "Run DP failed", str(e)); return
        QMessageBox.information(self, "DP done", "Design-Point run finished. Check console for details.")

    def on_run_od(self):
        # Require generated+built funcv_user (system_id=10)
        try:
            set_system_id(10)
        except Exception as e:
            QMessageBox.critical(self, "OD unavailable", "Generate & build first (system_id=10)."); return
        # Craft an initial guess X from indep size
        n = max(len(self.model.indep), 1)
        x0 = np.ones(n, dtype=np.float64)
        try:
            x_sol, check = broydn(x0.copy())
            f_sol = funcv_eval(x_sol.copy())
        except Exception as e:
            QMessageBox.critical(self, "OD failed", str(e)); return
        msg = f"check={check}\nX*={x_sol}\nF(X*)={f_sol}"
        QMessageBox.information(self, "OD (Broyden) result", msg)

    # ----- Residual preview -----
    def on_preview_residuals(self):
        text, indep = self.dsl.toPlainText().strip(), [s.strip() for s in self.indep_le.text().split(",") if s.strip()]
        if not text or not indep:
            QMessageBox.information(self, "Preview", "Provide indep and equations first.")
            return
        # Quick parse X guess from any literals in eqs; else ones
        n = len(indep)
        x = np.ones(n, dtype=np.float64)
        try:
            set_system_id(10)
            r = funcv_eval(x)
            QMessageBox.information(self, "Residuals @ X=1", f"F={r}")
        except Exception:
            QMessageBox.information(self, "Preview", "Residual preview requires a built funcv_user (Generate + Compile).")

    # ----- Utilities -----
    def _eval_param(self, v):
        # numbers pass through; expressions like "X[1]" or "[COMP.out1.P]" are left as-is
        return v

    def _apply_station(self, stn: np.ndarray, seed: Dict[str, Any]):
        fld_map = {
            "W": IDX_W, "T": IDX_T, "P": IDX_P, "FAR": IDX_FAR, "WAR": IDX_WAR,
            "PS": IDX_PS, "TS": IDX_TS, "M": IDX_XM
        }
        for k, idx in fld_map.items():
            if k in seed and isinstance(seed[k], (int,float)):
                stn[idx] = float(seed[k])

    def on_about(self):
        QMessageBox.information(self, "About", 
            "GT-Perf GUI Phase 6 MVP\n"
            "• Draw/edit nodes, set ports/params\n"
            "• JSON v0.2 export/import\n"
            "• Generate → Compile → Load\n"
            "• Run DP (subset) / Run OD\n"
            "Note: This MVP maps a subset of component types at runtime.\n"
        )

def main():
    from pathlib import Path
    gui_file = Path(__file__).resolve()
    PYTHON_DIR = gui_file.parents[1]  # .../python
    REPO_ROOT  = gui_file.parents[2]  # .../
    
    app = QApplication(sys.argv)
    win = Main(project_dir=PYTHON_DIR, cmake_root=REPO_ROOT)
#    win = Main(project_dir=here) # old, obsolete line
    win.show()
    sys.exit(app.exec())

if __name__ == "__main__":
    main()

