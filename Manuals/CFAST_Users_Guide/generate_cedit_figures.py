#!/usr/bin/env python3
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
import tempfile
from dataclasses import dataclass
from io import BytesIO
from pathlib import Path
from typing import Optional, Tuple


os.environ.setdefault("MPLBACKEND", "Agg")
os.environ.setdefault("QT_API", "PySide6")
os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

if sys.platform == "win32":
    windows_fonts = Path(os.environ.get("WINDIR", r"C:\Windows")) / "Fonts"
    os.environ.setdefault("QT_QPA_FONTDIR", str(windows_fonts))
    # Keep offscreen captures independent of the desktop's display scaling.
    os.environ.setdefault("QT_FONT_DPI", "96")
    os.environ.setdefault("QT_SCALE_FACTOR", "1")
    os.environ.setdefault("QT_SCREEN_SCALE_FACTORS", "1")


@dataclass(frozen=True)
class TabFigure:
    tab_name: str
    filename: str


TAB_FIGURES = (
    TabFigure("Simulation", "Environment_Tab.pdf"),
    TabFigure("Thermal Properties", "Thermal_Properties_Tab.pdf"),
    TabFigure("Compartments", "Compartment_Geometry_Tab.pdf"),
    TabFigure("Wall Vents", "Natural_Flow_Tab.pdf"),
    TabFigure("Ceiling/Floor Vents", "Vertical_Flow_Tab.pdf"),
    TabFigure("Mechanical Ventilation", "Mechanical_Vent_Tab.pdf"),
    TabFigure("Fires", "Fire_Tab.pdf"),
    TabFigure("Targets", "Target_Tab.pdf"),
    TabFigure("Detection / Suppression", "Detector_Tab.pdf"),
    TabFigure("Output", "Visualizations_Tab.pdf"),
)

_QT_MESSAGE_HANDLER = None


def configure_windows_font(app, font_dir: Path) -> None:
    from PySide6.QtGui import QFont, QFontDatabase

    # Register an outline font explicitly; offscreen's default font may be bitmap.
    for regular, bold in (("segoeui.ttf", "segoeuib.ttf"), ("arial.ttf", "arialbd.ttf")):
        font_id = QFontDatabase.addApplicationFont(str(font_dir / regular))
        families = QFontDatabase.applicationFontFamilies(font_id)
        if not families:
            continue
        if (font_dir / bold).is_file():
            QFontDatabase.addApplicationFont(str(font_dir / bold))
        font = QFont(families[0], 9)
        font.setStyleStrategy(QFont.StyleStrategy.PreferAntialias | QFont.StyleStrategy.PreferOutline)
        app.setFont(font)
        return
    raise RuntimeError(f"Could not load Segoe UI or Arial TrueType fonts from {font_dir}")


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description=(
            "Generate CFAST Users Guide vector PDF figures from the current CEdit Qt UI."
        )
    )
    parser.add_argument(
        "--repo-root",
        type=Path,
        default=None,
        help="CFAST repository root. Defaults to the first parent containing Source/CeditQt.",
    )
    parser.add_argument(
        "--input",
        type=Path,
        default=None,
        help=(
            "Input file to load before rendering figures. Defaults to "
            "Verification/Bundle_Examples/Users_Guide_Example.in."
        ),
    )
    parser.add_argument(
        "--cfast-exe",
        type=Path,
        default=None,
        help=(
            "CFAST executable used to generate the standard output dialog when "
            "the .status and .log files are not already present. Relative paths "
            "are interpreted from the CFAST repository root."
        ),
    )
    parser.add_argument(
        "--status",
        type=Path,
        default=None,
        help=(
            "CFAST status file to use for the standard output dialog. Defaults to "
            "the selected input file with a .status suffix."
        ),
    )
    parser.add_argument(
        "--log",
        type=Path,
        default=None,
        help=(
            "CFAST log file to use for the standard output dialog. Defaults to "
            "the selected input file with a .log suffix."
        ),
    )
    parser.add_argument(
        "--output-dir",
        type=Path,
        default=None,
        help=(
            "Directory for generated PDF figures. Defaults to "
            "Manuals/CFAST_Users_Guide/SCRIPT_FIGURES."
        ),
    )
    parser.add_argument(
        "--width",
        type=int,
        default=1400,
        help="CEdit Qt window width in pixels. Defaults to 1400.",
    )
    parser.add_argument(
        "--height",
        type=int,
        default=900,
        help="CEdit Qt window height in pixels. Defaults to 900.",
    )
    return parser.parse_args()


def find_repo_root(start: Path) -> Path:
    for parent in [start.resolve(), *start.resolve().parents]:
        if (parent / "Source" / "CeditQt").is_dir():
            return parent
    raise RuntimeError("Could not find a CFAST repo root containing Source/CeditQt.")


def patch_message_boxes(QMessageBox) -> None:
    def quiet_message_box(*_args, **_kwargs):
        return QMessageBox.StandardButton.Ok

    QMessageBox.critical = quiet_message_box
    QMessageBox.information = quiet_message_box


def install_qt_message_filter(qInstallMessageHandler) -> None:
    suppressed_messages = {
        "This plugin does not support propagateSizeHints()",
    }

    previous_handler = None

    def filtered_message_handler(mode, context, message):
        if message in suppressed_messages or (
            message.startswith("Populating font family aliases took ")
            and 'missing font family "Sans Serif"' in message
        ):
            return
        if previous_handler is not None:
            previous_handler(mode, context, message)
        else:
            print(message, file=sys.stderr)

    global _QT_MESSAGE_HANDLER
    _QT_MESSAGE_HANDLER = filtered_message_handler
    previous_handler = qInstallMessageHandler(filtered_message_handler)


def is_executable(path: Path) -> bool:
    return path.is_file() and os.access(str(path), os.X_OK)


def candidate_cfast_executables(repo_root: Path) -> list[Path]:
    # Cfastbot generates these figures during verification plotting on Linux.
    # Keep the GNU Linux build first for that workflow. For manual runs on macOS,
    # Windows, or another build tree, pass --cfast-exe with the desired executable.
    candidates = [
        repo_root / "Build" / "CFAST" / "gnu_linux" / "cfast8_linux",
        repo_root / "Build" / "CFAST" / "intel_linux" / "cfast8_linux",
        repo_root / "Build" / "CFAST" / "gnu_linux_db" / "cfast8_linux_db",
        repo_root / "Build" / "CFAST" / "intel_linux_db" / "cfast8_linux_db",
        repo_root / "Build" / "CFAST" / "gnu_macos" / "cfast8_macos",
        repo_root / "Build" / "CFAST" / "gnu_macos_db" / "cfast8_macos_db",
        repo_root / "Build" / "CFAST" / "intel_macos" / "cfast8_macos",
        repo_root / "Build" / "CFAST" / "intel_macos_db" / "cfast8_macos_db",
        repo_root / "Build" / "CFAST" / "gnu_win" / "cfast8_win.exe",
        repo_root / "Build" / "CFAST" / "intel_win" / "cfast8_win.exe",
        repo_root / "Build" / "CFAST" / "gnu_win_db" / "cfast8_win_db.exe",
        repo_root / "Build" / "CFAST" / "intel_win_db" / "cfast8_win_db.exe",
    ]
    path_exe = shutil.which("cfast")
    if path_exe:
        candidates.append(Path(path_exe))
    return candidates


def find_cfast_executable(repo_root: Path, requested: Optional[Path]) -> Path:
    if requested is not None:
        requested_path = requested.expanduser()
        if requested_path.is_absolute():
            path = requested_path.resolve()
        else:
            path = (repo_root / requested_path).resolve()
        if not is_executable(path):
            raise FileNotFoundError(path)
        return path

    for candidate in candidate_cfast_executables(repo_root):
        if is_executable(candidate):
            return candidate

    raise FileNotFoundError(
        "Could not find a CFAST executable. Use --cfast-exe to generate "
        "Standard_Output.pdf when the .status and .log files are absent."
    )


def run_cfast_for_output_files(
    repo_root: Path,
    cfast_exe: Optional[Path],
    input_path: Path,
) -> Tuple[Path, Path]:
    executable = find_cfast_executable(repo_root, cfast_exe)
    run_dir = Path(tempfile.mkdtemp(prefix="cedit-qt-guide-run-"))
    run_input = run_dir / input_path.name
    shutil.copy2(input_path, run_input)

    subprocess.run(
        [str(executable), run_input.name],
        cwd=str(run_dir),
        check=True,
        capture_output=True,
        text=True,
        timeout=120,
    )

    status_path = run_input.with_suffix(".status")
    log_path = run_input.with_suffix(".log")
    if not status_path.is_file():
        raise FileNotFoundError(status_path)
    if not log_path.is_file():
        raise FileNotFoundError(log_path)
    return status_path, log_path


def output_source_files(
    repo_root: Path,
    cfast_exe: Optional[Path],
    input_path: Path,
    status_path: Path,
    log_path: Path,
) -> Tuple[Path, Path]:
    if status_path.is_file() and log_path.is_file():
        return status_path, log_path
    return run_cfast_for_output_files(repo_root, cfast_exe, input_path)


def process_events(app, count: int = 4) -> None:
    for _index in range(count):
        app.processEvents()


def tab_index(window, tab_name: str) -> int:
    for index in range(window.tabs.count()):
        if window.tabs.tabText(index) == tab_name:
            return index
    raise RuntimeError(f"Could not find CEdit Qt tab named {tab_name!r}.")


def save_widget_figure(app, widget, output_path: Path) -> Path:
    from matplotlib.backends.backend_qtagg import FigureCanvasQTAgg
    from pypdf import PdfReader, PdfWriter, Transformation
    from PySide6.QtCore import QMarginsF, QPoint, QRect, QSizeF, Qt
    from PySide6.QtGui import QPainter, QPageSize, QPdfWriter, QPicture, QRegion
    from PySide6.QtWidgets import QWidget

    process_events(app)
    plots = []
    clips = []

    def render_child(child, parent_clip):
        if not child.isVisible():
            return
        position = child.mapTo(widget, QPoint(0, 0))
        clip = parent_clip.intersected(QRect(position, child.size()))
        if clip.isEmpty():
            return
        if isinstance(child, FigureCanvasQTAgg):
            plot_pdf = BytesIO()
            child.figure.savefig(plot_pdf, format="pdf")
            plots.append((plot_pdf, position.x(), position.y(), child.width(), child.height()))
            return
        if clips and not device.newPage():
            raise RuntimeError(f"Could not render figure: {output_path}")
        clips.append(clip)
        # QPicture records vector commands without macOS's QPainter raster fallback.
        picture = QPicture()
        child.render(picture, QPoint(0, 0), QRegion(child.rect()), QWidget.RenderFlag.DrawWindowBackground)
        painter.drawPicture(position, picture)
        for descendant in child.findChildren(QWidget, options=Qt.FindChildOption.FindDirectChildrenOnly):
            render_child(descendant, clip)

    with tempfile.TemporaryDirectory(prefix="cedit-vector-", dir=output_path.parent) as directory:
        interface_pdf = Path(directory) / "interface.pdf"
        device = QPdfWriter(str(interface_pdf))
        device.setResolution(96)
        if hasattr(device, "setColorModel"):
            device.setColorModel(QPdfWriter.ColorModel.RGB)
        device.setPageSize(QPageSize(
            QSizeF(widget.width() * 25.4 / 96, widget.height() * 25.4 / 96),
            QPageSize.Unit.Millimeter,
        ))
        device.setPageMargins(QMarginsF(0, 0, 0, 0))
        painter = QPainter(device)
        if not painter.isActive():
            raise RuntimeError(f"Could not render figure: {output_path}")
        try:
            render_child(widget, widget.rect())
        finally:
            painter.end()
        del device

        layers = PdfReader(interface_pdf)
        writer = PdfWriter()
        # pypdf 7 requires the destination page to belong to a writer before merging.
        page = writer.add_page(layers.pages[0])
        x_scale = float(page.mediabox.width) / widget.width()
        y_scale = float(page.mediabox.height) / widget.height()
        # PDF clipping keeps widget paint outside its visible bounds out of the figure.
        for layer, clip in zip(layers.pages[1:], clips[1:]):
            layer.cropbox.lower_left = (clip.x() * x_scale, (widget.height() - clip.y() - clip.height()) * y_scale)
            layer.cropbox.upper_right = ((clip.x() + clip.width()) * x_scale, (widget.height() - clip.y()) * y_scale)
            page.merge_page(layer)
        for plot_pdf, x, y, width, height in plots:
            plot = PdfReader(plot_pdf).pages[0]
            transform = Transformation().scale(
                width * x_scale / float(plot.mediabox.width),
                height * y_scale / float(plot.mediabox.height),
            ).translate(x * x_scale, (widget.height() - y - height) * y_scale)
            page.merge_transformed_page(plot, transform)
        page.compress_content_streams()
        writer.compress_identical_objects()
        result = Path(directory) / "figure.pdf"
        writer.write(result)
        os.replace(result, output_path)
    return output_path


def save_tab_figure(app, window, figure: TabFigure, output_dir: Path) -> Path:
    window.tabs.setCurrentIndex(tab_index(window, figure.tab_name))
    process_events(app)
    return save_widget_figure(app, window, output_dir / figure.filename)


def display_path(path: Path, repo_root: Path) -> str:
    try:
        return str(path.relative_to(repo_root))
    except ValueError:
        return str(path)


def save_standard_output_figure(
    app,
    window,
    RunMonitorDialog,
    input_path: Path,
    status_path: Path,
    log_path: Path,
    output_dir: Path,
) -> Path:
    if not status_path.is_file():
        raise FileNotFoundError(status_path)
    if not log_path.is_file():
        raise FileNotFoundError(log_path)

    case = window.build_cfast_case(require_compartments=False)
    dialog = RunMonitorDialog(window, input_path.name, case.simulation_time)
    dialog.update_status(status_path.read_text(encoding="utf-8", errors="replace"))
    dialog.set_finished(True, log_path.read_text(encoding="utf-8", errors="replace"))
    dialog.show()
    process_events(app)

    try:
        return save_widget_figure(app, dialog, output_dir / "Standard_Output.pdf")
    finally:
        dialog.close()
        process_events(app)


def main() -> int:
    args = parse_args()
    repo_root = find_repo_root(args.repo_root or Path(__file__))
    input_path = args.input or (
        repo_root / "Verification" / "Bundle_Examples" / "Users_Guide_Example.in"
    )
    output_dir = args.output_dir or (
        repo_root / "Manuals" / "CFAST_Users_Guide" / "SCRIPT_FIGURES"
    )

    input_path = input_path.resolve()
    status_path = (args.status or input_path.with_suffix(".status")).resolve()
    log_path = (args.log or input_path.with_suffix(".log")).resolve()
    output_dir = output_dir.resolve()

    if not input_path.is_file():
        raise FileNotFoundError(input_path)

    output_dir.mkdir(parents=True, exist_ok=True)

    qt_settings_dir = Path(tempfile.mkdtemp(prefix="cedit-qt-guide-settings-"))
    mpl_config_dir = Path(tempfile.gettempdir()) / "cedit-qt-guide-matplotlib"
    mpl_config_dir.mkdir(parents=True, exist_ok=True)
    os.environ.setdefault("MPLCONFIGDIR", str(mpl_config_dir))

    sys.path.insert(0, str((repo_root / "Source" / "CeditQt").resolve()))

    from PySide6.QtCore import QSettings, qInstallMessageHandler
    from PySide6.QtWidgets import QApplication, QMessageBox

    install_qt_message_filter(qInstallMessageHandler)

    QSettings.setDefaultFormat(QSettings.Format.IniFormat)
    QSettings.setPath(
        QSettings.Format.IniFormat,
        QSettings.Scope.UserScope,
        str(qt_settings_dir),
    )

    from main_window import CeditMainWindow, RunMonitorDialog

    patch_message_boxes(QMessageBox)

    app = QApplication.instance() or QApplication([])
    if sys.platform == "win32":
        configure_windows_font(app, windows_fonts)
    window = CeditMainWindow()
    window.resize(args.width, args.height)
    window.load_cfast_input(input_path)
    window.simulation_tab.set_message("")
    window.statusBar().showMessage("No Errors")
    window.show()
    process_events(app)

    try:
        for figure in TAB_FIGURES:
            path = save_tab_figure(app, window, figure, output_dir)
            print(display_path(path, repo_root))

        status_path, log_path = output_source_files(
            repo_root,
            args.cfast_exe,
            input_path,
            status_path,
            log_path,
        )

        path = save_standard_output_figure(
            app,
            window,
            RunMonitorDialog,
            input_path,
            status_path,
            log_path,
            output_dir,
        )
        print(display_path(path, repo_root))
    finally:
        window.close()
        process_events(app)

    return 0


if __name__ == "__main__":
    main()
