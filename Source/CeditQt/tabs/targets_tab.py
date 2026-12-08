from __future__ import annotations

import copy
import math
from dataclasses import replace

from PySide6.QtCore import QSignalBlocker, Qt
from PySide6.QtWidgets import (
    QCheckBox,
    QComboBox,
    QFormLayout,
    QFrame,
    QGridLayout,
    QGroupBox,
    QHBoxLayout,
    QHeaderView,
    QLabel,
    QLineEdit,
    QPushButton,
    QTableWidget,
    QTableWidgetItem,
    QVBoxLayout,
    QWidget,
)

from cfast_case import CfastCase, FireDefinition, MaterialProperty, Target
from table_widgets import HoverEditTableWidget, UnitLineEdit
from units import (
    CONVECTION_COEFFICIENT,
    LENGTH,
    format_number,
    format_value,
    parse_number,
    parse_value,
    unit_label,
)


def table_columns() -> list[str]:
    length = unit_label(LENGTH)
    return [
        "Num",
        "ID",
        "Compartment",
        f"X Position\n({length})",
        f"Y Position\n({length})",
        f"Z Position\n({length})",
        "X Normal",
        "Y Normal",
        "Z Normal",
        "Material",
        "Type",
    ]


class TargetsTab(QWidget):
    def __init__(self, parent=None):
        super().__init__(parent)

        self.targets: list[Target] = []
        self.current_index = -1
        self.updating = False
        self.editor_connections_ready = False
        self.compartment_ids: list[str] = []
        self.fires: list[FireDefinition] = []
        self.material_ids: list[str] = ["OFF"]
        self.materials_by_id: dict[str, MaterialProperty] = {}

        self.summary_table = HoverEditTableWidget(0, len(table_columns()))
        self.summary_table.setHorizontalHeaderLabels(table_columns())
        self.summary_table.horizontalHeader().setSectionResizeMode(
            QHeaderView.ResizeMode.Stretch
        )
        self.summary_table.verticalHeader().setVisible(False)
        self.summary_table.setSelectionBehavior(QTableWidget.SelectionBehavior.SelectRows)
        self.summary_table.setSelectionMode(QTableWidget.SelectionMode.SingleSelection)
        self.summary_table.itemSelectionChanged.connect(self.summary_selection_changed)
        self.summary_table.itemChanged.connect(self.summary_item_changed)

        add_button = QPushButton("Add")
        duplicate_button = QPushButton("Duplicate")
        move_up_button = QPushButton("Move Up")
        move_down_button = QPushButton("Move Down")
        remove_button = QPushButton("Remove")

        add_button.clicked.connect(self.add_target)
        duplicate_button.clicked.connect(self.duplicate_target)
        move_up_button.clicked.connect(self.move_target_up)
        move_down_button.clicked.connect(self.move_target_down)
        remove_button.clicked.connect(self.remove_target)

        button_row = QHBoxLayout()
        button_row.addStretch(1)
        button_row.addWidget(add_button)
        button_row.addWidget(duplicate_button)
        button_row.addWidget(move_up_button)
        button_row.addWidget(move_down_button)
        button_row.addStretch(1)
        button_row.addWidget(remove_button)
        button_row.addStretch(1)

        self.editor_group = QGroupBox("Target Geometry")
        self.editor_group.setLayout(self.build_editor_layout())

        layout = QVBoxLayout()
        layout.addWidget(self.summary_table, 2)
        layout.addLayout(button_row)
        layout.addWidget(self.editor_group, 3)
        self.setLayout(layout)

        self.refresh_summary_table()
        self.connect_editor_signals_once()

    def load_case(self, case: CfastCase):
        self.refresh_unit_labels()
        self.set_fires(case.fires)
        self.targets = copy.deepcopy(case.targets)
        self.current_index = 0 if self.targets else -1
        self.refresh_summary_table(select_row=0 if self.targets else None)
        if self.targets:
            self.load_target_into_editor(self.targets[0])

    def build_editor_layout(self):
        layout = QVBoxLayout()

        header = QGridLayout()
        self.id_edit = QLineEdit()
        self.compartment_combo = QComboBox()
        self.compartment_combo.setEditable(True)
        self.target_type_combo = QComboBox()
        self.target_type_combo.addItems(["Plate", "Cylinder"])

        header.addWidget(QLabel("ID:"), 0, 0, alignment=Qt.AlignmentFlag.AlignRight)
        header.addWidget(self.id_edit, 0, 1)
        header.addWidget(
            QLabel("Compartment:"),
            0,
            2,
            alignment=Qt.AlignmentFlag.AlignRight,
        )
        header.addWidget(self.compartment_combo, 0, 3)
        header.addWidget(
            QLabel("Target Type:"),
            0,
            4,
            alignment=Qt.AlignmentFlag.AlignRight,
        )
        header.addWidget(self.target_type_combo, 0, 5)
        header.setColumnStretch(1, 1)
        header.setColumnStretch(3, 2)
        header.setColumnStretch(5, 1)

        body = QHBoxLayout()
        body.addWidget(self.build_geometry_group(), 3)
        body.addWidget(self.build_construction_group(), 2)

        layout.addLayout(header)
        layout.addLayout(body)
        return layout

    def build_geometry_group(self):
        group = QGroupBox("Target Geometry")
        layout = QGridLayout()

        self.x_edit = UnitLineEdit()
        self.y_edit = UnitLineEdit()
        self.z_edit = UnitLineEdit()
        self.normal_mode_combo = QComboBox()
        self.normal_mode_combo.addItems(["Specify Normal", "Specify Direction"])
        self.surface_orientation_combo = QComboBox()
        self.surface_orientation_combo.addItems([
            "CEILING", "FLOOR", "LEFT WALL", "RIGHT WALL", "FRONT WALL", "BACK WALL",
        ])
        self.surface_orientation_combo.setEnabled(False)
        self.nx_edit = QLineEdit()
        self.ny_edit = QLineEdit()
        self.nz_edit = QLineEdit()

        self.nx_label = QLabel("Normal (X):")
        self.ny_label = QLabel("Normal (Y):")
        self.nz_label = QLabel("Normal (Z):")
        self.surface_orientation_label = QLabel("Surface Orientation:")
        layout.addWidget(QLabel("Target Position"), 0, 1)
        layout.addWidget(QLabel("Normal Vector Points to"), 0, 3)

        layout.addWidget(QLabel("Width (X):"), 1, 0, alignment=Qt.AlignmentFlag.AlignRight)
        layout.addWidget(self.x_edit, 1, 1)
        layout.addWidget(QLabel("Method:"), 1, 2, alignment=Qt.AlignmentFlag.AlignRight)
        layout.addWidget(self.normal_mode_combo, 1, 3)

        layout.addWidget(QLabel("Depth (Y):"), 2, 0, alignment=Qt.AlignmentFlag.AlignRight)
        layout.addWidget(self.y_edit, 2, 1)
        layout.addWidget(self.nx_label, 2, 2, alignment=Qt.AlignmentFlag.AlignRight)
        layout.addWidget(self.nx_edit, 2, 3)

        layout.addWidget(QLabel("Height (Z):"), 3, 0, alignment=Qt.AlignmentFlag.AlignRight)
        layout.addWidget(self.z_edit, 3, 1)
        layout.addWidget(self.ny_label, 3, 2, alignment=Qt.AlignmentFlag.AlignRight)
        layout.addWidget(self.ny_edit, 3, 3)

        layout.addWidget(self.nz_label, 4, 2, alignment=Qt.AlignmentFlag.AlignRight)
        layout.addWidget(self.nz_edit, 4, 3)
        layout.addWidget(self.surface_orientation_label, 5, 2, alignment=Qt.AlignmentFlag.AlignRight)
        layout.addWidget(self.surface_orientation_combo, 5, 3)

        group.setLayout(layout)
        return group

    def build_construction_group(self):
        group = QGroupBox("Target Construction")
        layout = QGridLayout()

        self.material_combos = [QComboBox() for _ in range(3)]
        self.thickness_edits = [UnitLineEdit() for _ in range(3)]
        for layer, (combo, edit) in enumerate(zip(self.material_combos, self.thickness_edits), 1):
            combo.setEditable(True)
            combo.addItems(self.material_ids)
            combo.setToolTip(f"Layer {layer}, ordered from the front face to the back face.")
            edit.setToolTip(f"Layer {layer} thickness; zero uses the thickness from Materials.")
        self.material_combo = self.material_combos[0]
        self.thickness_edit = self.thickness_edits[0]

        self.adiabatic_checkbox = QCheckBox("Adiabatic")
        self.convection_group = QGroupBox("Convection Coefficients")
        self.convection_front_edit = UnitLineEdit(format_value(CONVECTION_COEFFICIENT, 0.01, include_unit=False))
        self.convection_back_edit = UnitLineEdit(format_value(CONVECTION_COEFFICIENT, 0.01, include_unit=False))
        convection_layout = QFormLayout(self.convection_group)
        self.convection_front_label = QLabel(f"Front (1), {unit_label(CONVECTION_COEFFICIENT)}:")
        self.convection_back_label = QLabel(f"Back (2), {unit_label(CONVECTION_COEFFICIENT)}:")
        convection_layout.addRow(self.convection_front_label, self.convection_front_edit)
        convection_layout.addRow(self.convection_back_label, self.convection_back_edit)
        self.convection_group.setVisible(False)
        self.adiabatic_checkbox.toggled.connect(self.convection_group.setVisible)
        self.adiabatic_checkbox.setToolTip("Use the selected material’s emissivity for the adiabatic target.")

        self.temperature_depth_label = QLabel("Internal Temperature at")
        self.depth_units_combo = QComboBox()
        self.depth_units_combo.addItem("Fraction", "FRACTION")
        self.depth_units_combo.addItem("Depth", "METERS")
        self.temperature_depth_units = "FRACTION"
        self.temperature_depth_edit = UnitLineEdit()
        depth_label_layout = QHBoxLayout()
        depth_label_layout.addWidget(self.temperature_depth_label)
        depth_label_layout.addWidget(self.depth_units_combo)

        layout.addWidget(QLabel("Material"), 0, 0)
        layout.addWidget(QLabel("Layer Thickness"), 0, 1)
        for row, (combo, edit) in enumerate(zip(self.material_combos, self.thickness_edits), 1):
            layout.addWidget(combo, row, 0)
            layout.addWidget(edit, row, 1)
        layout.setColumnStretch(0, 1)
        layout.setColumnStretch(1, 1)
        layout.addLayout(depth_label_layout, 5, 0)
        layout.addWidget(self.temperature_depth_edit, 5, 1)

        layout.setVerticalSpacing(12)
        for row in (1, 2, 3):
            layout.setRowMinimumHeight(row, 28)
        layout.setRowMinimumHeight(6, 18)
        layout.setRowStretch(6, 1)
        layout.addWidget(self.adiabatic_checkbox, 7, 0, 1, 2)
        layout.addWidget(self.convection_group, 8, 0, 1, 2)
        group.setLayout(layout)
        return group

    def refresh_summary_table(self, select_row: int | None = None):
        self.updating = True
        self.summary_table.setRowCount(len(self.targets))

        for row, target in enumerate(self.targets):
            self.set_summary_row(row, target)

        self.updating = False

        if self.targets:
            if select_row is None:
                select_row = max(0, min(self.current_index, len(self.targets) - 1))
            self.summary_table.selectRow(select_row)
            if self.current_index != select_row:
                self.current_index = select_row
                self.load_target_into_editor(self.targets[select_row])
        else:
            self.current_index = -1
            self.load_target_into_editor(None)

    def set_summary_row(self, row: int, target: Target):
        values = self.summary_values(row, target)

        for col, value in enumerate(values):
            item = QTableWidgetItem(value)
            if col in (0, 9):
                item.setFlags(item.flags() & ~Qt.ItemFlag.ItemIsEditable)
            self.summary_table.setItem(row, col, item)

    def summary_values(self, row: int, target: Target) -> list[str]:
        return [
            str(row + 1),
            target.id,
            target.comp_id,
            format_value(LENGTH, target.x_position),
            format_value(LENGTH, target.y_position),
            format_value(LENGTH, target.z_position),
            format_number(target.x_normal),
            format_number(target.y_normal),
            format_number(target.z_normal),
            ", ".join(value for value in target.matl_id if value.upper() != "OFF") or "OFF",
            display_target_type(target.target_type),
        ]

    def update_summary_row(self, row: int):
        if not 0 <= row < len(self.targets):
            return

        self.updating = True
        self.set_summary_row(row, self.targets[row])
        self.updating = False

    def summary_selection_changed(self):
        if self.updating:
            return

        indexes = self.summary_table.selectionModel().selectedRows()

        if not indexes:
            return

        self.current_index = indexes[0].row()
        self.load_target_into_editor(self.targets[self.current_index])

    def summary_item_changed(self, item: QTableWidgetItem):
        if self.updating:
            return

        row = item.row()
        if not 0 <= row < len(self.targets):
            return

        try:
            self.targets[row] = self.target_from_summary(row)
        except ValueError:
            return

        self.update_summary_row(row)
        if row == self.current_index:
            self.load_target_into_editor(self.targets[row])

    def load_target_into_editor(self, target: Target | None):
        self.updating = True

        if target is None:
            self.editor_group.setTitle("Target Geometry")
            for widget in self.editor_widgets():
                widget.clear()
            self.normal_mode_combo.setCurrentText("Specify Normal")
            self.update_normal_controls()
            self.adiabatic_checkbox.setChecked(False)
            self.convection_front_edit.setText(format_value(CONVECTION_COEFFICIENT, 0.01, include_unit=False))
            self.convection_back_edit.setText(format_value(CONVECTION_COEFFICIENT, 0.01, include_unit=False))
            for combo, edit in zip(self.material_combos, self.thickness_edits):
                set_combo_text(combo, "OFF")
                edit.clear()
                edit.setEnabled(False)
            self.depth_units_combo.setCurrentIndex(0)
            self.temperature_depth_units = "FRACTION"
            self.updating = False
            return

        self.editor_group.setTitle(
            f"Target {self.current_index + 1} (of {len(self.targets)}) Geometry"
        )
        self.id_edit.setText(target.id)
        set_combo_text(self.compartment_combo, target.comp_id)
        set_combo_text(self.target_type_combo, display_target_type(target.target_type))
        self.x_edit.setText(format_value(LENGTH, target.x_position))
        self.y_edit.setText(format_value(LENGTH, target.y_position))
        self.z_edit.setText(format_value(LENGTH, target.z_position))
        self.nx_edit.setText(format_number(target.x_normal))
        self.ny_edit.setText(format_number(target.y_normal))
        self.nz_edit.setText(format_number(target.z_normal))
        self.update_surface_orientation_choices()
        specify_direction = target.surface_orientation != "USER SPECIFIED"
        self.normal_mode_combo.setCurrentText("Specify Direction" if specify_direction else "Specify Normal")
        self.surface_orientation_combo.setCurrentIndex(
            self.surface_orientation_combo.findText(target.surface_orientation) if specify_direction else 0
        )
        self.update_normal_controls()
        self.adiabatic_checkbox.setChecked(target.adiabatic)
        self.convection_front_edit.setText(
            format_value(CONVECTION_COEFFICIENT, target.convection_coefficient_front, include_unit=False)
        )
        self.convection_back_edit.setText(
            format_value(CONVECTION_COEFFICIENT, target.convection_coefficient_back, include_unit=False)
        )
        for layer, (combo, edit) in enumerate(zip(self.material_combos, self.thickness_edits)):
            set_combo_text(combo, target.matl_id[layer])
            active = target.matl_id[layer].upper() != "OFF"
            edit.setEnabled(active)
            edit.setText(format_value(LENGTH, self.effective_layer_thickness(target, layer)) if active else "")
        self.depth_units_combo.setCurrentIndex(0 if target.depth_units.upper() == "FRACTION" else 1)
        self.temperature_depth_units = self.depth_units_combo.currentData()
        self.temperature_depth_edit.setText(
            format_number(target.temperature_depth)
            if target.depth_units.upper() == "FRACTION"
            else format_value(LENGTH, target.temperature_depth)
        )

        self.updating = False

        self.connect_editor_signals_once()

    def connect_editor_signals_once(self):
        if self.editor_connections_ready:
            return

        self.compartment_combo.currentTextChanged.connect(self.update_surface_orientation_choices)
        self.normal_mode_combo.currentTextChanged.connect(self.update_normal_controls)
        for widget in self.editor_widgets():
            widget.textChanged.connect(self.editor_changed)

        for layer, edit in enumerate(self.thickness_edits):
            edit.editingFinished.connect(lambda layer=layer: self.commit_thickness(layer))
        self.depth_units_combo.currentIndexChanged.connect(self.depth_units_changed)
        for combo in self.editor_combos():
            combo.currentTextChanged.connect(self.editor_changed)

        self.adiabatic_checkbox.toggled.connect(self.editor_changed)
        for layer, combo in enumerate(self.material_combos):
            combo.currentTextChanged.connect(lambda _text, layer=layer: self.material_changed(layer))
        self.editor_connections_ready = True

    def convection_coefficients_from_editor(self) -> tuple[float, float]:
        try:
            values = (
                parse_value(CONVECTION_COEFFICIENT, self.convection_front_edit.text(), "Front convection coefficient"),
                parse_value(CONVECTION_COEFFICIENT, self.convection_back_edit.text(), "Back convection coefficient"),
            )
            if any(not math.isfinite(value) or value < 0.0 for value in values):
                raise ValueError
        except ValueError:
            raise ValueError("Convection coefficients must be finite, nonnegative numbers.") from None
        return values

    def editor_widgets(self):
        return [
            self.id_edit,
            self.x_edit,
            self.y_edit,
            self.z_edit,
            self.nx_edit,
            self.ny_edit,
            self.nz_edit,
            self.temperature_depth_edit,
            self.convection_front_edit,
            self.convection_back_edit,
        ]

    def editor_combos(self):
        return [
            self.compartment_combo,
            self.target_type_combo,
            self.normal_mode_combo,
            self.surface_orientation_combo,
        ]

    def update_normal_controls(self):
        specify_direction = self.normal_mode_combo.currentText() == "Specify Direction"
        self.surface_orientation_combo.setEnabled(specify_direction)
        self.surface_orientation_combo.setVisible(specify_direction)
        self.surface_orientation_label.setVisible(specify_direction)
        for widget in (self.nx_edit, self.ny_edit, self.nz_edit, self.nx_label, self.ny_label, self.nz_label):
            widget.setEnabled(not specify_direction)
            widget.setVisible(not specify_direction)

    def set_fires(self, fires: list[FireDefinition]):
        self.fires = list(fires)
        self.update_surface_orientation_choices()

    def update_surface_orientation_choices(self):
        combo = self.surface_orientation_combo
        choices = ["CEILING", "FLOOR", "LEFT WALL", "RIGHT WALL", "FRONT WALL", "BACK WALL"]
        choices.extend(fire.id for fire in self.fires if fire.comp_id == self.compartment_combo.currentText())
        if choices == [combo.itemText(i) for i in range(combo.count())]:
            return
        current = combo.currentText()
        blocker = QSignalBlocker(combo)
        combo.clear()
        combo.addItems(choices)
        combo.setCurrentIndex(combo.findText(current))
        del blocker

    def material_changed(self, layer: int = 0):
        if self.updating:
            return
        edit = self.thickness_edits[layer]
        material_id = self.material_combos[layer].currentText().strip() or "OFF"
        active = material_id.upper() != "OFF"
        edit.setEnabled(active)
        existing = self.targets[self.current_index] if self.current_index >= 0 else None
        thickness = existing.thickness[layer] if existing is not None else 0.0
        if not thickness or not active:
            thickness = self.material_properties(material_id)["thickness"] if active else 0.0
        edit.setText(format_value(LENGTH, thickness) if active else "")
        self.editor_changed()

    def editor_changed(self):
        if self.updating or self.current_index < 0:
            return

        try:
            target = self.target_from_editor()
        except ValueError:
            return

        self.targets[self.current_index] = target
        self.refresh_summary_table(select_row=self.current_index)

    def commit_thickness(self, layer: int = 0):
        """Commit an explicitly entered thickness, including a material-default value."""
        if self.updating or self.current_index < 0:
            return
        edit = self.thickness_edits[layer]
        if not edit.isEnabled():
            return
        try:
            thickness = parse_value(LENGTH, edit.text(), "Layer Thickness")
            if not math.isfinite(thickness) or thickness < 0.0:
                return
        except ValueError:
            return
        if not edit.isModified() and math.isclose(
            thickness, self.effective_layer_thickness(self.targets[self.current_index], layer), abs_tol=1e-12
        ):
            return
        values = list(self.targets[self.current_index].thickness)
        values[layer] = thickness
        self.targets[self.current_index] = replace(self.targets[self.current_index], thickness=tuple(values))
        edit.setText(format_value(LENGTH, self.effective_layer_thickness(self.targets[self.current_index], layer)))
        self.editor_changed()

    def layers_from_editor(self):
        materials = tuple(combo.currentText().strip() or "OFF" for combo in self.material_combos)
        existing = self.targets[self.current_index] if self.current_index >= 0 else None
        thicknesses = []
        for layer, (material_id, edit) in enumerate(zip(materials, self.thickness_edits)):
            if material_id.upper() == "OFF":
                thicknesses.append(0.0)
                continue
            displayed = parse_value(LENGTH, edit.text(), "Layer Thickness")
            if not math.isfinite(displayed) or displayed < 0.0:
                raise ValueError("Layer thickness must be finite and non-negative.")
            default = self.material_properties(material_id)["thickness"]
            inherited = not edit.isModified() and (existing is None or existing.thickness[layer] == 0.0)
            thicknesses.append(0.0 if inherited and math.isclose(displayed, default, abs_tol=1e-12) else displayed)
        return materials, tuple(thicknesses)

    def displayed_total_thickness(self):
        materials, thicknesses = self.layers_from_editor()
        return sum(thickness or self.material_properties(material_id)["thickness"]
                   for material_id, thickness in zip(materials, thicknesses) if material_id.upper() != "OFF")

    def target_from_editor(self) -> Target:
        convection_coefficients = self.convection_coefficients_from_editor()
        matl_id, thickness = self.layers_from_editor()
        existing = self.targets[self.current_index] if 0 <= self.current_index < len(self.targets) else None
        specify_direction = self.normal_mode_combo.currentText() == "Specify Direction"
        if specify_direction and not self.surface_orientation_combo.currentText():
            raise ValueError("Target: select a surface orientation or a fire in its compartment.")

        return Target(
            id=self.id_edit.text().strip() or f"Targ {self.current_index + 1}",
            comp_id=(
                self.compartment_combo.currentText().strip()
                or self.default_compartment()
            ),
            x_position=parse_value(LENGTH, self.x_edit.text(), "X Position"),
            y_position=parse_value(LENGTH, self.y_edit.text(), "Y Position"),
            z_position=parse_value(LENGTH, self.z_edit.text(), "Z Position"),
            x_normal=existing.x_normal if specify_direction and existing else parse_number(self.nx_edit.text(), "X Normal"),
            y_normal=existing.y_normal if specify_direction and existing else parse_number(self.ny_edit.text(), "Y Normal"),
            z_normal=existing.z_normal if specify_direction and existing else parse_number(self.nz_edit.text(), "Z Normal"),
            matl_id=matl_id,
            target_type=self.target_type_combo.currentText().strip().upper(),
            thickness=thickness,
            temperature_depth=self.temperature_depth_from_editor(),
            depth_units=self.depth_units_combo.currentData(),
            surface_orientation=(
                self.surface_orientation_combo.currentText() if specify_direction else "USER SPECIFIED"
            ),
            surface_temperature=existing.surface_temperature if existing is not None else None,
            adiabatic=self.adiabatic_checkbox.isChecked(),
            convection_coefficient_front=convection_coefficients[0],
            convection_coefficient_back=convection_coefficients[1],
            fyi=existing.fyi if existing is not None else "",
        )

    def target_from_summary(self, row: int) -> Target:
        existing = self.targets[row]
        matl_id = existing.matl_id
        thickness = existing.thickness

        return replace(
            existing,
            id=self.summary_text(row, 1) or existing.id,
            comp_id=self.summary_text(row, 2) or self.default_compartment(),
            x_position=parse_value(
                LENGTH,
                self.summary_text(row, 3),
                "X Position",
                existing.x_position,
            ),
            y_position=parse_value(
                LENGTH,
                self.summary_text(row, 4),
                "Y Position",
                existing.y_position,
            ),
            z_position=parse_value(
                LENGTH,
                self.summary_text(row, 5),
                "Z Position",
                existing.z_position,
            ),
            x_normal=parse_number(
                self.summary_text(row, 6),
                "X Normal",
                existing.x_normal,
            ),
            y_normal=parse_number(
                self.summary_text(row, 7),
                "Y Normal",
                existing.y_normal,
            ),
            z_normal=parse_number(
                self.summary_text(row, 8),
                "Z Normal",
                existing.z_normal,
            ),
            matl_id=matl_id,
            target_type=(self.summary_text(row, 10) or existing.target_type).upper(),
            thickness=thickness,
        )

    def summary_text(self, row: int, col: int) -> str:
        item = self.summary_table.item(row, col)
        return "" if item is None else item.text().strip()

    def preview_material(self):
        for combo, edit in zip(self.material_combos, self.thickness_edits):
            material_id = combo.currentText().strip()
            active = material_id.upper() in self.materials_by_id
            edit.setEnabled(active)
            edit.setText(format_value(LENGTH, self.material_properties(material_id)["thickness"]) if active else "")

    def effective_layer_thickness(self, target: Target, layer: int) -> float:
        if target.matl_id[layer].upper() == "OFF":
            return 0.0
        return target.thickness[layer] or self.material_properties(target.matl_id[layer])["thickness"]

    def effective_thickness(self, target: Target) -> float:
        return sum(self.effective_layer_thickness(target, layer) for layer in range(3))

    def depth_units_changed(self):
        if self.updating or self.current_index < 0:
            return
        old_fraction = self.temperature_depth_units == "FRACTION"
        new_fraction = self.depth_units_combo.currentData() == "FRACTION"
        self.temperature_depth_units = self.depth_units_combo.currentData()
        if old_fraction != new_fraction:
            try:
                text = self.temperature_depth_edit.text().strip()
                value = (float(text.replace("D", "E").replace("d", "e")) if old_fraction
                         else parse_value(LENGTH, text, "Internal Temperature Depth"))
                thickness = self.displayed_total_thickness()
                if new_fraction:
                    value = value / thickness if thickness > 0.0 else value
                    if math.isclose(value, 1.0, rel_tol=1.0e-10, abs_tol=1.0e-12):
                        value = 1.0
                else:
                    value *= thickness
                blocker = QSignalBlocker(self.temperature_depth_edit)
                self.temperature_depth_edit.setText(
                    format_number(value) if new_fraction else format_value(LENGTH, value)
                )
                del blocker
            except ValueError:
                pass
        self.editor_changed()

    def temperature_depth_from_editor(self) -> float:
        text = self.temperature_depth_edit.text().strip()
        if self.depth_units_combo.currentData() == "FRACTION":
            try:
                value = float(text.replace("D", "E").replace("d", "e"))
            except ValueError:
                raise ValueError("Internal temperature fraction must be a unitless number from 0 to 1.") from None
            if not 0.0 <= value <= 1.0:
                raise ValueError("Internal temperature fraction must be 0 to 1.")
        else:
            value = parse_value(LENGTH, text, "Internal Temperature Depth")
            thickness = self.displayed_total_thickness()
            if not math.isfinite(value) or value < 0.0:
                raise ValueError("Internal temperature depth must be a finite, nonnegative number.")
            if not math.isfinite(thickness) or thickness < 0.0 or (
                value > thickness and not math.isclose(value, thickness, rel_tol=1.0e-10, abs_tol=1.0e-12)
            ):
                raise ValueError("Internal temperature depth exceeds target thickness.")
        return value

    def add_target(self):
        convection_coefficients = self.convection_coefficients_from_editor()
        next_number = len(self.targets) + 1
        base = self.targets[-1] if self.targets else None

        if base is None:
            target = Target(
                id=f"Targ {next_number}",
                comp_id=self.default_compartment(),
                x_position=0.0,
                y_position=0.0,
                z_position=0.0,
                matl_id=tuple(combo.currentText().strip() or "OFF" for combo in self.material_combos),
                adiabatic=self.adiabatic_checkbox.isChecked(),
                convection_coefficient_front=convection_coefficients[0],
                convection_coefficient_back=convection_coefficients[1],
            )
        else:
            target = replace(base, id=f"Targ {next_number}")

        self.targets.append(target)
        self.refresh_summary_table(select_row=len(self.targets) - 1)

    def duplicate_target(self):
        if self.current_index < 0:
            return

        target = replace(
            self.targets[self.current_index],
            id=unique_id(
                self.targets[self.current_index].id,
                {target.id for target in self.targets},
            ),
        )
        insert_at = self.current_index + 1
        self.targets.insert(insert_at, target)
        self.refresh_summary_table(select_row=insert_at)

    def move_target_up(self):
        if self.current_index <= 0:
            return

        row = self.current_index
        self.targets[row - 1], self.targets[row] = self.targets[row], self.targets[row - 1]
        self.refresh_summary_table(select_row=row - 1)

    def move_target_down(self):
        if self.current_index < 0 or self.current_index >= len(self.targets) - 1:
            return

        row = self.current_index
        self.targets[row + 1], self.targets[row] = self.targets[row], self.targets[row + 1]
        self.refresh_summary_table(select_row=row + 1)

    def remove_target(self):
        if self.current_index < 0:
            return

        del self.targets[self.current_index]
        if not self.targets:
            self.current_index = -1
            self.refresh_summary_table()
            return

        self.refresh_summary_table(select_row=min(self.current_index, len(self.targets) - 1))

    def add_to_case(self, case: CfastCase):
        if self.adiabatic_checkbox.isChecked():
            self.convection_coefficients_from_editor()
        if not self.targets and self.adiabatic_checkbox.isChecked():
            if self.material_combo.currentText().strip() not in {m.id for m in case.materials}:
                raise ValueError("Adiabatic target: select a material defined in Thermal Properties for its emissivity.")
        if self.current_index >= 0:
            self.layers_from_editor()
            self.temperature_depth_from_editor()
            if self.normal_mode_combo.currentText() == "Specify Direction" and not self.surface_orientation_combo.currentText():
                raise ValueError("Target: select a surface orientation or a fire in its compartment.")
            try:
                self.targets[self.current_index] = self.target_from_editor()
            except ValueError:
                pass

        ids_seen: set[str] = set()

        for row, target in enumerate(self.targets):
            if not target.id:
                raise ValueError(f"Targets row {row + 1}: ID is required.")

            if target.id in ids_seen:
                raise ValueError(f"Targets row {row + 1}: duplicate ID {target.id!r}.")

            ids_seen.add(target.id)

            if not target.comp_id:
                raise ValueError(f"Targets row {row + 1}: compartment is required.")

            if target.target_type.upper() not in {"PLATE", "CYLINDER"}:
                raise ValueError(
                    f"Targets row {row + 1}: target type must be Plate or Cylinder."
                )

        case.targets = list(self.targets)

    def refresh_unit_labels(self):
        self.summary_table.setHorizontalHeaderLabels(table_columns())
        self.convection_front_label.setText(f"Front (1), {unit_label(CONVECTION_COEFFICIENT)}:")
        self.convection_back_label.setText(f"Back (2), {unit_label(CONVECTION_COEFFICIENT)}:")

    def set_compartment_ids(self, compartment_ids: list[str]):
        self.compartment_ids = [comp_id for comp_id in compartment_ids if comp_id]
        current = self.compartment_combo.currentText()
        self.compartment_combo.blockSignals(True)
        self.compartment_combo.clear()
        self.compartment_combo.addItems(self.compartment_ids)
        if current:
            set_combo_text(self.compartment_combo, current)
        self.compartment_combo.blockSignals(False)

    def default_compartment(self) -> str:
        return self.compartment_ids[0] if self.compartment_ids else ""

    def set_material_ids(self, material_ids: list[str]):
        choices = ["OFF"]
        for material_id in material_ids:
            if material_id and material_id not in choices:
                choices.append(material_id)
        self.material_ids = choices
        for combo in self.material_combos:
            current = combo.currentText()
            blocker = QSignalBlocker(combo)
            combo.clear()
            combo.addItems(self.material_ids)
            if current:
                set_combo_text(combo, current)
            del blocker

    def set_material_properties(self, materials: list[MaterialProperty]):
        self.materials_by_id = {
            material.id.strip().upper(): material
            for material in materials
            if material.id.strip()
        }
        if 0 <= self.current_index < len(self.targets):
            self.load_target_into_editor(self.targets[self.current_index])
        else:
            self.preview_material()

    def material_properties(self, matl_id: str) -> dict:
        material = self.materials_by_id.get(matl_id.strip().upper())
        if material is not None:
            return {
                "conductivity": material.conductivity,
                "specific_heat": material.specific_heat,
                "density": material.density,
                "thickness": material.thickness,
            }
        return {"thickness": 0.0}


def set_combo_text(combo: QComboBox, text: str):
    index = combo.findText(text)
    if index >= 0:
        combo.setCurrentIndex(index)
    else:
        combo.setEditText(text)


def display_target_type(value: str) -> str:
    value = value.strip().upper()
    if value == "CYLINDER":
        return "Cylinder"
    return "Plate"


def unique_id(base: str, existing: set[str]) -> str:
    root = base.strip() or "Targ"
    index = 2

    while True:
        candidate = f"{root}_{index}"
        if candidate not in existing:
            return candidate
        index += 1
