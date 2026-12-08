from __future__ import annotations

from pathlib import Path
import math

from cfast_case import CfastCase
from cfast_reader import namelist_field_texts, residual_debug_value


def cfast_string(value: str) -> str:
    escaped = value.replace("'", "''")
    return f"'{escaped}'"


def cfast_logical(value: bool) -> str:
    return ".TRUE." if value else ".FALSE."


def cfast_number(value: float | int) -> str:
    if isinstance(value, int):
        return str(value)

    value = float(value)

    if abs(value - round(value)) < 1.0e-12:
        return str(int(round(value)))

    return f"{value:.6g}"


def cfast_vector(values) -> str:
    return ", ".join(cfast_number(value) for value in values)


def cfast_string_vector(values) -> str:
    return ", ".join(cfast_string(value) for value in values)


def spreadsheet_output_code(case: CfastCase) -> str:
    codes = []
    if getattr(case, "spreadsheet_output_compartments", True):
        codes.append("C")
    if getattr(case, "spreadsheet_output_devices", True):
        codes.append("D")
    if getattr(case, "spreadsheet_output_masses", True):
        codes.append("M")
    if getattr(case, "spreadsheet_output_vents", True):
        codes.append("V")
    if getattr(case, "spreadsheet_output_walls", True):
        codes.append("W")

    return "".join(codes) if codes else "NONE"


def add_wrapped_namelist(lines: list[str], name: str, fields: list[str]) -> None:
    max_len = 120
    indent = "      "
    current = f"&{name} "

    for index, field in enumerate(fields):
        suffix = "," if index < len(fields) - 1 else " /"
        entry = f"{field}{suffix}"

        if len(current) + len(entry) + 1 > max_len:
            lines.append(current.rstrip())
            current = indent + entry + " "
        else:
            current = current + entry + " "

    lines.append(current.rstrip())


def scheduled_values(vent) -> tuple[list[float], list[float]]:
    t_values = list(vent.t_values)
    f_values = list(vent.f_values)

    if len(t_values) != len(f_values):
        raise ValueError(f"Vent {vent.id!r}: T and F schedules must match.")

    return t_values, f_values


def validate_fire_property(prop) -> None:
    if prop.heat_of_combustion <= 0.0:
        raise ValueError(
            f"Fire properties {prop.id!r}: heat of combustion must be positive."
        )

    if not 0.0 <= prop.radiative_fraction <= 1.0:
        raise ValueError(
            f"Fire properties {prop.id!r}: radiative fraction must be 0 to 1."
        )

    if not prop.ramp:
        raise ValueError(f"Fire properties {prop.id!r}: HRR table is empty.")

    for point in prop.ramp:
        if point.time < 0.0:
            raise ValueError(f"Fire properties {prop.id!r}: time must be non-negative.")
        if point.hrr < 0.0:
            raise ValueError(f"Fire properties {prop.id!r}: HRR must be non-negative.")
        if point.area < 0.0:
            raise ValueError(f"Fire properties {prop.id!r}: area must be non-negative.")
        if point.hrr > 0.0 and point.area == 0.0:
            raise ValueError(
                f"Fire properties {prop.id!r}: area must be positive when HRR is positive."
            )
        if point.height < 0.0:
            raise ValueError(f"Fire properties {prop.id!r}: height must be non-negative.")


def validate_case(case: CfastCase) -> None:
    if not case.compartments:
        raise ValueError("At least one compartment is required.")

    compartment_ids = {compartment.id for compartment in case.compartments}
    compartments = {compartment.id: compartment for compartment in case.compartments}
    material_ids = {material.id for material in case.materials}

    def require_unique_ids(object_type: str, objects) -> None:
        ids = [object_.id for object_ in objects]
        duplicates = sorted({object_id for object_id in ids if ids.count(object_id) > 1})
        if duplicates:
            raise ValueError(
                f"Duplicate {object_type} ID: {duplicates[0]!r}. IDs must be unique."
            )

    def get_compartment(vent_type: str, vent_id: str, location: str, comp_id: str):
        if comp_id not in compartments:
            raise ValueError(
                f"{vent_type} {vent_id!r}: {location} compartment "
                f"{comp_id!r} does not exist."
            )
        return compartments[comp_id]

    def validate_vent_schedule(vent_type: str, vent) -> None:
        t_values, f_values = scheduled_values(vent)
        for index, (time_value, fraction_value) in enumerate(zip(t_values, f_values)):
            if time_value < 0.0:
                raise ValueError(
                    f"{vent_type} {vent.id!r}: opening times must be non-negative."
                )
            if index and time_value < t_values[index - 1]:
                raise ValueError(
                    f"{vent_type} {vent.id!r}: opening times must increase."
                )
            if not 0.0 <= fraction_value <= 1.0:
                raise ValueError(
                    f"{vent_type} {vent.id!r}: opening fractions must be 0 to 1."
                )

    def validate_vent_opening(vent_type: str, vent) -> None:
        criterion = vent.criterion.upper()
        if criterion == "TIME":
            validate_vent_schedule(vent_type, vent)
        elif criterion in {"TEMPERATURE", "FLUX"}:
            target_ids = {target.id for target in getattr(case, "targets", [])}
            if vent.target not in target_ids:
                raise ValueError(
                    f"{vent_type} {vent.id!r}: opening by {criterion.lower()} "
                    "requires an existing target."
                )
            for label, fraction in (
                ("prior", vent.pre_fraction),
                ("subsequent", vent.post_fraction),
            ):
                if not 0.0 <= fraction <= 1.0:
                    raise ValueError(
                        f"{vent_type} {vent.id!r}: {label} opening fraction must be "
                        "0 to 1."
                    )
        else:
            raise ValueError(
                f"{vent_type} {vent.id!r}: opening criterion must be TIME, "
                "TEMPERATURE, or FLUX."
            )

    def material_is_defined(material_id: str) -> bool:
        material_id = material_id.strip()
        if material_id.upper() in {"", "OFF", "NULL", "DEFAULT"}:
            return True

        return material_id in material_ids

    require_unique_ids("compartment", case.compartments)
    require_unique_ids("thermal property", case.materials)
    require_unique_ids("wall vent", case.wall_vents)
    require_unique_ids("ceiling/floor vent", getattr(case, "ceiling_floor_vents", []))
    require_unique_ids("mechanical vent", getattr(case, "mechanical_vents", []))
    require_unique_ids("target", getattr(case, "targets", []))
    require_unique_ids("detection device", getattr(case, "detection_devices", []))
    require_unique_ids("fire property", case.fire_properties)
    require_unique_ids("fire", case.fires)

    for material in case.materials:
        if not material.id.strip() or len(material.id) > 64:
            raise ValueError(
                f"Thermal property {material.id!r}: ID must contain 1 to 64 characters."
            )
        if not 0.0 <= material.emissivity <= 1.0:
            raise ValueError(
                f"Thermal property {material.id!r}: emissivity must be 0 to 1."
            )
        if material.conductivity < 0.0:
            raise ValueError(
                f"Thermal property {material.id!r}: conductivity must be non-negative."
            )
        if material.specific_heat < 0.0:
            raise ValueError(
                f"Thermal property {material.id!r}: specific heat must be non-negative."
            )
        if material.density < 0.0:
            raise ValueError(
                f"Thermal property {material.id!r}: density must be non-negative."
            )
        if material.thickness < 0.0:
            raise ValueError(
                f"Thermal property {material.id!r}: thickness must be non-negative."
            )

    for compartment in case.compartments:
        if compartment.width <= 0.0:
            raise ValueError(f"Compartment {compartment.id!r}: width must be positive.")
        if compartment.depth <= 0.0:
            raise ValueError(f"Compartment {compartment.id!r}: depth must be positive.")
        if compartment.height <= 0.0:
            raise ValueError(f"Compartment {compartment.id!r}: height must be positive.")
        if len(compartment.cross_section_heights) != len(compartment.cross_section_areas):
            raise ValueError(
                f"Compartment {compartment.id!r}: cross-section heights and areas must match."
            )
        for height, area in zip(
            compartment.cross_section_heights, compartment.cross_section_areas
        ):
            if not 0.0 <= height <= compartment.height:
                raise ValueError(
                    f"Compartment {compartment.id!r}: cross-section height must be "
                    "between the floor and ceiling."
                )
            if area < 0.0:
                raise ValueError(
                    f"Compartment {compartment.id!r}: cross-section area must be non-negative."
                )

        for surface_name, material_values in (
            ("ceiling", compartment.ceiling_matl_id),
            ("wall", compartment.wall_matl_id),
            ("floor", compartment.floor_matl_id),
        ):
            for material_id in material_values:
                if not material_is_defined(material_id):
                    raise ValueError(
                        f"Compartment {compartment.id!r}: {surface_name} material "
                        f"{material_id!r} is not defined in Thermal Properties."
                    )

    for vent in case.wall_vents:
        first_compartment = get_compartment(
            "Wall vent", vent.id, "first", vent.first_comp_id
        )
        if vent.second_comp_id != "OUTSIDE" and vent.second_comp_id not in compartment_ids:
            raise ValueError(
                f"Wall vent {vent.id!r}: second compartment "
                f"{vent.second_comp_id!r} does not exist."
            )
        if vent.first_comp_id == vent.second_comp_id:
            raise ValueError(
                f"Wall vent {vent.id!r}: the two compartments must be different."
            )
        if vent.bottom < 0.0 or vent.bottom > first_compartment.height:
            raise ValueError(
                f"Wall vent {vent.id!r}: bottom must be between the floor and ceiling "
                f"of compartment {vent.first_comp_id!r}."
            )
        if vent.height <= 0.0 or vent.bottom + vent.height > first_compartment.height:
            raise ValueError(
                f"Wall vent {vent.id!r}: top is above the ceiling of compartment "
                f"{vent.first_comp_id!r}. Reduce the height or bottom elevation."
            )
        if vent.width <= 0.0 or vent.width > max(first_compartment.width, first_compartment.depth):
            raise ValueError(
                f"Wall vent {vent.id!r}: width must be positive and no greater than "
                f"the dimensions of compartment {vent.first_comp_id!r}."
            )
        if vent.second_comp_id != "OUTSIDE":
            second_compartment = compartments[vent.second_comp_id]
            vent_bottom = vent.bottom + first_compartment.origin_z
            vent_top = vent_bottom + vent.height
            if (
                vent_bottom < second_compartment.origin_z
                or vent_top > second_compartment.origin_z + second_compartment.height
            ):
                raise ValueError(
                    f"Wall vent {vent.id!r}: it extends below the floor or above the "
                    f"ceiling of compartment {vent.second_comp_id!r}."
                )
        validate_vent_opening("Wall vent", vent)

    for vent in getattr(case, "ceiling_floor_vents", []):
        top_compartment = None
        bottom_compartment = None
        if vent.top_comp_id != "OUTSIDE":
            top_compartment = get_compartment(
                "Ceiling/floor vent", vent.id, "top", vent.top_comp_id
            )
        if vent.bottom_comp_id != "OUTSIDE":
            bottom_compartment = get_compartment(
                "Ceiling/floor vent", vent.id, "bottom", vent.bottom_comp_id
            )
        if vent.top_comp_id == vent.bottom_comp_id:
            raise ValueError(
                f"Ceiling/floor vent {vent.id!r}: the two compartments must be different."
            )
        if vent.area <= 0.0:
            raise ValueError(
                f"Ceiling/floor vent {vent.id!r}: area must be positive."
            )
        if top_compartment is not None and vent.area > top_compartment.width * top_compartment.depth:
            raise ValueError(
                f"Ceiling/floor vent {vent.id!r}: area must be no greater than the floor "
                f"area of compartment {vent.top_comp_id!r}."
            )
        if top_compartment is not None and not 0.0 <= vent.offset_x <= top_compartment.width:
            raise ValueError(
                f"Ceiling/floor vent {vent.id!r}: X offset must be within compartment "
                f"{vent.top_comp_id!r}."
            )
        if top_compartment is not None and not 0.0 <= vent.offset_y <= top_compartment.depth:
            raise ValueError(
                f"Ceiling/floor vent {vent.id!r}: Y offset must be within compartment "
                f"{vent.top_comp_id!r}."
            )
        if top_compartment is not None and bottom_compartment is not None:
            if abs(top_compartment.origin_z - (bottom_compartment.origin_z + bottom_compartment.height)) > 0.1:
                raise ValueError(
                    f"Ceiling/floor vent {vent.id!r}: the floor of top compartment "
                    f"{vent.top_comp_id!r} must align with the ceiling of bottom compartment "
                    f"{vent.bottom_comp_id!r}."
                )
        validate_vent_opening("Ceiling/floor vent", vent)

    for vent in getattr(case, "mechanical_vents", []):
        from_compartment = None
        to_compartment = None
        if vent.from_comp_id != "OUTSIDE":
            from_compartment = get_compartment(
                "Mechanical vent", vent.id, "from", vent.from_comp_id
            )
        if vent.to_comp_id != "OUTSIDE":
            to_compartment = get_compartment(
                "Mechanical vent", vent.id, "to", vent.to_comp_id
            )
        if vent.from_comp_id == vent.to_comp_id:
            raise ValueError(
                f"Mechanical vent {vent.id!r}: the two compartments must be different."
            )
        if vent.from_area <= 0.0 or vent.to_area <= 0.0:
            raise ValueError(f"Mechanical vent {vent.id!r}: diffuser areas must be positive.")
        if vent.begin_dropoff < 0.0 or vent.zero_flow < 0.0:
            raise ValueError(f"Mechanical vent {vent.id!r}: fan pressure cutoffs must be non-negative.")
        if vent.begin_dropoff >= vent.zero_flow:
            raise ValueError(
                f"Mechanical vent {vent.id!r}: the flow-dropoff pressure must be less "
                "than the zero-flow pressure."
            )
        if vent.filter_time < 0.0:
            raise ValueError(f"Mechanical vent {vent.id!r}: filter time must be non-negative.")
        for location, comp, area, height, orientation in (
            ("from", from_compartment, vent.from_area, vent.from_height, vent.from_orientation),
            ("to", to_compartment, vent.to_area, vent.to_height, vent.to_orientation),
        ):
            if comp is not None and orientation.upper() == "VERTICAL":
                half_size = area ** 0.5 / 2.0
                if height - half_size < 0.0 or height + half_size > comp.height:
                    raise ValueError(
                        f"Mechanical vent {vent.id!r}: the {location} diffuser extends "
                        f"below the floor or above the ceiling of compartment {comp.id!r}."
                    )
        validate_vent_opening("Mechanical vent", vent)

    for target in getattr(case, "targets", []):
        if target.comp_id not in compartment_ids:
            raise ValueError(
                f"Target {target.id!r}: compartment {target.comp_id!r} does not exist."
            )
        if len(target.matl_id) != 3 or len(target.thickness) != 3:
            raise ValueError(f"Target {target.id!r}: at most three material layers are supported.")
        if target.adiabatic and target.matl_id[0].strip() not in material_ids:
            raise ValueError(
                f"Adiabatic target {target.id!r}: select a material defined in "
                "Thermal Properties for its emissivity."
            )
        if target.matl_id[0].strip().upper() == "OFF":
            raise ValueError(
                f"Target {target.id!r}: OFF is not a valid target material. "
                "Select a material defined in Thermal Properties."
            )
        unused_layer = False
        for layer, (material_id, thickness) in enumerate(zip(target.matl_id, target.thickness), 1):
            if not math.isfinite(thickness) or thickness < 0.0:
                raise ValueError(f"Target {target.id!r}, layer {layer}: layer thickness must be finite and non-negative.")
            if material_id.strip().upper() == "OFF":
                unused_layer = True
                if thickness != 0.0:
                    raise ValueError(f"Target {target.id!r}, layer {layer}: select a material for this layer thickness.")
                continue
            if unused_layer:
                raise ValueError(f"Target {target.id!r}: select material layers in order without gaps.")
            if not material_is_defined(material_id):
                raise ValueError(
                    f"Target {target.id!r}, layer {layer}: material {material_id!r} is not "
                    "defined in Thermal Properties."
                )
        if target.target_type.upper() not in {"PLATE", "CYLINDER"}:
            raise ValueError(
                f"Target {target.id!r}: target type must be PLATE or CYLINDER."
            )
        if not math.isfinite(target.temperature_depth) or target.temperature_depth < 0.0:
            raise ValueError(
                f"Target {target.id!r}: internal temperature depth must be non-negative."
            )
        target_compartment = compartments[target.comp_id]
        if not 0.0 <= target.x_position <= target_compartment.width:
            raise ValueError(f"Target {target.id!r}: X position is outside its compartment.")
        if not 0.0 <= target.y_position <= target_compartment.depth:
            raise ValueError(f"Target {target.id!r}: Y position is outside its compartment.")
        if not 0.0 <= target.z_position <= target_compartment.height:
            raise ValueError(f"Target {target.id!r}: Z position is outside its compartment.")
        if any(abs(value) > 1.0 for value in (target.x_normal, target.y_normal, target.z_normal)):
            raise ValueError(f"Target {target.id!r}: normal-vector values must be between -1 and 1.")
        if target.depth_units.upper() == "FRACTION":
            if target.temperature_depth > 1.0:
                raise ValueError(
                    f"Target {target.id!r}: internal temperature depth fraction must be 0 to 1."
                )
        else:
            thickness = sum(
                layer_thickness or next(
                    (material.thickness for material in case.materials if material.id == material_id), 0.0
                )
                for material_id, layer_thickness in zip(target.matl_id, target.thickness)
                if material_id.strip().upper() != "OFF"
            )
            if not math.isfinite(thickness) or (
                target.temperature_depth > thickness
                and not math.isclose(target.temperature_depth, thickness, rel_tol=1.0e-10, abs_tol=1.0e-12)
            ):
                raise ValueError(
                    f"Target {target.id!r}: internal temperature depth exceeds target thickness."
                )

    for device in getattr(case, "detection_devices", []):
        if device.comp_id not in compartment_ids:
            raise ValueError(
                f"Detection device {device.id!r}: compartment "
                f"{device.comp_id!r} does not exist."
            )
        if device.device_type.upper() not in {
            "SPRINKLER",
            "SMOKE_DETECTOR",
            "HEAT_DETECTOR",
        }:
            raise ValueError(
                f"Detection device {device.id!r}: invalid type {device.device_type!r}."
            )
        device_compartment = compartments[device.comp_id]
        if not 0.0 <= device.x_position <= device_compartment.width:
            raise ValueError(
                f"Detection device {device.id!r}: X position is outside its compartment."
            )
        if not 0.0 <= device.y_position <= device_compartment.depth:
            raise ValueError(
                f"Detection device {device.id!r}: Y position is outside its compartment."
            )
        if not 0.0 <= device.z_position <= device_compartment.height:
            raise ValueError(
                f"Detection device {device.id!r}: Z position is outside its compartment."
            )

    for conn in getattr(case, "wall_surface_connections", []):
        if conn.first_comp_id not in compartment_ids:
            raise ValueError(
                f"Wall surface connection: first compartment "
                f"{conn.first_comp_id!r} does not exist."
            )
        if conn.second_comp_id not in compartment_ids:
            raise ValueError(
                f"Wall surface connection: second compartment "
                f"{conn.second_comp_id!r} does not exist."
            )
        if not 0.0 <= conn.fraction <= 1.0:
            raise ValueError("Wall surface connection fraction must be 0 to 1.")

    for conn in getattr(case, "ceiling_floor_surface_connections", []):
        if conn.top_comp_id not in compartment_ids:
            raise ValueError(
                f"Ceiling/floor surface connection: top compartment "
                f"{conn.top_comp_id!r} does not exist."
            )
        if conn.bottom_comp_id not in compartment_ids:
            raise ValueError(
                f"Ceiling/floor surface connection: bottom compartment "
                f"{conn.bottom_comp_id!r} does not exist."
            )

    for vis in getattr(case, "output_visualizations", []):
        comp_id = vis.comp_id.strip()
        if comp_id.upper() not in {"ALL", "NULL", ""} and comp_id not in compartment_ids:
            raise ValueError(
                f"Visualization output: compartment {comp_id!r} does not exist."
            )

        vis_type = vis.visualization_type.upper()
        if vis_type not in {"2-D", "3-D", "ISOF"}:
            raise ValueError(
                f"Visualization output: type must be 2-D, 3-D, or ISOF, got "
                f"{vis.visualization_type!r}."
            )

        axis = vis.axis.upper()[0:1]
        if vis_type == "2-D" and axis not in {"X", "Y", "Z"}:
            raise ValueError(
                f"Visualization output: 2-D axis must be X, Y, or Z, got "
                f"{vis.axis!r}."
            )
        if vis_type == "2-D":
            visualization_compartments = (
                case.compartments
                if comp_id.upper() in {"ALL", "NULL", ""}
                else [compartments[comp_id]]
            )
            dimension_name = {"X": "width", "Y": "depth", "Z": "height"}[axis]
            for visualization_compartment in visualization_compartments:
                maximum = getattr(visualization_compartment, dimension_name)
                if not 0.0 <= vis.value <= maximum:
                    raise ValueError(
                        f"Visualization output: {axis} position is outside compartment "
                        f"{visualization_compartment.id!r}."
                    )

    property_ids = {prop.id for prop in case.fire_properties}

    for prop in case.fire_properties:
        validate_fire_property(prop)

    if case.fires and not property_ids:
        raise ValueError("At least one fire property definition is required.")

    for fire in case.fires:
        for name in ("decay_time", "spray_density"):
            value = getattr(fire, name)
            if not math.isfinite(value) or value <= 0.0:
                raise ValueError(f"Fire {fire.id!r}: {name.upper()} must be finite and positive.")
        if fire.comp_id not in compartment_ids:
            raise ValueError(
                f"Fire {fire.id!r}: compartment {fire.comp_id!r} does not exist."
            )
        if fire.fire_property_id not in property_ids:
            raise ValueError(
                f"Fire {fire.id!r}: fire properties ID "
                f"{fire.fire_property_id!r} does not exist."
            )

        fire_compartment = compartments[fire.comp_id]
        if not 0.0 <= fire.x_position <= fire_compartment.width:
            raise ValueError(f"Fire {fire.id!r}: X position is outside its compartment.")
        if not 0.0 <= fire.y_position <= fire_compartment.depth:
            raise ValueError(f"Fire {fire.id!r}: Y position is outside its compartment.")

        ignition = fire.ignition_criterion.upper()
        if ignition not in {"TIME", "TEMPERATURE", "FLUX"}:
            raise ValueError(
                f"Fire {fire.id!r}: ignition criterion must be TIME, TEMPERATURE, "
                "or FLUX."
            )
        if ignition != "TIME":
            target_ids = {target.id for target in getattr(case, "targets", [])}
            if fire.target not in target_ids:
                raise ValueError(
                    f"Fire {fire.id!r}: ignition by {ignition.lower()} requires an "
                    "existing target."
                )


def write_cfast_input(case: CfastCase, path: str | Path) -> None:
    validate_case(case)

    path = Path(path)
    lines: list[str] = []

    add_wrapped_namelist(
        lines,
        "HEAD",
        [
            f"VERSION = {case.version}",
            f"TITLE = {cfast_string(case.title)}",
        ],
    )

    lines.append("!! CFAST input generated by CEdit 8")
    lines.append("")

    add_wrapped_namelist(
        lines,
        "TIME",
        [
            f"SIMULATION = {cfast_number(case.simulation_time)}",
            f"PRINT = {cfast_number(case.print_interval)}",
            f"SMOKEVIEW = {cfast_number(case.smokeview_interval)}",
            f"SPREADSHEET = {cfast_number(case.spreadsheet_interval)}",
        ],
    )

    add_wrapped_namelist(
        lines,
        "INIT",
        [
            f"PRESSURE = {cfast_number(case.pressure)}",
            f"RELATIVE_HUMIDITY = {cfast_number(case.relative_humidity)}",
            f"INTERIOR_TEMPERATURE = {cfast_number(case.interior_temperature)}",
            f"EXTERIOR_TEMPERATURE = {cfast_number(case.exterior_temperature)}",
            f"INTERIOR_O2_MASS_FRACTION = {cfast_number(case.interior_o2_mass_fraction)}",
            f"EXTERIOR_O2_MASS_FRACTION = {cfast_number(case.exterior_o2_mass_fraction)}",
        ],
    )

    misc_fields = []
    if case.adiabatic_surfaces:
        misc_fields.append("ADIABATIC = .TRUE.")
    misc_fields.append(f"LOWER_OXYGEN_LIMIT = {cfast_number(case.lower_oxygen_limit)}")
    if case.max_iteration != -1:
        misc_fields.append(f"MAX_ITERATION = {cfast_number(case.max_iteration)}")
    if case.max_time_step is not None:
        misc_fields.append(f"MAX_TIME_STEP = {cfast_number(case.max_time_step)}")
    if not case.overwrite:
        misc_fields.append("OVERWRITE = .FALSE.")
    misc_fields.append(f"SPECIFIC_EXTINCTION = {cfast_number(case.specific_extinction)}")

    add_wrapped_namelist(lines, "MISC", misc_fields)
    lines.append("")

    diag_records = []
    extra_namelists = []
    for extra_namelist in getattr(case, "extra_namelists", []):
        text = extra_namelist.strip()
        if text.upper().startswith("&DIAG"):
            diag_records.append([
                field for _, field in namelist_field_texts(text)
                if residual_debug_value(field) is None
            ])
        elif text:
            extra_namelists.append(text)

    if getattr(case, "debug_output", False):
        if not diag_records:
            diag_records.append([])
        diag_records[0].append("RESIDUAL_DEBUG_PRINT = .TRUE.")

    for diag_fields in diag_records:
        if not diag_fields:
            continue
        add_wrapped_namelist(lines, "DIAG", diag_fields)
        lines.append("")

    outp_fields = []
    if getattr(case, "net_heat_flux_output", False):
        outp_fields.append("NET_HEAT_FLUX_OUTPUT = .TRUE.")

    spreadsheet_output = spreadsheet_output_code(case)
    if spreadsheet_output != "CDMVW":
        outp_fields.append(f"SPREADSHEET_OUTPUT = {cfast_string(spreadsheet_output)}")

    if outp_fields:
        add_wrapped_namelist(lines, "OUTP", outp_fields)
        lines.append("")

    if case.materials:
        lines.append("!! Thermal Properties")
        for material in case.materials:
            fields = [
                f"ID = {cfast_string(material.id)}",
                f"MATERIAL = {cfast_string(material.material)}",
                f"CONDUCTIVITY = {cfast_number(material.conductivity)}",
                f"SPECIFIC_HEAT = {cfast_number(material.specific_heat)}",
                f"DENSITY = {cfast_number(material.density)}",
                f"THICKNESS = {cfast_number(material.thickness)}",
                f"EMISSIVITY = {cfast_number(material.emissivity)}",
            ]

            if material.fyi:
                fields.append(f"FYI = {cfast_string(material.fyi)}")

            add_wrapped_namelist(lines, "MATL", fields)

        lines.append("")

    lines.append("!! Compartments")
    for compartment in case.compartments:
        fields = [
            f"ID = {cfast_string(compartment.id)}",
            f"DEPTH = {cfast_number(compartment.depth)}",
            f"HEIGHT = {cfast_number(compartment.height)}",
            f"WIDTH = {cfast_number(compartment.width)}",
            f"ORIGIN = {cfast_vector((compartment.origin_x, compartment.origin_y, compartment.origin_z))}",
            f"GRID = {cfast_vector(compartment.grid)}",
        ]

        for surface in ("ceiling", "wall", "floor"):
            material_ids = getattr(compartment, f"{surface}_matl_id")
            thicknesses = getattr(compartment, f"{surface}_thickness")
            active = [i for i, material_id in enumerate(material_ids)
                      if material_id.strip().upper() != "OFF"]
            if not active:
                continue
            prefix = surface.upper()
            if active == list(range(len(active))):
                # A short namelist array assignment leaves the trailing defaults intact.
                fields.append(f"{prefix}_MATL_ID = {cfast_string_vector(material_ids[:len(active)])}")
                fields.append(f"{prefix}_THICKNESS = {cfast_vector(thicknesses[:len(active)])}")
            else:
                # Preserve positions when an unused layer precedes an active one.
                for i in active:
                    fields.append(f"{prefix}_MATL_ID({i + 1}) = {cfast_string(material_ids[i])}")
                    fields.append(f"{prefix}_THICKNESS({i + 1}) = {cfast_number(thicknesses[i])}")

        if compartment.hall:
            fields.append("HALL = .TRUE.")
        if compartment.shaft:
            fields.append("SHAFT = .TRUE.")
        leak_area_ratios = (
            compartment.wall_leak_area_ratio,
            compartment.floor_leak_area_ratio,
            compartment.ceiling_leak_area_ratio,
        )
        use_ratios = compartment.use_leak_area_ratios
        if use_ratios is None:
            # Imported cases follow CFAST's flow-coefficient precedence.
            use_ratios = compartment.flow_coefficient <= 0.0 and any(leak_area_ratios)
        if use_ratios:
            if any(leak_area_ratios):
                fields.append(f"LEAK_AREA_RATIO = {cfast_vector(leak_area_ratios)}")
        elif compartment.flow_coefficient != 0.0:
            fields.append(f"FLOW_COEFFICIENT = {cfast_number(compartment.flow_coefficient)}")

        if compartment.cross_section_heights and compartment.cross_section_areas:
            fields.append(
                f"CROSS_SECT_HEIGHTS = {cfast_vector(compartment.cross_section_heights)}"
            )
            fields.append(
                f"CROSS_SECT_AREAS = {cfast_vector(compartment.cross_section_areas)}"
            )

        if compartment.fyi:
            fields.append(f"FYI = {cfast_string(compartment.fyi)}")

        add_wrapped_namelist(lines, "COMP", fields)

    lines.append("")

    if case.wall_vents:
        lines.append("!! Wall Vents")
        for vent in case.wall_vents:
            fields = [
                "TYPE = 'WALL'",
                f"ID = {cfast_string(vent.id)}",
                f"COMP_IDS = {cfast_string(vent.first_comp_id)} {cfast_string(vent.second_comp_id)}",
                f"BOTTOM = {cfast_number(vent.bottom)}",
                f"HEIGHT = {cfast_number(vent.height)}",
                f"WIDTH = {cfast_number(vent.width)}",
            ]

            criterion = vent.criterion.upper()
            if criterion == "TIME":
                t_values, f_values = scheduled_values(vent)
            else:
                t_values, f_values = [], []

            if criterion == "TIME" and t_values and f_values:
                fields.extend(
                    [
                        f"CRITERION = {cfast_string(vent.criterion)}",
                        f"T = {cfast_vector(t_values)}",
                        f"F = {cfast_vector(f_values)}",
                    ]
                )
            elif criterion in {"TEMPERATURE", "FLUX"}:
                fields.extend(
                    [
                        f"CRITERION = {cfast_string(criterion)}",
                        f"SETPOINT = {cfast_number(vent.setpoint)}",
                        f"DEVC_ID = {cfast_string(vent.target)}",
                        f"PRE_FRACTION = {cfast_number(vent.pre_fraction)}",
                        f"POST_FRACTION = {cfast_number(vent.post_fraction)}",
                    ]
                )

            fields.extend(
                [
                    f"FACE = {cfast_string(vent.face)}",
                    f"OFFSET = {cfast_number(vent.offset)}",
                ]
            )

            if vent.fyi:
                fields.append(f"FYI = {cfast_string(vent.fyi)}")

            add_wrapped_namelist(lines, "VENT", fields)

        lines.append("")

    if getattr(case, "ceiling_floor_vents", []):
        lines.append("!! Ceiling/Floor Vents")
        for vent in case.ceiling_floor_vents:
            vent_type = getattr(vent, "vent_type", "FLOOR").upper()
            criterion = vent.criterion.upper()
            if criterion == "TIME":
                t_values, f_values = scheduled_values(vent)
            else:
                t_values, f_values = [], []

            fields = [
                f"TYPE = {cfast_string(vent_type)}",
                f"ID = {cfast_string(vent.id)}",
                f"COMP_IDS = {cfast_string(vent.top_comp_id)} {cfast_string(vent.bottom_comp_id)}",
                f"AREA = {cfast_number(vent.area)}",
                f"SHAPE = {cfast_string(vent.shape)}",
                f"OFFSETS = {cfast_vector((vent.offset_x, vent.offset_y))}",
            ]

            if criterion == "TIME" and t_values and f_values:
                fields.extend(
                    [
                        f"CRITERION = {cfast_string(criterion)}",
                        f"T = {cfast_vector(t_values)}",
                        f"F = {cfast_vector(f_values)}",
                    ]
                )
            elif criterion in {"TEMPERATURE", "FLUX"}:
                fields.extend(
                    [
                        f"CRITERION = {cfast_string(criterion)}",
                        f"SETPOINT = {cfast_number(vent.setpoint)}",
                        f"DEVC_ID = {cfast_string(vent.target)}",
                        f"PRE_FRACTION = {cfast_number(vent.pre_fraction)}",
                        f"POST_FRACTION = {cfast_number(vent.post_fraction)}",
                    ]
                )

            if vent.fyi:
                fields.append(f"FYI = {cfast_string(vent.fyi)}")

            add_wrapped_namelist(lines, "VENT", fields)

        lines.append("")

    if getattr(case, "mechanical_vents", []):
        lines.append("!! Mechanical Ventilation")
        for vent in case.mechanical_vents:
            criterion = vent.criterion.upper()
            if criterion == "TIME":
                t_values, f_values = scheduled_values(vent)
            else:
                t_values, f_values = [], []
            fields = [
                "TYPE = 'MECHANICAL'",
                f"ID = {cfast_string(vent.id)}",
                f"COMP_IDS = {cfast_string(vent.from_comp_id)} {cfast_string(vent.to_comp_id)}",
                f"AREAS = {cfast_vector((vent.from_area, vent.to_area))}",
                f"HEIGHTS = {cfast_vector((vent.from_height, vent.to_height))}",
                f"ORIENTATIONS = {cfast_string_vector((vent.from_orientation, vent.to_orientation))}",
                f"FLOW = {cfast_number(vent.flow)}",
                f"CUTOFFS = {cfast_vector((vent.begin_dropoff, vent.zero_flow))}",
                f"OFFSETS = {cfast_vector((vent.from_offset_x, vent.from_offset_y, vent.to_offset_x, vent.to_offset_y))}",
            ]

            if vent.filter_efficiency != 0.0:
                fields.append(f"FILTER_EFFICIENCY = {cfast_number(vent.filter_efficiency)}")
            if vent.filter_time != 0.0:
                fields.append(f"FILTER_TIME = {cfast_number(vent.filter_time)}")

            if criterion == "TIME" and t_values and f_values:
                fields.extend(
                    [
                        f"CRITERION = {cfast_string(criterion)}",
                        f"T = {cfast_vector(t_values)}",
                        f"F = {cfast_vector(f_values)}",
                    ]
                )
            elif criterion in {"TEMPERATURE", "FLUX"}:
                fields.extend(
                    [
                        f"CRITERION = {cfast_string(criterion)}",
                        f"SETPOINT = {cfast_number(vent.setpoint)}",
                        f"DEVC_ID = {cfast_string(vent.target)}",
                        f"PRE_FRACTION = {cfast_number(vent.pre_fraction)}",
                        f"POST_FRACTION = {cfast_number(vent.post_fraction)}",
                    ]
                )

            if vent.fyi:
                fields.append(f"FYI = {cfast_string(vent.fyi)}")

            add_wrapped_namelist(lines, "VENT", fields)

        lines.append("")

    if getattr(case, "targets", []):
        lines.append("!! Targets")
        for target in case.targets:
            fields = [
                f"TYPE = {cfast_string(target.target_type.upper())}",
                f"ID = {cfast_string(target.id)}",
                f"COMP_ID = {cfast_string(target.comp_id)}",
                f"LOCATION = {cfast_vector((target.x_position, target.y_position, target.z_position))}",
                (
                    f"NORMAL = {cfast_vector((target.x_normal, target.y_normal, target.z_normal))}"
                    if target.surface_orientation == "USER SPECIFIED"
                    else f"SURFACE_ORIENTATION = {cfast_string(target.surface_orientation)}"
                ),
                f"MATL_ID = {cfast_string_vector([value for value in target.matl_id if value.upper() != 'OFF'])}",
                f"TEMPERATURE_DEPTH = {cfast_number(target.temperature_depth)}",
                f"DEPTH_UNITS = {cfast_string(target.depth_units.upper())}",
            ]

            specified = [i for i, value in enumerate(target.thickness) if value != 0.0]
            if specified == list(range(len(specified))) and specified:
                fields.append(f"THICKNESS = {cfast_vector(target.thickness[:len(specified)])}")
            else:
                for i in specified:
                    fields.append(f"THICKNESS({i + 1}) = {cfast_number(target.thickness[i])}")

            if target.adiabatic:
                fields.extend([
                    "ADIABATIC_TARGET = .TRUE.",
                    f"CONVECTION_COEFFICIENTS = {cfast_vector((target.convection_coefficient_front, target.convection_coefficient_back))}",
                ])

            if target.surface_temperature is not None:
                fields.append(
                    f"SURFACE_TEMPERATURE = {cfast_number(target.surface_temperature)}"
                )

            if target.fyi:
                fields.append(f"FYI = {cfast_string(target.fyi)}")

            add_wrapped_namelist(lines, "DEVC", fields)

        lines.append("")

    if getattr(case, "detection_devices", []):
        lines.append("!! Detection / Suppression")
        for device in case.detection_devices:
            fields = [
                f"TYPE = {cfast_string(device.device_type.upper())}",
                f"ID = {cfast_string(device.id)}",
                f"COMP_ID = {cfast_string(device.comp_id)}",
                f"LOCATION = {cfast_vector((device.x_position, device.y_position, device.z_position))}",
            ]

            if device.device_type.upper() == "SMOKE_DETECTOR":
                fields.append(f"SETPOINT = {cfast_number(device.activation_obscuration)}")
            else:
                fields.append(f"SETPOINT = {cfast_number(device.activation_temperature)}")

            if device.device_type.upper() in {"SPRINKLER", "HEAT_DETECTOR"}:
                fields.append(f"RTI = {cfast_number(device.rti)}")
            if device.device_type.upper() == "SPRINKLER":
                fields.append(f"SPRAY_DENSITY = {cfast_number(device.spray_density)}")

            if device.fyi:
                fields.append(f"FYI = {cfast_string(device.fyi)}")

            add_wrapped_namelist(lines, "DEVC", fields)

        lines.append("")

    if getattr(case, "wall_surface_connections", []) or getattr(
        case,
        "ceiling_floor_surface_connections",
        [],
    ):
        lines.append("!! Surface Connections")

        for conn in case.wall_surface_connections:
            fields = [
                "TYPE = 'WALL'",
                f"COMP_ID = {cfast_string(conn.first_comp_id)}",
                f"COMP_IDS = {cfast_string(conn.second_comp_id)}",
                f"F = {cfast_number(conn.fraction)}",
            ]

            if conn.fyi:
                fields.append(f"FYI = {cfast_string(conn.fyi)}")

            add_wrapped_namelist(lines, "CONN", fields)

        for conn in case.ceiling_floor_surface_connections:
            fields = [
                "TYPE = 'FLOOR'",
                f"COMP_ID = {cfast_string(conn.top_comp_id)}",
                f"COMP_IDS = {cfast_string(conn.bottom_comp_id)}",
            ]

            if conn.fyi:
                fields.append(f"FYI = {cfast_string(conn.fyi)}")

            add_wrapped_namelist(lines, "CONN", fields)

        lines.append("")

    lines.append("!! Fires")
    for fire in case.fires:
        fields = [
            f"ID = {cfast_string(fire.id)}",
            f"COMP_ID = {cfast_string(fire.comp_id)}",
            f"DECAY_TIME = {cfast_number(fire.decay_time)}",
            f"FIRE_ID = {cfast_string(fire.fire_property_id)}",
            f"IGNITION_CRITERION = {cfast_string(fire.ignition_criterion.upper())}",
            f"SETPOINT = {cfast_number(fire.setpoint)}",
            f"LOCATION = {cfast_vector((fire.x_position, fire.y_position))}",
            f"SPRAY_DENSITY = {cfast_number(fire.spray_density)}",
        ]

        if fire.target:
            fields.append(f"DEVC_ID = {cfast_string(fire.target)}")

        if fire.fyi:
            fields.append(f"FYI = {cfast_string(fire.fyi)}")

        add_wrapped_namelist(lines, "FIRE", fields)

    lines.append("")
    lines.append("!! Fire Properties")
    referenced_property_ids = {fire.fire_property_id for fire in case.fires}
    for prop in case.fire_properties:
        if prop.id not in referenced_property_ids:
            continue
        fields = [
            f"ID = {cfast_string(prop.id)}",
            f"CARBON = {prop.carbon}",
        ]
        if prop.chlorine != 0:
            fields.append(f"CHLORINE = {prop.chlorine}")
        fields.append(f"HYDROGEN = {prop.hydrogen}")
        if prop.nitrogen != 0:
            fields.append(f"NITROGEN = {prop.nitrogen}")
        if prop.oxygen != 0:
            fields.append(f"OXYGEN = {prop.oxygen}")
        fields.extend([
            f"HEAT_OF_COMBUSTION = {cfast_number(prop.heat_of_combustion)}",
            f"RADIATIVE_FRACTION = {cfast_number(prop.radiative_fraction)}",
        ])
        add_wrapped_namelist(lines, "CHEM", fields)

        lines.append(
            f"&TABL ID = {cfast_string(prop.id)}, "
            "LABELS = 'TIME', 'HRR', 'HEIGHT', 'AREA', 'CO_YIELD',"
        )
        lines.append("      'SOOT_YIELD', 'HCN_YIELD', 'TRACE_YIELD' /")

        for point in prop.sorted_ramp():
            data = (
                point.time,
                point.hrr,
                point.height,
                point.area,
                point.co_yield,
                point.soot_yield,
                point.hcn_yield,
                point.trace_yield,
            )

            add_wrapped_namelist(
                lines,
                "TABL",
                [
                    f"ID = {cfast_string(prop.id)}",
                    f"DATA = {cfast_vector(data)}",
                ],
            )

    lines.append("")

    if getattr(case, "output_visualizations", []):
        lines.append("!! Visualizations")

        for vis in case.output_visualizations:
            vis_type = vis.visualization_type.upper()
            comp_id = vis.comp_id.strip()
            comp_value = "NULL" if comp_id.upper() in {"ALL", "NULL", ""} else comp_id

            if vis_type == "ISOF":
                add_wrapped_namelist(lines, "ISOF", [
                    f"COMP_ID = {cfast_string(comp_value)}",
                    f"VALUE = {cfast_number(vis.value)}",
                ])
            elif vis_type == "2-D":
                axis = vis.axis.upper()[0:1]
                add_wrapped_namelist(
                    lines,
                    "SLCF",
                    [
                        "DOMAIN = '2-D'",
                        f"COMP_ID = {cfast_string(comp_value)}",
                        f"PLANE = {cfast_string(axis)}",
                        f"POSITION = {cfast_number(vis.value)}",
                    ],
                )
            else:
                add_wrapped_namelist(
                    lines,
                    "SLCF",
                    [
                        "DOMAIN = '3-D'",
                        f"COMP_ID = {cfast_string(comp_value)}",
                    ],
                )

        lines.append("")

    for extra_namelist in extra_namelists:
        text = extra_namelist.strip()
        if text:
            lines.append(text)
            lines.append("")

    lines.append("&TAIL /")

    text = "\n".join(lines) + "\n"
    if path.exists():
        try:
            if path.read_text(encoding="utf-8") == text:
                return
        except UnicodeDecodeError:
            pass

    path.write_text(text, encoding="utf-8")
