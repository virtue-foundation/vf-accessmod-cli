import functools
import os
import re
import subprocess
import sys
from dataclasses import dataclass
from threading import Lock, Thread

from flask import Flask, request, send_from_directory
from werkzeug.utils import secure_filename

app = Flask(__name__)

JOB_CONFLICT_MSG = "Cannot start job until previous one is finished"


class JobConflictError(ValueError):
    """A job is already running and another was requested."""


@app.errorhandler(JobConflictError)
def _handle_job_conflict(_error):
    return {"error": JOB_CONFLICT_MSG}, 409


_REGION_RE = re.compile(r"^[A-Za-z0-9_-]+\Z")

# Which engine runs the accessibility and coverage analyses: "grass" (the R scripts, the
# default) or "native" (the in-memory engine in src/native).
ENGINE_ENV = "ACCESSMOD_ENGINE"
ENGINES = ("grass", "native")
# Which engine merges the land cover: "grass" (mergeLandCover.R, the default) or "native".
LANDCOVER_ENGINE_ENV = "ACCESSMOD_LANDCOVER_ENGINE"
# Travel direction of the coverage analysis: "to" the facilities (the default) or "from" them.
DIRECTION_ENV = "ACCESSMOD_COVERAGE_DIRECTION"
DIRECTIONS = ("to", "from")


def _setting(name, allowed):
    value = os.environ.get(name, "").strip().lower() or allowed[0]
    if value not in allowed:
        raise ValueError(f"{name} must be one of {', '.join(allowed)}; got {value!r}")
    return value


def selected_engine(knights_move=False, anisotropic=True):
    """The engine for one request. The in-memory engine does the anisotropic analysis without
    the knight's move; any other request goes to the R scripts."""
    engine = _setting(ENGINE_ENV, ENGINES)
    if engine == "native" and (knights_move or not anisotropic):
        return "grass"
    return engine


def _analysis_command(engine, analysis):
    """The start of the command line; both engines take the same options after it."""
    if engine == "native":
        return [
            sys.executable,
            os.path.join(job_runner.source_path, "run_native.py"),
            analysis,
        ]
    script = {
        "accessibility": "accessibilityAnalysis.R",
        "coverage": "geoCoverageAnalysis.R",
        "landcover": "mergeLandCover.R",
    }[analysis]
    return ["Rscript", os.path.join(job_runner.source_path, script)]


class InvalidRegionStringError(ValueError):
    """region_string is malformed; refuse to build paths from it."""


@app.errorhandler(InvalidRegionStringError)
def _handle_invalid_region_string(error):
    return {"error": str(error)}, 400


@dataclass
class JobRunner:
    check_endpoint = "/check"
    file_transfer_endpoint = "/file_transfer"
    landcover_endpoint = "/merge_landcover"
    accessibility_endpoint = "/accessibility_analysis"
    coverage_endpoint = "/coverage_analysis"
    error = False
    last_endpoint = None
    running = False
    source_path = "/workspaces/vf-accessmod-cli/src"

    _JOB_ENDPOINTS = {
        "landcover": "landcover_endpoint",
        "accessibility": "accessibility_endpoint",
        "coverage": "coverage_endpoint",
    }

    def _start_job(self, job):
        """Atomically reserve a job. Raises if one is already running.

        This is the authoritative guard: the test-and-set happens under
        _job_lock so two concurrent requests can never both reserve a job
        (single_job_only is only a fast-fail check).
        """
        if job not in self._JOB_ENDPOINTS:
            raise ValueError("Unexpected job type")
        with _job_lock:
            if self.running:
                raise JobConflictError(JOB_CONFLICT_MSG)
            self.last_endpoint = getattr(self, self._JOB_ENDPOINTS[job])
            self.running = True
            self.error = False

    def status_json(self):
        return {
            "check_endpoint": self.check_endpoint,
            "last_endpoint": self.last_endpoint,
            "running": self.running,
            "error": self.error,
        }

    def tracked_subprocess(self, process):
        # No timeout: coverage analysis on large regions can run for a week of
        # continuous processing. A static wall-clock cap would kill legitimate
        # jobs; hang recovery is handled by container restart at the orchestrator.
        result = subprocess.run(process)
        if result.returncode != 0:
            self.error = True
        self.running = False


def _run_job_in_thread(job, target, args):
    """Reserve the job synchronously, then run target in a thread.

    _start_job reserves atomically before Thread.start(), so single_job_only
    can't be raced by concurrent requests. The wrapper guarantees running is
    cleared even if the job crashes.
    """
    job_runner._start_job(job)

    def run():
        try:
            target(*args)
        except Exception:
            job_runner.error = True
        finally:
            job_runner.running = False

    thread = Thread(target=run)
    try:
        thread.start()
    except Exception:
        job_runner.running = False
        raise
    return thread


_job_lock = Lock()
job_runner = JobRunner()

# a wrong setting stops the app at start, not at the first request
_setting(ENGINE_ENV, ENGINES)
_setting(LANDCOVER_ENGINE_ENV, ENGINES)
_setting(DIRECTION_ENV, DIRECTIONS)


def allowed_file(filename):
    return "." in filename and os.path.splitext(filename)[1].lower() in [
        ".csv",
        ".tif",
        ".img",
        ".geojson",
    ]


def single_job_only(func):
    """Raises an error if a job is already running."""

    @functools.wraps(func)
    def wrapper(*args, **kwargs):
        if job_runner.running:
            raise JobConflictError(JOB_CONFLICT_MSG)
        return func(*args, **kwargs)

    return wrapper


def _add_common_arguments(path_object, command_list, region_string, output_dir=None):
    if output_dir is None:
        output_dir = path_object.path_output
    command_list.extend(["--name", region_string])
    command_list.extend(["--output_dir", output_dir])
    command_list.append("--debug_print")


def _add_accessibility_arguments(
    path_object, command_list, facilities_subset, knights_move, anisotropic
):
    command_list.extend(["--lcv", path_object.path_merged_landcover])
    command_list.extend(["--dem", path_object.path_srtm])
    command_list.extend(["--scenarios", path_object.path_scenario_table])
    command_list.extend(["--facilities", path_object.path_facilities])
    if facilities_subset:
        command_list.extend(["--f_subset", facilities_subset])
    if anisotropic:
        command_list.extend(["--analysis_type", "anisotropic"])
    else:
        command_list.extend(["--analysis_type", "isotropic"])
    if knights_move:
        command_list.append("--knights_move")


class FilePathHandler:
    def __init__(self, region_string):
        if not isinstance(region_string, str) or not _REGION_RE.match(region_string):
            raise InvalidRegionStringError(f"Invalid region_string: {region_string!r}")
        self.region_string = region_string
        self.base_path = "/geodata"
        self.gadm_filename_prefix = "gadm41_"
        self.path_output = os.path.join(self.base_path, region_string[0:3])
        self.path_analysis_output = os.path.join(self.path_output, "analysis")
        os.makedirs(self.path_analysis_output, exist_ok=True)
        self.path_lakes = self._path_combine("lakes.gpkg")
        self.path_land_use_key = self._path_combine("land_use_key.csv")
        self.path_landcover = self._path_combine("esri.tif")
        self.path_rivers = self._path_combine("rivers.gpkg")
        self.path_roads = self._path_combine("roads.gpkg")
        self.path_srtm = self._path_combine("srtm.tif")
        self.path_merged_landcover = self._path_combine("merged_landcover.tif")
        self.path_facilities = self._path_combine("facilities.gpkg")
        self.path_scenario_table = self._path_combine("scenario_table.csv")
        self.path_population = self._path_combine("population.tif")

    def _path_combine(self, suffix):
        return os.path.join(self.path_output, self.region_string + "_" + suffix)

    def get_gadm_path(self, level):
        return os.path.join(
            self.path_output,
            f"{self.gadm_filename_prefix}{self.region_string}_l{level}.gpkg",
        )

    def get_gadm_column(self, level):
        return f"NAME_{abs(level)}"


def run_merge_landcover(
    region_string, skip_rivers=False, skip_lakes=False, skip_artifacts=False
):
    paths = FilePathHandler(region_string)
    process = _analysis_command(_setting(LANDCOVER_ENGINE_ENV, ENGINES), "landcover")
    process.extend(["--lcv", paths.path_landcover])
    process.extend(["--roads", paths.path_roads])
    if skip_rivers:
        process.extend(["--b1", "null"])
    else:
        process.extend(["--b1", paths.path_rivers])
    if skip_lakes:
        process.extend(["--b2", "null"])
    else:
        process.extend(["--b2", paths.path_lakes])
    process.extend(["--table", paths.path_land_use_key])
    if not skip_artifacts:
        process.append("--clean-bridges")
    _add_common_arguments(paths, process, region_string)
    job_runner.tracked_subprocess(process)


def run_accessibility_analysis(
    region_string, facilities_subset=None, knights_move=False, anisotropic=True
):
    paths = FilePathHandler(region_string)
    process = _analysis_command(
        selected_engine(knights_move, anisotropic), "accessibility"
    )
    _add_accessibility_arguments(
        paths, process, facilities_subset, knights_move, anisotropic
    )
    _add_common_arguments(
        paths, process, region_string, output_dir=paths.path_analysis_output
    )
    job_runner.tracked_subprocess(process)


def run_coverage_analysis(
    region_string,
    max_travel_time,
    facilities_subset=None,
    knights_move=False,
    anisotropic=True,
    gadm_level=None,
    capacity_column=None,
):
    processing_order_column = "vfmRelevanceScore"
    facility_name_column = "name"
    paths = FilePathHandler(region_string)
    process = _analysis_command(selected_engine(knights_move, anisotropic), "coverage")
    _add_accessibility_arguments(
        paths, process, facilities_subset, knights_move, anisotropic
    )
    process.extend(["--pop", paths.path_population])
    process.extend(["--f_order", processing_order_column])
    process.extend(["--f_name", facility_name_column])
    process.extend(["--max_time", str(max_travel_time)])
    process.extend(["--direction", _setting(DIRECTION_ENV, DIRECTIONS)])
    if capacity_column:
        process.extend(["--f_capacity", capacity_column])
    if gadm_level is not None:
        process.extend(["--admin", paths.get_gadm_path(gadm_level)])
        process.extend(["--zonal_column", paths.get_gadm_column(gadm_level)])
    _add_common_arguments(
        paths, process, region_string, output_dir=paths.path_analysis_output
    )
    job_runner.tracked_subprocess(process)


@app.post(job_runner.landcover_endpoint)
@single_job_only
def landcover_request():
    request_data = request.get_json()
    region_string = request_data.get("region_string")
    if not region_string:
        return {"error": "region_string is required"}, 400
    skip_rivers = request_data.get("skip_rivers", False)
    skip_lakes = request_data.get("skip_lakes", False)
    skip_artifacts = request_data.get("skip_artifacts", False)
    args = [region_string, skip_rivers, skip_lakes, skip_artifacts]
    _run_job_in_thread("landcover", run_merge_landcover, args)
    return job_runner.status_json(), 202


@app.post(job_runner.accessibility_endpoint)
@single_job_only
def accssibility_request():
    request_data = request.get_json()
    region_string = request_data.get("region_string")
    if not region_string:
        return {"error": "region_string is required"}, 400
    facilities_subset = request_data.get("facilities_subset", None)
    knights_move = request_data.get("knights_move", False)
    anisotropic = request_data.get("anisotropic", True)
    args = [region_string, facilities_subset, knights_move, anisotropic]
    _run_job_in_thread("accessibility", run_accessibility_analysis, args)
    return job_runner.status_json(), 202


@app.post(job_runner.coverage_endpoint)
@single_job_only
def coverage_request():
    request_data = request.get_json()
    region_string = request_data.get("region_string")
    if not region_string:
        return {"error": "region_string is required"}, 400
    facilities_subset = request_data.get("facilities_subset", None)
    knights_move = request_data.get("knights_move", False)
    anisotropic = request_data.get("anisotropic", True)
    max_travel_time = request_data.get("max_travel_time", None)
    if max_travel_time is None:
        return {"error": "max_travel_time is required"}, 400
    gadm_level = request_data.get("gadm_level", None)
    capacity_column = request_data.get("capacity_column", None)
    args = [
        region_string,
        max_travel_time,
        facilities_subset,
        knights_move,
        anisotropic,
        gadm_level,
        capacity_column,
    ]
    _run_job_in_thread("coverage", run_coverage_analysis, args)
    return job_runner.status_json(), 202


@app.get(job_runner.check_endpoint)
def check_request():
    return job_runner.status_json(), 200


@app.route(job_runner.file_transfer_endpoint, methods=["GET", "POST"])
def file_transfer():
    def _get_path_object(json_data):
        return FilePathHandler(json_data["region_string"])

    def _download():
        json_data = request.get_json()
        paths = _get_path_object(json_data)
        filename = json_data["filename"]
        return send_from_directory(directory=paths.path_output, path=filename)

    def _upload():
        paths = _get_path_object(request.form)
        # check if the post request has the file part
        if "file" not in request.files:
            return {"error": "No file part"}, 400
        file = request.files["file"]
        # If the user does not select a file, the browser submits an
        # empty file without a filename.
        if file.filename == "":
            return {"error": "No selected file"}, 400
        if not allowed_file(file.filename):
            return {"error": "File type not allowed"}, 400
        filename = secure_filename(file.filename)
        path = paths.path_output
        os.makedirs(path, exist_ok=True)
        file.save(os.path.join(path, filename))
        return {"region_string": paths.region_string, "filename": filename}, 201

    if request.method == "POST":
        return _upload()
    return _download()
