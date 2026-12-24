import os
import pathlib
import shutil
import subprocess
import time

from celery import Celery

# Set main to prevent the issue caused by running this file (tasks.py) direction (https://docs.celeryq.dev/en/stable/userguide/application.html#main-name).
app = Celery(
    main=__name__,
    broker_connection_retry_on_startup=True,
)


@app.on_after_finalize.connect
def setup_periodic_tasks(sender, **kwargs):
    sender.add_periodic_task(
        86400,
        celeryClearTmp.s(pathlib.Path(os.path.dirname(__file__)) / "tmp"),
        name="clear temporary file",
    )


@app.task
def celeryClearTmp(tmpPath: os.PathLike) -> str:
    tmpPath = pathlib.Path(tmpPath)
    now = time.time()
    if not os.path.exists(tmpPath):
        return "SUCCESS"
    for uuid in os.listdir(tmpPath):
        sessionDir = tmpPath / uuid
        # save for a week
        if os.stat(sessionDir).st_mtime < now - 7 * 86400:
            shutil.rmtree(sessionDir)
    return "SUCCESS"


@app.task
def celeryRemoveDuplicates(inputFiles, rmDupFile):
    subprocess.run(
        f"""removeDuplicates.sh {" ".join(inputFiles)} >{rmDupFile} """,
        shell=True,
        executable="/bin/bash",
        check=True,
    )
    return os.path.basename(rmDupFile)


@app.task
def celeryBuildMarker(markers):
    for marker in markers:
        subprocess.run(
            f"""bowtie2-build {marker} {marker}""",
            shell=True,
            executable="/bin/bash",
            check=True,
        )
    return [
        f"{os.path.basename(marker)}.{ext}"
        for marker in markers
        for ext in ["1.bt2", "2.bt2", "3.bt2", "4.bt2", "rev.1.bt2", "rev.2.bt2"]
    ]


@app.task
def celeryDemultiplex(rmDupFile, markerIndices, minScores, demultiplexFile):
    subprocess.run(
        f"""markerIndices={",".join(markerIndices)} minScores={",".join([str(minScore) for minScore in minScores])} demultiplex.sh {rmDupFile} >{demultiplexFile}""",
        shell=True,
        executable="/bin/bash",
        check=True,
    )
    return os.path.basename(demultiplexFile)


@app.task
def celeryPostProcess(demultiplexFile, toMapFile):
    with open(demultiplexFile, "r") as fd:
        fields = fd.readline().strip().split("\t")
        for nf, field in enumerate(fields):
            if field.isnumeric():
                break

    subprocess.run(
        f"""cut -f1,{nf + 1}-{nf + 2} {demultiplexFile} > {toMapFile}""",
        shell=True,
        executable="/bin/bash",
        check=True,
    )

    return os.path.basename(toMapFile)


@app.task
def celeryRearrange(
    toMapFile, refFile, directionFile, s0, s1, s2, u, v, ru, rv, qu, qv, alignFile
):
    import sys

    cmd = f"""rearrangement <{toMapFile} 3<{refFile} -s0 {s0} -s1 {s1} -s2 {s2} -u {u} -v {v} -ru {ru} -rv {rv} -qu {qu} -qv {qv} | correct_micro_homology.awk -- {refFile} {directionFile} >{alignFile}"""
    sys.stderr.write(cmd + "\n")
    subprocess.run(
        f"""rearrangement <{toMapFile} 3<{refFile} -s0 {s0} -s1 {s1} -s2 {s2} -u {u} -v {v} -ru {ru} -rv {rv} -qu {qu} -qv {qv} | correct_micro_homology.awk -- {refFile} {directionFile} >{alignFile}""",
        shell=True,
        executable="/bin/bash",
        check=True,
    )
    return os.path.basename(alignFile)


@app.task
def celeryDefaultDirection(refFile, directionFile):
    with open(refFile, "r") as rfd, open(directionFile, "w") as cfd:
        cfd.writelines(
            "\t".join(["up"] * (len(line.split("\t")) // 3 - 1)) + "\n" for line in rfd
        )
    return os.path.basename(directionFile)
