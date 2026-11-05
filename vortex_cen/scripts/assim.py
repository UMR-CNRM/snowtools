# -*- coding: utf-8 -*
"""
This script allows to launch a SURFEX/Crocus experiment with snow data assimilation.

Such an experiment is a loop over the following sequence of actions over a set of assimilation dates:

    1. Run an ensemble of SURFEX/Crocus simulations (OFFLINE executable) with an MPI parallelisation until
       an assimilation date. All simulation members are initialised with the same initial conditions (PREP file).
       --> Associated task : "offline_openloop"
    2. Assimilate an available snow observation at the assimilation date with a Particle Filter (SODA executable)

    3. Run an ensemble of SURFEX/Crocus simulations (OFFLINE executable) with an MPI parallelisation from
       the last assimilation date, until the next assimilaiton date (or the date of end simiulation).
       The difference with the execution of step 1 is that this time, each simulation member is initialised by
       specific initial conditions (PREP file) coming from step 2 (SODA analysis).
       --> Associated task : "offline_assim"
"""

import argparse
import os
import time

import vortex
from bronx.stdtypes.date import Date, Time
from vortex.util.config import GenericConfigParser

# TODO : Have a look at mkjob "subjobs" tool
# TODO : Launch this script as a job to avoid waiting on a login node
from snowtools.tools.execute import callSystemOrDie


def parse_command_line():

    parser = argparse.ArgumentParser(
        description='Launch a SURFEX/Crocus experiment with snow data assimilation. \n'
        'Such an experiment is loop over the following sequence of actions over a set of assimilation dates:\n'
        '1. Run an ensemble of SURFEX/Crocus simulations (OFFLINE executable) with an MPI parallelisation until '
        'an assimilation date. All simulation members are initialised with the same initial conditions (PREP file).\n'
        '--> Associated task : "offline_openloop"\n'
        '2. Assimilate an available snow observation at the assimilation date with a Particle Filter '
        '(SODA executable)\n'
        '3. Run an ensemble of SURFEX/Crocus simulations (OFFLINE executable) with an MPI parallelisation from '
        'the last assimilation date, until the next assimilaiton date (or the date of end simiulation).\n'
        'The difference with the execution of step 1 is that this time, each simuaiton member is initialised by'
        'specific initial conditions (PREP file) coming from step 2 (SODA analysis).\n'
        '--> Associated task : "offline_assim"\n'
    )

    parser.add_argument('-b', '--datebegin', type=str,
                        help="Date of the beginning of the simulation.")

    parser.add_argument('-e', '--dateend', type=str,
                        help="Date of the end of the simulation.")

    parser.add_argument("--vapp",
            help="Target application (ex: edelweiss)", type=str, required=True)

    parser.add_argument("--vconf",
            help="Target configuration", type=str, required=True)

    parser.add_argument("-c", "--conf",
            help="Path to the simulation's configuration file", type=str, required=True)

    parser.add_argument("-a", "--assimdates", nargs="+",
            help="List of assimilation dates", required=False, default=list())

    # Temporary argument for script debuging
    parser.add_argument("--keep_existing_prep", action='store_true', default=False,
            help="Do not remove existing PREP files to avoid waiting (DBUG mode only)", required=False)

    parser.add_argument("-g", "--geometry",
            help="Simulation's geometry", type=str, required=False)
    
    # Test configuration
    parser.add_argument("--test", action='store_true', default=False,
            help="Launch a test in fixed configuration (ignore all other command lines arguments)", required=False)
    

    args = parser.parse_args()

    # Add simulation date end to list of assimilation dates for last loop
    args.assimdates.append(args.dateend)

    return args


def fetch_prep_footprints(vapp: str, vconf: str, block: str, xpid: str, geometry: str, assimdate: str, nmembers: int):
    prep = vortex.input(
        kind="PREP",
        vapp=vapp,
        vconf=vconf,
        datevalidity=assimdate,
        experiment=xpid,
        geometry=geometry,
        member=[mb for mb in range(nmembers)],
        namebuild="flat@cen",
        block=block,
        model="surfex",
        namespace="vortex.cache.fr",
        nativefmt="netcdf",
        local="PREP.nc",
        now=False,
    )
    return prep


def fetch_and_clear_preps(
    vapp: str, vconf: str, block: str, xpid: str, geometry: str, assimdate: str, nmembers: int, keep_existing_prep=False
):
    prep_footprints = fetch_prep_footprints(
        vapp=vapp, vconf=vconf, block=block, xpid=xpid, geometry=geometry, assimdate=assimdate, nmembers=nmembers
    )
    if not keep_existing_prep:
        for fic in prep_footprints:
            fic.delete()


def wait_mandatory_input(
    vapp: str, vconf: str, block: str, xpid: str, geometry: str, assimdate: str, nmembers: int, walltime: Time
):
    launch = False
    start = Date.now()
    timer = Date.now()
    prep = fetch_prep_footprints(
        vapp=vapp, vconf=vconf, block=block, xpid=xpid, geometry=geometry, assimdate=assimdate, nmembers=nmembers
    )
    # if not args.keep_existing_prep:
    #     for fic in prep:
    #         fic.delete()
    time.sleep(1)
    while timer - start < walltime * 1.1:
        if all(fic.get() for fic in prep) and not launch:
            print("==================================================================")
            print(f"{block} PREP files present, launching the next simulation step.")
            print("==================================================================")
            launch = True
            return launch
        else:
            print(f"Waiting for {block} PREP files")
            time.sleep(10)
            timer = Date.now()
    # TODO : gérer proprement les "timeouts"
    print("==================================================================")
    print(f"{block} PREP files not present and walltime reached. Stopping exection.")
    print("==================================================================")
    return launch


def mkjob_command(jobname, taskname, conf, datebegin=None, dateend=None, date=None):
    """
    Build a valid mkjob command line.

    One of *date* or (*datebegin* and *dateend*) argument must be provided
    """
    base = f"mkjob -j name={jobname} task={taskname} profile=rd-belenos-mt package=drivers jobassistant=cen"
    # TODO : ajouter la période pour éviter d'avoir à mettre datebegin / dateend dans le fichier de conf
    if date is not None:
        dateinfo = f"date={date}"
    else:
        dateinfo = f"datebegin={datebegin} dateend={dateend}"

    confinfo = f"-c {conf}"

    cmd = f"{base} {dateinfo} {confinfo}"
    return cmd


def mkjob_list_commands(taskname, conf, njobs=17, mb0=0, datebegin=None, dateend=None, date=None):
    """
    Method to construct the actual list of job creation commands.

    One of *date* or (*datebegin* and *dateend*) argument must be provided

    Let's consider that we want to launch an execution of
    SURFEX with an MPI parallelisation for every FORCING file of an N
    members ensemble.
    We want all these jobs to share a common 'surfex_mpi' section in the
    configuration file.

    Naming the jobs 'surfex_mpi_mb1', 'surfex_mpi_mb2', ...,  'surfex_mpi_mbN'
    will lead the Vortex's job launcher to do this :
    - Get each job 'member' from the mbX extension : member=int(X)
    - put the associated value direcly in the job (variable RD_MEMBER in the
      template file, then interpreted as 'member' in the configuration
      dictionary)
    - rename all jobs 'surfex_mpi' so that they all use the same section of
      the configuration file
    """

    jobname = f"{taskname}_job"

    mkjob_list = []
    if njobs == 1:
        mkjob_list.append(
            mkjob_command(jobname=jobname, taskname=taskname, conf=conf, datebegin=datebegin, dateend=dateend, date=date)
        )
    else:
        for job_number in range(mb0, mb0 + njobs):
            mkjob_list.append(
                mkjob_command(
                    jobname=f"{jobname}_mb{str(job_number)}",
                    taskname=taskname,
                    conf=conf,
                    datebegin=datebegin,
                    dateend=dateend,
                    date=date,
                )
            )

    return mkjob_list


def main():

    args = parse_command_line()
    iniparser = GenericConfigParser(inifile=args.conf)
    nmembers = int(iniparser.get('DEFAULT', 'nmembers'))
    xpid = iniparser.get('DEFAULT', 'xpid')
    # walltime tells the method "wait_mandatory_input" how long it has to wait before crashing
    walltime = Time(iniparser.get('offline_openloop_job', 'time'))

    # It has to be called this way otherwise Vortex is currently not supporting it
    conf_filepath =  f"{os.environ['SNOWTOOLS_CEN']}/vortex_cen/{args.vapp}/{args.vconf}/conf/edelweiss_grandesrousses250m.ini"
    if os.path.exists(conf_filepath):
        os.remove(conf_filepath)
        os.symlink(args.conf, conf_filepath)

    if args.test:
        args.assimdates.insert(0,'2021110412')
        args.assimdates.insert(1,'2021110512')


    datebegin = args.datebegin
    first_run = True
    for date in args.assimdates:
        dateend = date

        # 1. Launch an ensemble of OFFLINE_MPI simulations
        if first_run:
            # This is the first run:
            # launch a set of offline_MPI tasks with a single PREP file as initial conditions
            # Clear existing PREPs
            fetch_and_clear_preps(
                vapp=args.vapp,
                vconf=args.vconf,
                block="offline",
                xpid=xpid,
                geometry=args.geometry,
                assimdate=date,
                nmembers=nmembers,
                keep_existing_prep=args.keep_existing_prep,
            )
            fetch_and_clear_preps(
                vapp=args.vapp,
                vconf=args.vconf,
                block="soda",
                xpid=xpid,
                geometry=args.geometry,
                assimdate=date,
                nmembers=nmembers,
                keep_existing_prep=args.keep_existing_prep,
            )
            offline = mkjob_list_commands(
                "offline_openloop", conf=args.conf, njobs=nmembers, datebegin=datebegin, dateend=dateend
            )
            first_run = False

        elif wait_mandatory_input(
            vapp=args.vapp,
            vconf=args.vconf,
            xpid=xpid,
            geometry=args.geometry,
            block="soda",
            assimdate=datebegin,
            nmembers=nmembers,
            walltime=walltime,
        ):
            # This is a run after an assimilation step:
            # Launch a set of offline_MPI tasks with an ensemble of PREP files as initial conditions
            offline = mkjob_list_commands(
                "offline_assim", conf=args.conf, njobs=nmembers, datebegin=datebegin, dateend=dateend
            )
            walltime = Time(iniparser.get("offline_assim_job", "time"))
            
        else:
            break

        for mkjob in offline:
            print("Run command: " + mkjob + "\n")
            callSystemOrDie(mkjob)

        # 2. Launch a SODA assimilation (except if end of simulation reached)
        if dateend != args.dateend and wait_mandatory_input(
            vapp=args.vapp,
            vconf=args.vconf,
            xpid=xpid,
            block="offline",
            geometry=args.geometry,
            assimdate=date,
            nmembers=nmembers,
            walltime=walltime,
        ):
            soda = mkjob_command(jobname="soda_job", conf=args.conf, taskname="soda", date=date)
            print("Run command: " + soda + "\n")
            callSystemOrDie(soda)
            walltime = Time(iniparser.get("soda_job", "time"))
            datebegin = date
        else:
            break


if __name__ == "__main__":
    main()
