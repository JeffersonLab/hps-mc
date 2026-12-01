"""! @package generators
Event generation tools."""

import os
import shutil
import glob
import gzip
import logging

from hpsmc.component import Component


class EventGenerator(Component):
    """! Event generator base class."""

    def __init__(self, name, command=None, **kwargs):
        Component.__init__(self, name, command=command, description='', **kwargs)

    def required_parameters(self):
        return ['nevents']

    def get_install_dir(self):
        if os.getenv("HPSMC_DIR") is None:
            raise Exception("HPSMC_DIR is not set!")
        return "{}/share/generators".format(os.getenv("HPSMC_DIR", None))


class EGS5(EventGenerator):
    """!
    Run the EGS5 event generator to produce a StdHep file.

    Required parameters are **seed**, **target_thickness**, **beam_energy**, **num_electrons** \n
    Optional parameters are: **bunches**, **bound_electrons**, **bound_target_z**, **bound_ekin_min**,
    **bound_debug**

    The bound_* parameters configure Moller scattering off bound target electrons in EGS5 programs
    that support it (moller_v5). They are written to bound.dat in the run directory:
    - **bound_electrons**: 1 to sample the struck electron from the shell-wise Compton profiles
      (impulse approximation), 0 for free electrons at rest as in moller_v4
    - **bound_target_z**: atomic number used to pick data/shellwise_Compton_profile/zNNN.dat (default 74)
    - **bound_ekin_min**: minimum kinetic energy of the Moller secondary in MeV for the correction (default 1.0)
    - **bound_debug**: number of corrected interactions written to bound_debug.txt (default 0)
    """

    def __init__(self, name='', **kwargs):
        ## \todo is this the number of bunches or the number of particles per bunch?
        self.bunches = 5e5
        ## target thickness in $\mu$m, \todo is this correct?
        self.target_thickness = None
        ## egs5 installation directory
        self.egs5_dir = None
        ## beam energy in MeV
        self.beam_energy = None
        ## number of electrons
        self.num_electrons = None
        ## Moller off bound electrons: 1 = on, 0 = off, None = program default (moller_v5: on)
        self.bound_electrons = None
        ## atomic number of the target for the Compton profiles
        self.bound_target_z = 74
        ## minimum kinetic energy [MeV] of the Moller secondary for the bound-electron correction
        self.bound_ekin_min = 1.0
        ## number of corrected interactions written to bound_debug.txt
        self.bound_debug = 0
        EventGenerator.__init__(self, name, "egs5_" + name, **kwargs)

    def get_install_dir(self):
        """! Get installation directory."""
        return EventGenerator.get_install_dir(self) + "/egs5"

    def setup(self):
        """! Setup of egs5 event generator."""
        EventGenerator.setup(self)

        if self.egs5_dir is None:
            self.egs5_dir = self.get_install_dir()
            self.logger.debug("Using EGS5 from install dir: " + self.egs5_dir)

        ## data directory
        self.egs5_data_dir = os.path.join(self.egs5_dir, "data")
        ## config directory
        self.egs5_config_dir = os.path.join(self.egs5_dir, "config")

        self.logger.debug("egs5_data_dir=%s" % self.egs5_data_dir)
        self.logger.debug("egs5_config_dir=%s" % self.egs5_config_dir)

        if os.path.exists("data"):
            os.unlink("data")
        os.symlink(self.egs5_data_dir, "data")

        if os.path.exists("pgs5job.pegs5inp"):
            os.unlink("pgs5job.pegs5inp")
        os.symlink(self.egs5_config_dir + "/src/esa.inp", "pgs5job.pegs5inp")

        # Set target thickness from job parameter or use the default from run parameters
        if self.target_thickness is not None:
            self.target_dz = self.target_thickness
            self.logger.debug("Target thickness set from job param: {}".format(self.target_dz))
        else:
            raise Exception("Target thickness not set!")

        ebeam = self.beam_energy
        electrons = int(self.num_electrons * self.bunches)

        # seed_data = "%d %f %f %d" % (self.seed, self.target_dz, ebeam, electrons)
        seed_data = " ".join(str(item) for item in [self.seed, self.target_dz, ebeam, electrons])
        self.logger.debug("Seed data (seed, target_dz, ebeam, electrons): {}".format(seed_data))
        seed_file = open("seed.dat", 'w')
        seed_file.write(seed_data)
        seed_file.close()

        # Bound-electron Moller settings (read by moller_v5; ignored by other programs)
        if os.path.exists("bound.dat"):
            os.unlink("bound.dat")
        if self.bound_electrons is not None:
            bound_items = [int(self.bound_electrons), int(self.bound_target_z),
                           float(self.bound_ekin_min), int(self.bound_debug)]
            bound_data = " ".join(str(item) for item in bound_items)
            self.logger.debug("Bound data (on, Z, ekin_min, ndebug): {}".format(bound_data))
            with open("bound.dat", 'w') as bound_file:
                bound_file.write(bound_data + "\n")

    def output_files(self):
        """! Generate output file name.
        @return moller.stdhep if name of generator contains moller; beam.stdhep else"""
        # Output file for Moller generation
        if 'moller' in self.name:
            return ['moller.stdhep']
        # Output file for beam generation
        return ['beam.stdhep']

    def execute(self, log_out, log_err):
        """! Execute event generator.
        @param log_out  name of log file for output
        @param log_err  name of log file for error
        """
        EventGenerator.execute(self, log_out, log_err)
        if 'moller' not in self.name:
            src = os.path.join(self.rundir, 'brems.stdhep')
            dest = os.path.join(self.rundir, self.output_files()[0])
            self.logger.debug("Copying '%s' to '%s'" % (src, dest))
            shutil.copy(src, dest)

    def required_parameters(self):
        """!
        Return required parameters.

        Required parameters are **seed**, **target_thickness**, **beam_energy**, **num_electrons**
        """
        return ['seed', 'target_thickness', 'beam_energy', 'num_electrons']

    def optional_parameters(self):
        """!
        Return optional parameters.

        Optional parameters are: **bunches**, **bound_electrons**, **bound_target_z**, **bound_ekin_min**,
        **bound_debug**
        """
        return ['bunches', 'bound_electrons', 'bound_target_z', 'bound_ekin_min', 'bound_debug']

    # def required_config(self):
    #    return ['egs5_dir']


class StdHepConverter(EGS5):
    """! Target processing and conversion of LHE files to StdHep using EGS5."""

    def __init__(self, name="lhe_v1", **kwargs):
        EGS5.__init__(self, name, **kwargs)

        if self.name not in ["lhe_v1", "lhe_rad", "lhe_prompt", "lhe_uniform", "lhe_exponential"]:
            raise Exception("The name '%s' is not valid for StdHepConverter tools." % self.name)

    def config(self, parser):
        EGS5.config(self, parser)

    def setup(self):
        """! Setup egs5 generator.
        Throws exception if input LHE file is missing."""
        EGS5.setup(self)
        if not len(self.inputs):
            raise Exception("Missing required input LHE file.")

    def execute(self, log_out, log_err):
        """! Execute converter.
        Calls egs5 generator.

        @param log_out  name of log file for output
        @param log_err  name of log file for error
        @return egs5 error code
        """
        input_file = self.inputs[0]
        base, ext = os.path.splitext(input_file)
        if ext == ".lhe":
            os.symlink(input_file, "egs5job.inp")
        elif ext == ".gz":
            with open("egs5job.inp", 'wb') as outfile:
                with gzip.open(self.inputs[0], 'rb') as infile:
                    outfile.write(infile.read())
        else:
            raise Exception('Input file has an unknown extension: %s' % input_file)
        return EGS5.execute(self, log_out, log_err)

    def output_files(self):
        """! Converts *.lhe.gz and *.lhe to *.stdhep files."""
        return [self.input_files()[0].replace(".lhe.gz", ".stdhep").replace(".lhe", ".stdhep")]


class MG(EventGenerator):
    """!
    Abstract class for MadGraph generators.

    Required parameters are: **nevents**, **run_params** \n
    Optional parameters are: **seed**, **param_card**, **apmass**, **map**, **mpid**, **mrhod**
    """

    def __init__(self, name, **kwargs):

        ## Install dir or user config will be used for this.
        self.madgraph_dir = None

        ## Default name of param card
        self.param_card = "param_card.dat"

        # Extra parameters for param card:
        # map = mass of the A-prime
        # mpid = mass of the dark pion
        # mrhod = mass of the dark rho
        ## A-prime mass \note map and Map are also A' masses
        self.apmass = None
        ## A-prime mass \note apmass and Map are also A' masses
        self.map = None
        ## A-prime mass \note apmass and map are also A' masses
        self.Map = None
        ## dark pion mass
        self.mpid = None
        ## dark rho mass
        self.mrhod = None
        ## average dark fermion mass when running idm
        self.mchi = None
        ## difference between dark fermion masses when running idm
        self.dmchi = None
        ## optional dict of run card parameters to override, e.g. {"mmll": 0.2, "mmllmax": 0.3}
        self.run_card_overrides = None

        if 'event_types' in kwargs:
            ## event types: weighted or unweighted
            self.event_types = kwargs['event_types']
        else:
            self.event_types = ['unweighted', 'weighted']

        EventGenerator.__init__(self, name, **kwargs)

    def output_files(self):
        """! Generate output file name."""
        o = []
        if 'unweighted' in self.event_types:
            o.append(self.name + "_unweighted_events.lhe.gz")
        if 'weighted' in self.event_types:
            o.append(self.name + "_events.lhe.gz")
        return o

    def set_parameters(self, params):
        """! Set parameters."""
        Component.set_parameters(self, params)
        self.run_card = "run_card_" + self.run_params + ".dat"
        self.logger.debug("Set run card to '%s'" % self.run_card)

    def required_parameters(self):
        """!
        Return required parameters.

        Required parameters are: **nevents**, **run_params**
        """
        return ['nevents', 'run_params']

    def optional_parameters(self):
        """!
        Return optional parameters.

        Optional parameters are: **seed**, **param_card**, **apmass**, **map**, **mpid**, **mrhod**, **Map**, **mchi**, **dmchi**,
        **run_card_overrides**
        """
        return ['seed', 'param_card', 'apmass', 'map', 'mpid', 'mrhod', 'Map', 'mchi', 'dmchi', 'run_card_overrides']

    # def required_config(self):
    #    return ['madgraph_dir']

    def make_run_card(self, run_card):
        """! Make run card."""
        ## \todo explain what run card is
        self.logger.info("Making run card '%s' with nevents=%d, seed=%d" % (run_card, self.nevents, self.seed))

        with open(run_card, 'r') as cardin:
            data = cardin.readlines()

        for i in range(0, len(data)):
            if "= nevents" in data[i]:
                self.logger.debug("Setting nevents=%d in run card" % self.nevents)
                data[i] = " " + str(self.nevents) + " = nevents ! Number of unweighted events requested" + '\n'
            if "= iseed" in data[i]:
                self.logger.debug("Setting seed=%d in run card" % self.seed)
                data[i] = " " + str(self.seed) + " = iseed   ! rnd seed (0=assigned automatically=default))" + '\n'

        if self.run_card_overrides:
            self.apply_run_card_overrides(data, self.run_card_overrides)

        with open(run_card, 'w') as cardout:
            cardout.writelines(data)

    def apply_run_card_overrides(self, data, overrides):
        """! Override values of existing run card parameters in place.

        Lines have the form 'value = name ! comment'. Only parameters already present
        in the run card can be overridden; an unknown name raises an exception so that
        a typo cannot silently leave a cut unset.

        @param data       list of run card lines (modified in place)
        @param overrides  dict of parameter name -> new value
        """
        for name, value in overrides.items():
            found = False
            for i in range(0, len(data)):
                line = data[i]
                if line.lstrip().startswith('#') or '=' not in line:
                    continue
                lhs, rhs = line.split('=', 1)
                card_name = rhs.split('!')[0].split('#')[0].strip()
                if card_name.lower() != name.lower():
                    continue
                # keep the trailing comment, which starts with '!' or '#' depending on the MG version
                body = rhs.split('!')[0].split('#')[0]
                comment = rhs[len(body):].rstrip('\n')
                data[i] = " %s = %s %s" % (value, card_name, comment) + '\n'
                self.logger.info("Run card override: %s = %s" % (card_name, value))
                found = True
            if not found:
                raise Exception("Run card override '%s' not found in run card '%s'" % (name, self.run_card))

    def make_param_card(self, param_card):
        """! Make parameter card."""
        ## \todo explain what param card is
        self.logger.debug("Making param card '%s'" % param_card)

        with open(param_card, 'r') as paramin:
            data = paramin.readlines()

        for i in range(0, len(data)):
            if "APMASS" in data[i] and self.apmass is not None:
                data[i] = "       622     %.7fe-03   # APMASS" % (self.apmass) + '\n'
                self.logger.debug("APMASS in param card set to %d" % self.apmass)
            if "MAp" in data[i] and "622" in data[i] and self.apmass is not None:
                data[i] = "  622 %.7fe-03 # MAp" % (self.apmass) + '\n'
            if "map" in data[i] and self.map is not None:
                data[i] = "      622 %.7fe-03 # map" % (self.map) + '\n'
            if "mpid" in data[i] and self.mpid is not None:
                data[i] = "      624 %.7fe-03 # mpid" % (self.mpid) + '\n'
            if "mrhod" in data[i] and self.mrhod is not None:
                data[i] = "      625 %.7fe-03 # mrhod" % (self.mrhod) + '\n'
            if "Map" in data[i] and "ap :" not in data[i] and self.Map is not None:
                data[i] = "    1 %.7e # Map\n" % (self.Map/1000)
            if "Mchi" in data[i] and "dMchi" not in data[i] and self.mchi is not None:
                data[i] = "    1 %.7e # Mchi\n" % (self.mchi/1000)
            if "dMchi" in data[i] and "Mchi/2" not in data[i] and self.dmchi is not None:
                data[i] = "    2 %.7e # dMchi" % (self.dmchi/1000)

        with open(param_card, 'w') as paramout:
            paramout.writelines(data)

    def cmd_args(self):
        """! Return command arguments."""
        return ["0", self.name]

    def execute(self, log_out, log_err):
        """! Execute MadGraph generator.
        @param log_out  name of log file for output
        @param log_err  name of log file for error
        @return  error code
        """
        os.chdir(os.path.dirname(self.command))
        # need python3.7 for MG5, but s3df only has python3.6 for now; python2 works though
        # if "WAB" in self.name:
        #     self.command = "python2 " + self.command
        self.logger.debug("Executing '%s' from '%s'" % (self.name, os.getcwd()))
        return Component.execute(self, log_out, log_err)

    def setup(self):
        """! Setup event generator."""
        EventGenerator.setup(self)

        if self.madgraph_dir is None:
            self.madgraph_dir = self.get_install_dir()
            self.logger.debug("Using Madgraph from install dir: " + self.madgraph_dir)

        if self.name == 'ap' and self.apmass is None:
            raise Exception("Missing apmass param for AP generation.")


class MG4(MG):
    """! Run the MadGraph 4 event generator."""

    ## \todo Put this information into a method in the MG superclass.
    dir_map = {"BH": "BH/MG_mini_BH/apBH",
               "RAD": "RAD/MG_mini_Rad/apRad",
               "TM": "TM/MG_mini/ap",
               "ap": "ap/MG_mini/ap",
               "trigg": "trigg/MG_mini_Trigg/apTri",
               "tritrig": "tritrig/MG_mini_Tri_W/apTri",
               "wab": "wab/MG_mini_WAB/AP_6W_XSec2_HallB"}

    def __init__(self, name='ap', **kwargs):

        MG.__init__(self, name, **kwargs)

        if self.name not in MG4.dir_map:
            raise Exception("The name '%s' is not valid for MG4." % self.name)

    def get_install_dir(self):
        """! Get installation directory of MadGraph4."""
        return EventGenerator.get_install_dir(self) + "/madgraph4/src"

    def setup(self):
        """! Setup MadGraph4 generator."""
        MG.setup(self)

        proc_dirs = MG4.dir_map[self.name].split(os.sep)
        src = os.path.join(self.madgraph_dir, proc_dirs[0], proc_dirs[1])
        dest = proc_dirs[1]
        self.logger.debug("Copying '%s' to '%s'" % (src, dest))
        shutil.copytree(src, dest, symlinks=True)

        self.event_dir = os.path.join(self.rundir, proc_dirs[1], proc_dirs[2], "Events")
        if not os.path.isdir(self.event_dir):
            os.makedirs(self.event_dir)

        self.command = os.path.join(os.getcwd(), proc_dirs[1], proc_dirs[2], "bin", "generate_events")
        self.logger.debug("Command set to '%s'" % self.command)

        run_card_src = os.path.join(self.madgraph_dir, proc_dirs[0], self.run_card)
        run_card_dest = os.path.join(self.rundir, proc_dirs[1], proc_dirs[2], "Cards", "run_card.dat")
        self.logger.debug("Copying run card from '%s' to '%s'" % (run_card_src, run_card_dest))
        shutil.copyfile(run_card_src, run_card_dest)

        self.make_run_card(run_card_dest)

        param_card_src = os.path.join(self.madgraph_dir, proc_dirs[0], self.param_card)
        param_card_dest = os.path.join(self.rundir, proc_dirs[1], proc_dirs[2], "Cards", "param_card.dat")
        self.logger.debug("Copying param card from '%s' to '%s'" % (param_card_src, param_card_dest))
        shutil.copyfile(param_card_src, param_card_dest)

        self.make_param_card(param_card_dest)

    def execute(self, log_out, log_err):
        """! Execute MadGraph4 generator.
        @param log_out  name of log file for output
        @param log_err  name of log file for error
        @return  error code
        """
        returncode = MG.execute(self, log_out, log_err)
        lhe_files = glob.glob(os.path.join(self.event_dir, "*.lhe.gz"))
        for f in lhe_files:
            dest = os.path.join(self.rundir, os.path.basename(f))
            self.logger.debug("Copying '%s' to '%s'" % (f, dest))
            shutil.copy(f, dest)
        os.chdir(self.rundir)
        return returncode


class MG5(MG):
    """! Run the MadGraph 5 event generator."""

    ## \todo: Put this information into a method in the MG superclass.
    dir_map = {"BH": "BH",
               "RAD": "RAD",
               "tritrig": "tritrig",
               "muon": "muon_trident_bkg",
               "simp": "simp",
               "simp-3body": "simp-3body",
               "idm": "idm",
               "WAB": "WAB",
               "ap": "ap"
               }

    def __init__(self, name='tritrig', **kwargs):

        MG.__init__(self, name, **kwargs)

        if self.name not in MG5.dir_map:
            raise Exception("The name '%s' is not valid for MG5." % self.name)

    def get_install_dir(self):
        """! Get installation directory of MadGraph5."""
        return EventGenerator.get_install_dir(self) + "/madgraph5/src"

    def setup(self):
        """! Setup MadGraph5 generator."""
        MG.setup(self)

        self.proc_dir = MG5.dir_map[self.name]
        self.event_dir = os.path.join(self.rundir, self.proc_dir, "Events", self.proc_dir)

        src = os.path.join(self.madgraph_dir, self.proc_dir)
        dest = os.path.join(self.rundir, self.proc_dir)
        self.logger.debug("Copying '%s' to '%s'" % (src, dest))
        shutil.copytree(src, dest, symlinks=True)
        # MadEvent needs <proc>/Events and <proc>/HTML, which git does not keep when empty (e.g. WAB)
        for subdir in ("Events", "HTML"):
            os.makedirs(os.path.join(dest, subdir), exist_ok=True)

        ## \todo FIXME: This doesn't seem to work as generate_events doesn't read the input config.
        """
        input_dir = os.path.join(self.madgraph_dir, "input")
        dest_input_dir = os.path.join(self.rundir, self.proc_dir, "input")
        self.logger.info("Copying '%s' to '%s'" % (input_dir, dest_input_dir))
        shutil.copytree(input_dir, dest_input_dir)
        """

        self.command = os.path.join(dest, "bin", "generate_events")
        self.logger.debug("Command set to '%s'" % self.command)

        run_card_src = os.path.join(src, "Cards", self.run_card)
        run_card_dest = os.path.join(dest, "Cards", "run_card.dat")
        self.logger.debug("Copying run card from '%s' to '%s'" % (run_card_src, run_card_dest))
        shutil.copyfile(run_card_src, run_card_dest)

        self.make_run_card(run_card_dest)

        param_card_src = os.path.join(src, "Cards", self.param_card)
        param_card_dest = os.path.join(dest, "Cards", "param_card.dat")
        self.logger.debug("Copying param card from '%s' to '%s'" % (param_card_src, param_card_dest))
        shutil.copyfile(param_card_src, param_card_dest)

        self.make_param_card(param_card_dest)

    def execute(self, log_out, log_err):
        """! Execute MadGraph5 generator.
        @param log_out  name of log file for output
        @param log_err  name of log file for error
        @return  error code
        """
        os.chdir(os.path.dirname(self.command))
        # need python3.7 for MG5, but s3df only has python3.6 for now; python2 works though
        if "WAB" in self.name or "ap" in self.name:
            self.command = "python2 " + self.command
        # elif "muon" in self.name:
        #     self.command = "python3.8 " + self.command
        self.logger.debug("Executing '%s' from '%s'" % (self.name, os.getcwd()))
        returncode = Component.execute(self, log_out, log_err)

        # returncode = MG.execute(self, log_out, log_err)
        lhe_files = glob.glob(os.path.join(self.event_dir, "*.lhe.gz"))
        for f in lhe_files:
            dest = os.path.join(self.rundir, '%s_%s' % (self.name, os.path.basename(f)))
            self.logger.debug("Copying '%s' to '%s'" % (f, dest))
            shutil.copy(f, dest)
        os.chdir(self.rundir)
        return returncode
