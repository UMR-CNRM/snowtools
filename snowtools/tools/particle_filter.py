import abc
import glob
import logging
import os
import shutil
from collections.abc import Callable
from dataclasses import dataclass

import netCDF4
import numpy as np
import pandas as pd
import xarray as xr
from bronx.stdtypes.date import Date
from numpy.random import PCG64, Generator

logger = logging.getLogger("logger")
logging.basicConfig(level=logging.INFO)


class ParticleFilterError(Exception):
    pass


class AssimilationProblemError(Exception):
    pass


@dataclass
class StateVector:
    values: np.ndarray

    @property
    def n_points(self):
        return len(self.values)


@dataclass
class Ensemble:
    members: list[StateVector]

    @property
    def n_member(self):
        return len(self.members)

    @property
    def n_points(self):
        return self.members[0].n_points

    def as_array(self) -> np.ndarray:
        return np.array([member.values for member in self.members])


def dickinson(sd: np.ndarray | xr.DataArray, b: float = 1.22, a: float = 0.11) -> np.ndarray | xr.DataArray:
    return np.minimum(1, (b * sd) / (sd + a))


def compute_snow_thickness_mass_from_prep(prep_ds: xr.Dataset) -> float:
    # Merci Bastien
    # Thickness != depth
    # To obtain depth (output on PRO), need to divide by the cosinus of the slope

    thickness_layers = []
    mass_layers = []

    for i in range(1, 51):  # Boucle sur les 50 couches
        wsn_var = f"WSN_VEG{i}"  # Masse en kg/m2
        rsn_var = f"RSN_VEG{i}"  # Masse volumique en kg/m3

        if wsn_var in prep_ds and rsn_var in prep_ds:
            thickness_layers.extend(prep_ds[wsn_var].values / prep_ds[rsn_var].values)
            mass_layers.extend(prep_ds[wsn_var].values)
        else:
            raise ValueError(f"Variables {wsn_var} ou {rsn_var} manquantes dans le fichier NetCDF")

    total_thickness = np.nansum(thickness_layers, axis=0)
    total_mass = np.nansum(mass_layers, axis=0)

    x_coords = np.unique(prep_ds.data_vars["XX"].values)
    y_coords = np.unique(prep_ds.data_vars["XY"].values)
    new_shape = (len(y_coords), len(x_coords))
    total_thickness_da = xr.DataArray(np.reshape(total_thickness, new_shape), coords={"y": y_coords, "x": x_coords})
    total_mass_da = xr.DataArray(np.reshape(total_mass, new_shape), coords={"y": y_coords, "x": x_coords})
    out_dataset = xr.Dataset({"snow_thickness": total_thickness_da, "swe": total_mass_da})
    out_dataset = out_dataset.reindex(y=total_thickness_da.coords["y"].sortby("y", ascending=False))

    return out_dataset


@dataclass
class AssimilationProblem:
    state: StateVector | Ensemble
    observation: np.ndarray
    observation_operator: Callable
    prior_covariance_matrix: np.ndarray | None = None
    observation_error_covariance_matrix: np.ndarray | None = None
    inverse_prior_covariance_matrix: np.ndarray | None = None
    inverse_observation_error_covariance_matrix: np.ndarray | None = None

    @property
    def ensemble(self):
        if isinstance(self.state, StateVector):
            raise AssimilationProblemError("Use ensemble attribute only for ensemble assimilation methods.")
        return self.state


def point_particle_filter(y: np.ndarray, y_hat: np.ndarray, inv_R_trace: np.ndarray) -> np.ndarray:
    """Vectorized particle filtering separate for each variable
    y given in an array of shape (n_particles, n_points)
    R is supposed diagonal so we only use its trace here (n_points,)"""
    innovation = y - y_hat
    likelihood = np.exp(-1 / 2 * (innovation * inv_R_trace * innovation))
    evidence = np.sum(likelihood, axis=0)
    new_weights = likelihood / evidence
    return new_weights


def effective_sample_size(weights: np.ndarray):
    return 1 / np.sum(weights**2, axis=0)


def reorder_1d_array(resampling_duplication_point: np.ndarray) -> np.ndarray:
    unique_values, counts = np.unique(resampling_duplication_point, return_counts=True)
    reordered_array = np.zeros_like(resampling_duplication_point)
    reordered_array[unique_values - 1] = unique_values
    leftovers = np.repeat(unique_values[counts > 1], counts[counts > 1] - 1)
    reordered_array[reordered_array != np.arange(1, len(reordered_array) + 1)] = leftovers
    return reordered_array


def reorder_duplicated_particles(resampling_duplication_table: np.ndarray) -> np.ndarray:
    return np.apply_along_axis(reorder_1d_array, 1, resampling_duplication_table)


def kitagawa_resampling(weights: np.ndarray, reorder: bool = True) -> np.ndarray:
    """Vectorized Kiatagawa et al. 1996 resampling algorithm"""
    random_generator = Generator(PCG64())
    n_members = weights.shape[0]
    random_draw_init = random_generator.uniform(size=(weights.shape[1], 1)) / n_members
    random_draw = random_draw_init[None, :] + np.arange(start=0, step=1 / n_members, stop=1)
    random_draw = random_draw[0]  # stray dimension
    bin_low = np.zeros_like(random_draw)
    bin_low[:, 1:] = np.cumsum(weights.T[:, :-1], axis=1)
    bin_low = np.expand_dims(bin_low, axis=1)
    bin_high = np.expand_dims(np.cumsum(weights.T, axis=1), axis=1)
    random_draw_expanded = np.expand_dims(random_draw, axis=2)
    duplication_table = (random_draw_expanded > bin_low) * (random_draw_expanded < bin_high)
    n_duplicated_particles = np.argmax(duplication_table, axis=2) + 1
    if reorder:
        n_duplicated_particles = reorder_duplicated_particles(n_duplicated_particles)
    return n_duplicated_particles  # particle to duplicate vector


class ParticleFilter:
    """Abstract Particle filter"""

    def __init__(self, assimilation_problem: AssimilationProblem, resampling_algorithm: str):
        self.assimilation_problem = assimilation_problem
        self.resampling_algorithm = resampling_algorithm
        self.weights = np.ones((self.assimilation_problem.ensemble.n_member, self.assimilation_problem.ensemble.n_points))

    @property
    def particles(self):
        return self.assimilation_problem.ensemble.as_array()

    @abc.abstractmethod
    def update_weights(self):
        pass

    def update(self):
        self.update_weights()
        return self.resampling()

    def resampling(self) -> np.ndarray:
        no_resample_mask = (
            np.all(np.isclose(self.weights, 1 / self.assimilation_problem.ensemble.n_member, rtol=1e-5), axis=0)
        ) + (np.all(np.isnan(self.weights), axis=0))
        algorithm_dict = {"kitagawa": kitagawa_resampling}
        duplicated_particles = np.array(
            [
                np.arange(1, self.assimilation_problem.ensemble.n_member + 1)
                for i in range(self.assimilation_problem.ensemble.n_points)
            ]
        )
        duplicated_particles[~no_resample_mask] = algorithm_dict[self.resampling_algorithm](self.weights[:, ~no_resample_mask])
        return duplicated_particles


class PointParticleFilter(ParticleFilter):
    def __init__(self, assimilation_problem: AssimilationProblem, inflation: bool = False, min_n_eff: int = 8):
        super().__init__(assimilation_problem, resampling_algorithm="kitagawa")
        self.inflation = inflation
        self.min_n_eff = min_n_eff
        self.alpha = np.ones((self.assimilation_problem.ensemble.n_member, self.assimilation_problem.ensemble.n_points))

    def inflate_discrete(
        self,
        old_weights: np.ndarray,
        old_alpha: np.ndarray | None = None,
        inflation_step: float = 0.01,
        min_alpha: float = 0.1,
    ):
        y = self.assimilation_problem.observation
        y_hat = self.assimilation_problem.observation_operator(self.particles)

        inv_R_trace = np.diag(self.assimilation_problem.inverse_observation_error_covariance_matrix)
        if old_alpha is None:
            alpha = np.ones_like(inv_R_trace)
        else:
            alpha = old_alpha
        old_n_eff = effective_sample_size(old_weights)
        degenerated_mask = old_n_eff < self.min_n_eff

        iterations = 1
        n_eff = old_n_eff
        weights = old_weights
        alpha[degenerated_mask] -= inflation_step
        logger.info("Enter inflation loop")

        while np.sum(degenerated_mask) > 0 and np.min(alpha) > min_alpha:
            logger.info(
                f"Iteration no. {iterations},"
                f"degenerated points {np.sum(degenerated_mask)},"
                f"alpha={np.min(alpha):.1f},"
                f"R multiplication factor= {1 / np.min(alpha):.1f}"
            )

            new_weights = point_particle_filter(
                y=y[degenerated_mask],
                y_hat=y_hat[:, degenerated_mask],
                inv_R_trace=inv_R_trace[degenerated_mask] * alpha[degenerated_mask],
            )
            weights[:, degenerated_mask] = new_weights
            n_eff[degenerated_mask] = effective_sample_size(weights=new_weights)
            degenerated_mask = n_eff < self.min_n_eff
            iterations += 1
            alpha[degenerated_mask] -= inflation_step
        new_weights = point_particle_filter(
            y=y[degenerated_mask],
            y_hat=y_hat[:, degenerated_mask],
            inv_R_trace=inv_R_trace[degenerated_mask] * alpha[degenerated_mask],
        )
        weights[:, degenerated_mask] = new_weights

        return weights, alpha

    def inflate_secant(self, old_weights, old_alpha=None, tol: float = 1e-4):
        """AI generated code
        Secant algorithm to compute optimal alpha emulating MODE_PF::INFLATE: in SODA
        per-point secant with bisection fallback, stopped at |Neff - min_n_eff| < tol."""
        y = self.assimilation_problem.observation
        y_hat = self.assimilation_problem.observation_operator(self.particles)
        inv_R_trace = np.diag(self.assimilation_problem.inverse_observation_error_covariance_matrix)

        if old_alpha is None:
            alpha = np.ones_like(inv_R_trace)
        else:
            alpha = old_alpha.copy()
        weights = old_weights.copy()

        neff = effective_sample_size(weights)
        mask = np.isfinite(neff) & (neff < self.min_n_eff)  # frozen for the whole solve
        if not np.any(mask):
            return weights, alpha

        y_m, y_hat_m, inv_m = y[mask], y_hat[:, mask], inv_R_trace[mask]
        x0 = alpha[mask].copy()
        f0 = neff[mask] - self.min_n_eff  # < 0 (that's why they're in mask)
        x1 = 1e-7 * x0
        w1 = point_particle_filter(y=y_m, y_hat=y_hat_m, inv_R_trace=inv_m * x1)
        f1 = effective_sample_size(w1) - self.min_n_eff  # evaluated AT x1, > 0

        xlo, xhi = x1.copy(), x0.copy()  # bracket: f > 0 below, f < 0 above
        done = np.zeros(mask.sum(), bool)
        a_sol = x0.copy()  # alpha at the hit iterate, per point
        w_sol = weights[:, mask]  # weights at the hit iterate, per point
        with np.errstate(all="ignore"):
            for it in range(1000):
                logger.info(f"Inflation secant algorithm, iteration {it}, degenarated points {mask.sum() - done.sum()}")
                # secant step, bisection fallback (rtsafe, as in INFLATE)
                denom = f1 - f0
                x2 = x1 - f1 * (x1 - x0) / np.where(denom == 0, 1.0, denom)
                x2 = np.where((denom == 0) | (x2 <= xlo) | (x2 >= xhi), 0.5 * (xlo + xhi), x2)
                w2 = point_particle_filter(y=y_m, y_hat=y_hat_m, inv_R_trace=inv_m * x2)
                f2 = effective_sample_size(w2) - self.min_n_eff  # signed
                hit = np.abs(f2) < tol
                fresh = hit & ~done
                a_sol = np.where(fresh, x2, a_sol)
                w_sol = np.where(fresh[None, :], w2, w_sol)
                done |= hit
                xlo = np.where(f2 > 0, x2, xlo)
                xhi = np.where(f2 <= 0, x2, xhi)
                x0, f0 = np.where(done, x0, x1), np.where(done, f0, f1)
                x1, f1 = np.where(done, x1, x2), np.where(done, f1, f2)
                if done.all():
                    break

        weights[:, mask] = w_sol
        alpha[mask] = a_sol
        return weights, alpha

    def update_weights(self) -> np.ndarray:
        y = self.assimilation_problem.observation
        y_hat = self.assimilation_problem.observation_operator(self.particles)
        inv_R_trace = np.diag(self.assimilation_problem.inverse_observation_error_covariance_matrix)
        new_weights = point_particle_filter(y=y, y_hat=y_hat, inv_R_trace=inv_R_trace)
        n_eff = effective_sample_size(weights=new_weights)
        if np.any(n_eff < self.min_n_eff) and not self.inflation:
            new_weights[:, n_eff < self.min_n_eff] = 1 / self.assimilation_problem.ensemble.n_member
        elif np.any(n_eff < self.min_n_eff) and self.inflation:
            new_weights, alpha = self.inflate_secant(new_weights, old_alpha=np.ones_like(inv_R_trace), tol=1e-4)
            self.alpha = alpha
        self.weights = new_weights


@dataclass
class EdelweissParticleFilterConfig:
    inflation: bool = True
    min_n_eff: int = 8
    observation_uncertainty: str = "constant"
    sigma_const: float | None = 0.15

    def __post_init__(self):
        self.check_observation_uncertainty_inputs()

    def check_observation_uncertainty_inputs(self):
        if self.observation_uncertainty not in ("constant", "variable"):
            raise ParticleFilterError(
                f"Observation uncertainty should be either constant or variable. User input: {self.observation_uncertainty}"
            )


class EdelweissParticleFilter(PointParticleFilter):
    def __init__(self, assim_date: Date, config: EdelweissParticleFilterConfig):
        self.assim_date = assim_date
        self.config = config
        snow_thickness = self.read_preps()
        snow_thickness_ensemble = Ensemble(
            members=[StateVector(snow_thickness.sel(member=i).values) for i in range(snow_thickness.sizes["member"])]
        )
        observation = self.read_observation()
        inv_R = self.get_inverse_error_covariance_matrix()
        logger.info("Create particle filter object")
        assimilation_problem = AssimilationProblem(
            state=snow_thickness_ensemble,
            observation=observation.values,
            observation_operator=dickinson,
            inverse_observation_error_covariance_matrix=inv_R,
        )
        super().__init__(
            assimilation_problem,
            inflation=self.config.inflation,
            min_n_eff=self.config.min_n_eff,
        )

    @property
    def vars_to_copy(self) -> list[str]:
        # In SODA only prognostic variables are copied in the function PUT_ALL_VAR_PF
        # Here we copy all variables of the background because I don't understand what variables are copied in PUT_ALL_VAR_PF
        # The advantage is that we will not need to update the variables to copy list every time Crocus changes
        # The disdvantage is likely more computational time
        # The code is designed to support any list of variables, just change it here
        return list(self.backround_preps.data_vars)

    def list_prep_files(self) -> list[str]:
        return sorted(glob.glob(f"mb*/background/PREP_{self.assim_date.ymdh}.nc"))

    def read_preps(self) -> xr.DataArray:
        logger.info("Read PREPs")
        prep_files = self.list_prep_files()
        background_preps = xr.concat([xr.open_dataset(prep_file) for prep_file in prep_files], dim="member")

        snow_thickness = (
            background_preps.groupby("member").map(compute_snow_thickness_mass_from_prep).data_vars["snow_thickness"]
        )
        snow_thickness = snow_thickness.reindex(
            y=snow_thickness.coords["y"].sortby("y"), x=snow_thickness.coords["x"].sortby("x")
        )
        snow_thickness = snow_thickness.stack(n_point=("y", "x"))

        self.backround_preps = background_preps
        return snow_thickness

    def read_observation(self, var_name: str = "SCF") -> xr.DataArray:
        obs_filename = f"./OBSERVATIONS_{self.assim_date.ymdHh}.nc"
        logger.info(f"Read observation: {var_name}")
        observation = xr.open_dataset(obs_filename)
        # If observation is empty, fail with a nice message
        if observation.data_vars[var_name].count() == 0:
            raise ParticleFilterError(f"Observation for variable {var_name} is empty. Assimilation not possible.")
        observation = observation.rename({"xx": "x", "yy": "y"}).stack(n_point=("y", "x")).data_vars[var_name]
        return observation

    @staticmethod
    def constant_inverse_covariance_matrix(n_points: int, sigma_const: float) -> np.ndarray:
        logger.info("Set observation error")
        inv_R = 1 / sigma_const**2 * np.eye(n_points)
        return inv_R

    def get_inverse_error_covariance_matrix(self):
        if self.config.observation_uncertainty == "constant":
            inv_R = EdelweissParticleFilter.constant_inverse_covariance_matrix(
                n_points=self.backround_preps.sizes["Number_of_points"], sigma_const=self.config.sigma_const
            )
        elif self.config.observation_uncertainty == "variable":
            sigma_obs = self.read_observation(var_name="UNC")
            inv_R = np.diag(1 / sigma_obs.values**2)
        return inv_R

    def reindex_preps(self, duplicated_particles: np.ndarray) -> xr.DataArray:
        logger.info("Reindex PREP files to obtain analysis ensemble")
        # 1. Create an indexing Data Array for xarray slicing
        duplicated_particles_data_array = xr.DataArray((duplicated_particles - 1).T, dims=("member", "Number_of_points"))
        duplicated_particles_data_array = duplicated_particles_data_array.assign_coords(
            {
                "member": self.backround_preps.coords["member"],
                "Number_of_points": self.backround_preps.coords["Number_of_points"],
            }
        )
        # 2. Slice to the analysis points only
        unchanged_points_mask = np.all(duplicated_particles == np.arange(1, self.backround_preps.sizes["member"] + 1), axis=1)
        idxs_analysis = np.where(~unchanged_points_mask)[0]
        indexer_sub = duplicated_particles_data_array.sel(Number_of_points=idxs_analysis)

        # 3. Reindex analysis data on a subset of data variables (vars_to_copy)

        analysis_preps = self.backround_preps.copy(deep=False)  # shallow copy; non-prog vars are views
        for dv in self.vars_to_copy:
            if "member" and "Number_of_points" in self.backround_preps[dv].dims:
                # Pointwise reindex only the analysis points
                analysis_preps[dv].loc[{"Number_of_points": idxs_analysis}] = self.backround_preps[dv].sel(
                    Number_of_points=idxs_analysis,
                    member=indexer_sub,
                )
        return analysis_preps

    def export_analysis_preps(self, analysis_preps: xr.Dataset):
        # 4. Export to file
        logger.info("Export analysis PREP files")
        for mb in range(self.assimilation_problem.ensemble.n_member):
            out_file_path = f"mb{mb:04d}/analysis/PREP_{self.assim_date.ymdh}.nc"
            os.makedirs(f"mb{mb:04d}/analysis", exist_ok=True)
            analysis_preps.sel(member=mb).to_netcdf(out_file_path)

    def run(self):
        # Run the filter: new weights and resmple particles
        logger.info("Update weights")

        super().update_weights()
        # print(self.weights)
        # print(pd.DataFrame(self.weights))
        duplicated_particles = self.resampling()

        # Create analysis initial conditions for OFFLINE
        analysis_preps = self.reindex_preps(duplicated_particles=duplicated_particles)
        self.export_analysis_preps(analysis_preps=analysis_preps)

        # Diagnostics
        logger.info("Export diagnostics")
        pd.DataFrame(duplicated_particles).to_csv("PART", header=False, index=False)
        pd.DataFrame(self.weights.T).to_csv("WEIGHTS", header=False, index=False)

        if self.config.inflation:
            pd.DataFrame(self.alpha).to_csv("ALPHA", header=False, index=False)
