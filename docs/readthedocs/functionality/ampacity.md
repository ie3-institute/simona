# Ampacity

*SIMONA* provides a thermal model for underground power cable line segments. Instead of using a static ampacity value 
from a cable data sheet, the thermal model tracks the temperature of the individual cable layers during the simulation.
The losses per unit cable length, which act as the heat sources of the thermal model, are calculated by the
`CableLossCalculations` object in the package `edu.ie3.simona.model.grid.ampacity`.

## Structure of the ampacity package

The ampacity functionality is located in `src/main/scala/edu/ie3/simona/model/grid/ampacity/`
and consists of the following components:

| Component                           | Role                                                                                  |
| ----------------------------------- | --------------------------------------------------------------------------------------|
| `CableSetup`                        | Data model of the cable (layers, temperatures, electrical and loss parameters).       |
| `LayoutFormation`                   | Geometric arrangement of the cable axes; selects the loss and resistance formulas.    |
| `LineSegmentThermalModel`           | Thermal model of one line segment (resistances, capacities, soil, depth, neighbours). |
| `LineThermalModelCalculations`      | Shared constants and helpers, e.g. the lay factor of the screen layer.                |
| `CableLossCalculations`             | Loss engine: AC resistances and conductor, screen, armor and dielectric losses.       |
| `SegmentCalculationPoints`          | Determines the calculation point of a thermal segment for the weather registration.   |
| `SoilThermalResistanceCalculations` | Calculations of the external thermal parameters.                                      |
| `ThermalSegmentBuilder`             | Builds [[LineSegmentThermalModel]] instances from a subgrid.                          |


## LineSegmentThermalModel

`LineSegmentThermalModel` is the thermal model of a single line segment. It is
created by the [[ThermalSegmentBuilder]] and carries everything the thermal
simulation of the segment needs:

- **Cable geometry and setup**: the cable setup ([[CableSetup]]), the 3D start
  and end coordinates of the segment, the laying depth below ground level, and
  the distance between the cables of a multi-cable deployment.
- **Thermal parameters**: the thermal resistances T1–T4 and the thermal
  capacities of the four cable elements (conductor, dielectric, screen, armor
  and jacket), the cable bed, and the surrounding soil, all per unit of length.
- **Soil**: the soil type surrounding the cable, an optional rectangular cable
  bed (`CableBed`), and the ordered sequence of horizontal soil layers
  (`SoilLayerInfo`) from the ground surface downwards.
- **Parallel influence**: the influence of neighbouring cables running
  parallel and close to the segment as a sequence of (uuid, influence factor)
  pairs.

The simulation state of a segment is captured in `LineState`, which holds the
current tick, the cable setup, the current [[LineSegmentThermalModel]], the
ground temperature, the temperatures of the cable layers
(`LineTemperatures`), the current voltage at the cable, and a flag indicating
whether a dry zone is active around the cable. The class also defines the
`LineModelTemperatureUpperBoundaryReached` thermal threshold, which is reached
when the upper boundary temperature of the cable is exceeded.

## ThermalSegmentBuilder

`ThermalSegmentBuilder` is responsible for constructing
[[LineSegmentThermalModel]] instances from a [[SubGridContainer]]. Its main
entry point is `build`, which:

1. extracts the soil layers and soil types from the subgrid container,
2. generates thermal segments for all lines that have both a cable type and a
   cable deployment, and
3. writes the generated segments to the simulation output folder
   (`rawOutputData/thermal_line_segments.csv`).

When generating the segments, the builder splits each line along its
centerline into sub-segments at

- **soil layer boundaries**, so that every segment lies in a homogeneous soil
  layer. The T4 calculation supports cables in the top two horizontal layers;
  see [External soil thermal resistance (T4)](#external-soil-thermal-resistance-t4).
- **parallel-proximity stretch boundaries**, when this feature is activated.
  Neighbour lines running within the configured threshold distance cause the
  segment to be split so that the parallel influence can be assigned per
  segment. Stretches shorter than the minimum overlap length are skipped.

For each resulting sub-segment the builder assigns the covering soil layer and
soil type at the segment midpoint. It resolves the parallel influence of
neighbouring lines, determines the calculation point for the weather
registration, and computes the per-unit-length thermal capacities of the four
cable elements.

The builder also validates the input data required for the ampacity
calculation. The simulation fails with a
`GridAgentInitializationException` if, for example, no cable types or no cable
deployments are available. Other reasons can be a line references including more than one deployment, the
cable depth is not covered by any soil layer, or the cable bed geometry does
not enclose the cable formation.

## External soil thermal resistance (T4)

`SoilThermalResistanceCalculations` provides the external thermal resistance
between a cable and the surrounding soil, T4, in K·m/W per unit cable length.
The calculation depends on the cable formation, soil resistivity, cable depth
and diameter, and, for cable groups, losses per unit length.

### Homogeneous soil

For one cable in homogeneous soil, the Kennelly image method gives

$$
T_4 = \frac{\rho}{2\pi}\ln\left(u + \sqrt{u^2 - 1}\right),
\qquad u = \frac{2h}{d},
$$

where $\rho$ is the soil thermal resistivity, $h$ is the distance from the
cable axis to the ground surface, and $d$ is the outer cable diameter. Depth
and diameter must use the same length unit.

For three single-core cables in flat formation with spacing, the middle cable
(B) is treated as the hottest cable. Its resistance includes its own Kennelly
term and thermal contributions from the leading (A) and lagging (C) cables:

$$
T_{4,B} = \frac{\rho}{2\pi}\left[
\ln\left(u + \sqrt{u^2 - 1}\right)
+ \left(\frac{W_A+W_C}{W_B}\right)
  \ln\left(\frac{\sqrt{s^2+4h^2}}{s}\right)
  \right],
  \qquad u = \frac{2h}{d_B},
  $$

where $s$ is the spacing between cable axes and $W_A$, $W_B$, and $W_C$ are
their losses per unit length. Touching flat formation uses the approximation
$T_4 = \rho[0.475\ln(2u)-0.346]$, with $u=2h/d_B$. It is considered valid
only for $u>5$; a warning is issued otherwise. Touching trefoil formation uses
$T_4=(1.5\rho/\pi)[\ln(2u)-0.63]$, where $h$ is the distance from the
formation center to the ground surface.

### Dry zone around a cable

The dry-zone model uses dry-soil resistivity $\rho_d$ between the cable surface
and the dry-zone boundary, and wet-soil resistivity $\rho_w$ outside it. For
total cable losses $W$ per unit length and critical temperature difference
$\Delta\theta$, it calculates

$$
\ln(k) = \ln\left(u + \sqrt{u^2 - 1}\right),\qquad
\ln(k_P) = \frac{2\pi\Delta\theta}{\rho_w W},
$$

$$
T_4 = \frac{\rho_w}{2\pi}\ln(k)
+ \frac{\rho_d-\rho_w}{2\pi}\max\left(0,\ln(k)-\ln(k_P)\right),
\qquad u = \frac{2h}{d}.
$$

Here $k_P$ is the boundary-isotherm radius relative to the cable radius. If
$\ln(k_P) \geq \ln(k)$, no dry zone forms and T4 reduces to the wet-soil
Kennelly resistance. Total cable losses must be positive. The soil type's
current resistivity is wet below its critical temperature difference and dry
at or above it.

### Horizontally layered soil

For non-uniform soil, the image-source method corrects the homogeneous result
for horizontal layer interfaces. The reflection factor between the soil
containing the cable ($\rho_1$) and the adjacent layer ($\rho_2$) is

$$
m = \frac{\rho_2-\rho_1}{\rho_1+\rho_2}.
$$

The implementation handles a cable within the top layer or beneath it, in the
second layer. A cable in a third covering layer is not supported and causes the
T4 calculation to fail; vertical soil boundaries are not supported. Equal
layer resistivities recover the homogeneous-soil result. For flat formation
with spacing, the layered-soil result also includes mutual thermal influence
from the leading and lagging cables, weighted by their losses relative to the
middle cable. Other formations do not receive this layered-soil mutual
correction. The image-source series stops when its terms meet a relative
convergence tolerance; if it does not converge within 1,000 terms, the
calculation fails.

## Methods of `CableLossCalculations`

The public methods of `CableLossCalculations` calculate the heat sources that drive
the thermal model. All losses are returned as a power per unit of cable length
(`PowerPerLength`).

### `calcAcResistance`

Calculates the **AC resistance per unit length of the conductor** at the operating
temperature, accounting for high-frequency effects:

- The DC resistance at the reference temperature (20 °C), taken from the cable data
  sheet, is corrected to the limit temperature of the cable using the temperature
  correction factor for resistance.
- The **skin effect factor** `y_s` is calculated from the conductor's skin effect
  coefficient `k_s`, the frequency and the DC resistance.
- The **proximity effect factor** `y_p` is calculated for three single-core cables
  in trefoil or three-core cables from the proximity effect coefficient `k_p`, the
  conductor diameter and the distance between the cable axes.

The result is the DC resistance multiplied by `(1 + y_s + y_p)`.

### `calcAcResistanceScreen`

Calculates the **AC resistance per unit length of the screen** at the
operating temperature. The screen's DC resistance is derived from the material
resistivity and the cross-sectional area (or, if not given, from the number and
diameter of the screen wires), corrected by the **lay factor** of the screen
winding. The operating temperature of the screen is estimated from the limit
temperature minus the temperature drop over the internal thermal resistance T1,
caused by the conductor and half of the dielectric losses. The result is then
corrected to this operating temperature using the material's temperature
coefficient of electrical resistivity.

### `calcLossesConductor`

Calculates the **conductor (I²R) losses** per unit cable length: the square of the
line current multiplied by the AC resistance of the conductor.

### `calcLossesScreen`

Calculates the **losses in the screen** per unit cable length as a product
of the conductor losses and the screen loss factor `lambda_1`, which is split into
a part from circulating currents `lambda_1'` and a part from eddy currents
`lambda_1''` (given in the cable setup):

- In **flat formation** (touching or with distance), `lambda_1'` is calculated
  phase-by-phase (leading, middle, lagging) from the screen reactance, the mutual
  reactance between the screens and the resistance ratio of screen and conductor.
- In **trefoil (touching) formation**, `lambda_1'` is calculated from the
  resistance ratio of screen and conductor and the screen reactance.
- The *trefoil not touching* formation is currently not supported and results in
  an `IllegalArgumentException`.

The screen reactance `x` and the mutual reactance `x_m` are calculated internally
from the system frequency, the axial distance between the cables and the average
diameter of the screen.

### `calcLossesArmor`

Calculates the **losses in the armor** per unit cable length as a product of the
conductor losses and the armor loss factor `lambda_2`, which is the sum of a part
from circulating currents `lambda_2'` and a part from eddy currents `lambda_2''`,
both of which are given as parameters (e.g. from the cable data sheet).

### Dielectric losses

Calculates the **voltage-dependent dielectric losses** per unit cable length from
the phase-to-ground voltage, the system frequency, the dielectric loss tangent
`tan delta` and the specific capacitance of the cable dielectric. Unlike the
conductor, screen and armor losses, these losses are not current-dependent. This
calculation is provided by the `RichSpecificCapacitance` extension in
`edu.ie3.util.scala.quantities.SquantsUtils` (`calculateSpecificDielectricLosses`).

## Notes

- The loss calculations are the physical core of the thermal model: they provide
  the heat sources (power per unit length) for the internal and external thermal
  circuit of the `LineSegmentThermalModel`.
- The integration of the ampacity package into the line models and the load flow
  (e.g. for dynamic ampacity-based congestion detection) is currently still in
  progress.
