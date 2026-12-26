#' Example data for estimation of solubility and critical parameters
#'
#' @description A data frame with 33 rows and 7 columns containing example data about chemically diverse compounds to be used for
#' Hansen solubility parameter (HSP), boiling point, and critical parameter estimation (pressure, temperature, volume). Data includes the following columns:
#' \describe{
#'   \item{Name}{Name of the compound.}
#'   \item{CAS}{The CAS number.}
#'   \item{MVol}{The molar volume of the compound under standard temperature and pressure.}
#'   \item{D}{The deltaD (dispersion, van der Waals forces) Hansen solubility parameter.}
#'   \item{P}{The deltaP (dipole moment) Hansen solubility parameter.}
#'   \item{HB}{The deltaH (hydrogen bonding) Hansen solubility parameter.}
#'   \item{SMILES}{The \strong{canonical} SMILES notation.}
#' }
#' @references
#' Hansen Solubility Parameters, available at: \url{https://www.hansen-solubility.com} (accessed 02.06.2024).
#'
#' National Library of Medicine, available at: \url{https://pubchem.ncbi.nlm.nih.gov} (accessed 02.06.2024).
#'
"hspex"

#' Example data with DoE results
#'
#' @description A named nested \code{list} containing Design of Experiments (DOE) data from scientific literature to be used with \pkg{supercRit}.
#' Each element is itself a \code{list} including the following elements:
#' \enumerate{
#' \item \code{$data}: A \code{data.frame} containing the run order, coded and uncoded factor levels, and corresponding response values of the design.
#' \item \code{$opt_pars}: A \code{data.frame} of optimized parameters as stated in the source publication(s).
#' \item \code{$design}: A brief description of the DOE type and factors.
#' \item \code{$desc}: A brief description of the study response variable(s).
#' \item \code{$citation}: A reference to the source publication(s).
#' }
#'
#' Currently, the following designs and results are included encompassing Supercritical Fluid Extraction (SFE) and steam distillation processes:
#' \enumerate{
#'   \item \code{$ccd1}: Central Composite Inscribed Design (CCID) for ergosterol SFE from mushrooms (Almeida et al., 2024).
#'   \item \code{$ccd2}: Central Composite Design (CCD) for SFE of black pepper (Bagheri et al., 2014).
#'   \item \code{$ccd3}: Central Composite Face-centered Design (CCFD) for SFE of spearming flavonoids (Bimakr et al., 2011).
#'   \item \code{$ccd4}: CCD for SFE of lavender essential oil (Danh et al., 2012).
#'   \item \code{$ccd5}: CCFD for steam distillation of \emph{Myrtus communis} essential oil (Kaya et al., 2020).
#'   \item \code{$ccd6}: CCID for elimination of TiN peeling during CVD deposition (Buckner et al., 1997).
#'   \item \code{$bbd1}: Box-Behnken Design (BBD) for SFE of rapeseed oil (Cvjetko et al., 2012).
#'   \item \code{$bbd2}: BBD for steam distillation of \emph{Eucalyptus tereticornis} essential oil (Galadima et al., 2012).
#'   \item \code{$bbd3}: BBD for SFE of lavender flowers (Jerkovic et al., 2017).
#'   \item \code{$bbd4}: BBD for SFE of Dalmatian sage leaves (Jokic et al., 2018).
#'   \item \code{$bbd5}: BBD for SFE of antioxidants from Dalmatian sage (Pavic et al., 2019).
#'   \item \code{$bbd6}: BBD for SFE of wheat germ oil (Satyannarayana et al., 2018).
#'   \item \code{$ffd1}: Full Factorial Design (FFD, 2^5) for determining the effect of machining factors on ceramic strength (NIST/SEMATECH, 2024).
#'   \item \code{$frfd1}: Fractional Factorial Design (FrFD, 2^(5-1)) for determining significant factors affecting the distance (response) a ball
#'   is thrown by a makeshift catapult (NIST/SEMATECH, 2024).
#' }
#'
#' @references
#' Almeida, C.F., Manrique, Y.A., Lopes, J.C.B., Martins, F.G., Dias, M.M. (2024), 'Recovery of ergosterol from Agaricus bisporus mushrooms
#' via supercritical fluid extraction: A response surface methodology optimisation', \emph{HELIYON} \strong{10} (2), article e21943,
#' DOI: \url{https://doi.org/10.1016/j.heliyon.2023.e21943}.
#'
#' Bagheri, H., Manap, M.Y.B.A., Solati, Z. (2014), 'Response surface methodology applied to supercritical
#' carbon dioxide extraction of \emph{Piper nigrum} L. essential oil', \emph{LWT - Food Science and Technology} \strong{57},
#' pp. 149-155, DOI: \url{http://dx.doi.org/10.1016/j.lwt.2014.01.015}.
#'
#' Bimakr, M., Rahman, R.A., Ganjloo, A., Taip, F.S., Salleh, L.M., Sarker, M.Z.I. (2012),
#' 'Optimization of Supercritical Carbon Dioxide Extraction of Bioactive Flavonoid Compounds from Spearmint
#' (\emph{Mentha spicata} L.) Leaves by Using Response Surface Methodology', \emph{Food Bioprocessing Technology} \strong{5},
#' pp. 912-920, DOI: \url{https://www.doi.org/10.1007/s11947-010-0504-4}.
#'
#' Buckner, J., Cammenga, D.J., Weber, A. (1997), 'Elimination of TiN Peeling During Exposure to CVD Tungsten Deposition Process Using Designed Experiments',
#' In: \emph{Statistical Case Studies for Industrial Process Development} (Czitrom, V., Spagon, P.D., 1997, eds.), pp. 199-211.
#'
#' Cvjetko, M., Jokic, S., Lepojevic, Z., Vidovic, S., Maric, B., Redovnikovic, I.R. (2012),
#' 'Optimization of the Supercritical CO2 Extraction of Oil from Rapeseed Using Response Surface Methodology',
#' \emph{Food Technology and Biotechnology} \strong{50} (2), pp. 208-215.
#'
#' Danh, L.T., Triet, N.D.A., Han, L.T.N., Zhao, J., Mammucari, R., Foster, N. (2012),
#' 'Antioxidant activity, yield and chemical composition of lavender essential oil extracted by supercritical CO2',
#' \emph{Journal of Supercritical Fluids} \strong{70}, pp. 27-34, DOI: \url{https://dx.doi.org/10.1016/j.supflu.2012.06.008}.
#'
#' Galadima, M.S., Ahmed, A.S., Olawale, A.S., Bugaje, I.M. (2012),
#' 'Optimization of Steam Distillation of Essential Oil of \emph{Eucalyptus tereticornis} by Response Surface Methodology',
#' \emph{Nigerian Journal of Basic and Applied Science} \strong{20} (4), pp. 368-372.
#'
#' Jerkovic, I., Molnar, M., Vidovic, S., Vladic, J., Jokic, S. (2017), 'Supercritical CO2 Extraction of \emph{Lavandula angustifolia} Mill. Flowers:
#' Optimisation of Oxygenated Monoterpenes, Coumarin and Herniarin Content', \emph{Phytochemical Analysis} \strong{28}, pp. 558-566, DOI: \url{https://doi.org/10.1002/pca.2705}.
#'
#' Jokic, S., Molnar, M., Jakovlevic, M., Aladic, K., Jerkovic, I. (2018),
#' 'Optimization of supercritical CO2 extraction of \emph{Salvia officinalis} L. leaves targeted on Oxygenated monoterpenes, alpha-humulene, viridiflorol and manool',
#' \emph{Journal of Supercritical Fluids} \strong{133}, pp. 253-262, DOI: \url{https://doi.org/10.1016/j.supflu.2017.10.022}.
#'
#' Kaya, D.A., Ghica, M.V., Danila, E., Ozturk, S., Turkmen, M., Kaya, M.G.A., Dinu-Pirvu, C.-E. (2020),
#' 'Selection of Optimal Operating Conditions for Extraction of \emph{Myrtus communis} L. Essential Oil by the Steam Distillation Method',
#' \emph{Molecules} \strong{25}, article 2399, DOI: \url{http://dx.doi.org/10.3390/molecules25102399}.
#'
#' NIST/SEMATECH e-Handbook of Statistical Methods, available at: \url{http://www.itl.nist.gov/div898/handbook} (accessed 01.06.2024).
#'
#' Pavic, V., Jakovlevic, M., Molnar, M., Jokic, S. (2019),
#' 'Extraction of Carnosic Acid and Carnosol from Sage (\emph{Salvia officinalis} L.) Leaves by Supercritical Fluid
#' Extraction and Their Antioxidant and Antibacterial Activity', \emph{Plants} \strong{8}, article 16, DOI: \url{http://dx.doi.org/10.3390/plants8010016}.
#'
#' Satyannarayana, S., Anjaneyulu, B., Neeharika, T.S.V.R., Rani, K.N.P., Charkabarti, P.P. (2018),
#' 'Process optimization for the supercritical carbon dioxide (SC-CO2) extraction of wheat germ oil with respect to yield,
#' and phosphorous and tocol contents using a Box Behnken design', \emph{Grasas y Aceites} \strong{69} (3), article e259,
#' DOI: \url{https://doi.org/10.3989/gya.0102181}.
#'
"doex"

#' Example Supercritical Fluid Extraction (SFE) kinetic modeling data
#'
#' @description A named nested \code{list} containing extraction curve and Broken-and-Intact Cells (BIC) kinetic model data from scientific literature.
#' Each element is itself a \code{list} including the following elements:
#' \enumerate{
#' \item \code{$data}: A \code{data.frame} containing the OEC data (time, response and, optionally, amount of solvent expended).
#' \item \code{$add_pars}: Additional vector of \code{logical} parameters specifying whether the data is cumulative and whether the flow units are mass or volumetric.
#' \item \code{$units}: A named vector of units for the response (\code{["resp"]}) and flow (\code{["flow"]}).
#' \item \code{$ext_pars}: A vector of extraction parameters such as pressure and temperature.
#' \item \code{$input_pars}: Input model parameters (use \code{\link{show_pars}} for description and units of all parameters).
#' \item \code{$adj_pars}: Adjustable model parameters (use \code{\link{show_pars}} for description and units of all parameters).
#' \item \code{$proc_desc}: A short description of the modeled process.
#' \item \code{$citation}: A reference for the source publication.
#' }
#'
#' Currently, the following Overall Extraction Curves (OEC) and BIC model results are included for SFE of:
#' \enumerate{
#'   \item \code{$dimic}: Cherry seed oil (Dimic et al., 2021).
#'   \item \code{$rizza1}: Lipids from the microalga \emph{Scenedesmus obliquus} (Rizza, 2014).
#'   \item \code{$rizza2}: Lipids from the microalga \emph{Nannochloropsis salina} (Rizza, 2014).
#'   \item \code{$rizza3}: Lipids from the microalga \emph{Chlorella protothecoides} (Rizza, 2014).
#' }
#' The three \code{rizza} curves share the same conditions: 300 bar, 45 degrees C, CO2 with ethanol as co-solvent.
#'
#' @references
#' Dimic et al. (2021), 'Supercritical Fluid Extraction Kinetics of Cherry Seed Oil: Kinetics Modeling and ANN Optimization',
#' \emph{Foods} \strong{10}, article 1513, DOI: \url{https://doi.org/10.3390/foods10071513}.
#'
#' Rizza, C.S. (2014), Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae, Universita Degli Studi di Padova,
#' Padua, Italy, MSc thesis.
#'
#' @seealso \code{\link{show_pars}}
#'
"sfex"

#' Example Subcritical Water Extraction (SWE) kinetic modeling data
#'
#' @description A named nested \code{list} containing extraction curve and two-site kinetic desorption model data from scientific literature.
#' Each element is itself a \code{list} including the following elements:
#' \enumerate{
#' \item \code{$data}: A \code{data.frame} containing the OEC data (time in min and cumulative response, one column per temperature
#' or flow rate). The curves were read from figures of the sources, which give no tabulated time-yield data.
#' \item \code{$resp_unit}: The response value units.
#' \item \code{$ext_pars}: A named vector of extraction parameters: temperature \code{T} (degrees C; \code{NA} when the curves span
#' several temperatures), water flow rate \code{F} (mL/min; \code{NA} for batch extraction or when the curves span several flow
#' rates) and pressure \code{P} (bar; \code{NA} if not reported).
#' \item \code{$input_pars}: Input model parameters: the maximum extractable yield \code{c0} (in \code{resp_unit}), the fraction of
#' easily-desorbed solute \code{f} where the source fixed it (else \code{NA}) and, where reported, the mass of raw material \code{m_in}
#' (g); use \code{\link{show_pars}} for description and units of all parameters.
#' \item \code{$output_pars}: The two-site model parameters (\code{k1} and \code{k2} in 1/min, \code{f}) published in the source for
#' each curve (\code{NA} where the source gives none).
#' \item \code{$proc_desc}: A short description of the modeled process, with the sections, figures and tables of the source that the
#' curves and parameters come from.
#' \item \code{$citation}: A reference for the source publication.
#' }
#'
#' Currently, the following Overall Extraction Curves (OEC) and kinetic desorption model results are included for SWE of:
#' \enumerate{
#'   \item \code{$abidin}: Essential (agarwood) oil from \emph{Aquilaria malaccensis} wood, batch (static) SWE in 8 mL reactors at
#'   115, 182 and 250 degrees C; yield in % v/w (Abidin et al., 2024). Each time point is a separate batch run, so there is no water
#'   flow; the operating pressure is not reported. \code{c0} = 16.88 % v/w is the maximum observed yield (250 degrees C, 10 min), the
#'   value that normalises the curves of Fig. 8 of the source. The \code{output_pars} are as printed in Table 3 of the source, where
#'   \code{k1} < \code{k2} at every temperature, i.e. \code{f} belongs to the slower constant; the same curves in the fast-site-first
#'   convention of \code{\link{tws_eq}} are \code{k1} = 0.0847/0.232/0.788, \code{k2} = 0.0055/0.0169/0.02 1/min and
#'   \code{f} = 0.49/0.8991/0.9845.
#'   \item \code{$duba1}: Total polyphenols from Pinot Nero grape skins (mg GAE/g), semi-continuous SWE at 10 MPa (100 bar),
#'   2 mL/min and 80, 100 and 120 degrees C, 2 g of substrate between glass beads in a completely filled 100 mL extractor;
#'   \code{c0} = 77 mg GAE/g and \code{f} = 0.24 fixed, as in the source (Duba, 2015; Duba et al., 2015).
#'   \item \code{$duba2}: Total polyphenols from Pinot Nero grape seeds defatted with supercritical CO2, same conditions as
#'   \code{$duba1}; \code{c0} = 124 mg GAE/g and \code{f} = 0.24 fixed (Duba, 2015; Duba et al., 2015).
#'   \item \code{$jamaludin1}: Alizarin from freeze-dried \emph{Morinda citrifolia} (noni) fruit (ug/g = ppm), 5 MPa, 2 mL/min, 2 g,
#'   100, 120 and 140 degrees C (Jamaludin et al., 2021). \code{c0} = 78.3 ug/g is the 140 degrees C, 2 mL/min yield of Table 1 of
#'   the source: for alizarin the source used the maximum cumulative SWE yield at 140 degrees C as C0, not the raw-sample content of
#'   23.4 ug/g, because hydrolysis of alizarin glycosides makes the yields exceed the raw content.
#'   \item \code{$jamaludin2}: Scopoletin from the same noni SWE runs (Jamaludin et al., 2021); \code{c0} = 533.4 ug/g is the
#'   scopoletin content of the raw sample.
#'   \item \code{$kim}: Hesperidin from \emph{Citrus unshiu} peel (ug/g = ppm), 5 MPa, 1.5 mL/min, 1.0 g of peel mixed with sea sand
#'   in a 14 mL cell, 120-180 degrees C; \code{c0} = 50027.4 ug/g is the hesperidin content of the raw peel (Kim, 2020).
#'   \item \code{$vasquez}: Total anthraquinones from stems of \emph{Heterophyllaea pustulata} (mg/g), 170 degrees C, 60 bar,
#'   3, 5 and 7 mL/min, 1 g of stems in a 10 mL cell; \code{c0} = 24 mg/g (Barrera Vazquez et al., 2015).
#' }
#'
#' @references
#' Abidin, Z.Z., Samadi, M., Awang Biak, D.R., Yunus, R. (2024), 'Mathematical Modelling Of Extraction Of Oil From
#' \emph{Aquilaria Malacenssis} Wood Employing Subcritical Conditions', \emph{Journal of Applied Science and Engineering}
#' \strong{27} (12), pp. 3725-3738, DOI: \url{https://doi.org/10.6180/jase.202412_27%2812%29.0012}.
#'
#' Barrera Vazquez, M.F., Comini, L.R., Milanesio, J.M., Nunez Montoya, S.C., Cabrera, J.L., Bottini, S., Martini, R.E. (2015),
#' 'Pressurized hot water extraction of anthraquinones from \emph{Heterophyllaea pustulata} Hook f. (Rubiaceae)',
#' \emph{Journal of Supercritical Fluids} \strong{101}, pp. 170-175, DOI: \url{https://doi.org/10.1016/j.supflu.2015.02.029}.
#'
#' Duba, K.S. (2015), Supercritical Technologies for the Valorization of Wine Industry By-Products, University of Trento,
#' Trento, Italy, PhD thesis (Chapter 6).
#'
#' Duba, K.S., Casazza, A.A., Ben Mohamed, H., Perego, P., Fiori, L. (2015), 'Extraction of polyphenols from grape skins and
#' defatted grape seeds using subcritical water: Experiments and modeling', \emph{Food and Bioproducts Processing} \strong{94},
#' pp. 29-38, DOI: \url{https://doi.org/10.1016/j.fbp.2015.01.001}.
#'
#' Jamaludin, R., Kim, D.-S., Salleh, L.M., Lim, S.-B. (2021), 'Kinetic Study of Subcritical Water Extraction of Scopoletin, Alizarin,
#' and Rutin from \emph{Morinda citrifolia}', \emph{Foods} \strong{10} (10), article 2260, DOI:
#' \url{https://doi.org/10.3390/foods10102260}.
#'
#' Kim, D.-S. (2020), Subcritical Water Extraction and Hydrolysis of Citrus Flavonoids: Kinetics, Optimization, and Biological Activities,
#' Jeju National University, Jeju, Republic of Korea, PhD thesis.
#'
#' @seealso \code{\link{show_pars}}, \code{\link{ktsmod}}
#'
"swex"
