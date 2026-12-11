! THis file is perhaps misnamed, but all (well most) constants that are shared 
! between modules used in UIs are storted here
module zoa_ui
    implicit none


! DoNotDelete Unique Plot IDs
integer, parameter :: ID_NEWPLOT_LENSDRAW = 1001
integer, parameter :: ID_NEWPLOT_RAYFAN   = 1002
integer, parameter :: ID_PLOTTYPE_GENERIC = 1000
integer, parameter :: ID_PLOTTYPE_SPOT     = 1003
integer, parameter :: ID_PLOTTYPE_SPOT_NEW     = 2003
! SPO THF: spot diagrams through focus (FFO/IFO/NFO)
integer, parameter :: ID_PLOTTYPE_SPOT_THF     = 2004
! MTF THF: modulation at one frequency through focus (FFO/IFO/NFO)
integer, parameter :: ID_PLOTTYPE_MTF_THF      = 2005
! MULTIPLOT: a page of subplots (other analyses' plots in a grid)
integer, parameter :: ID_PLOTTYPE_MULTIPLOT    = 2006
integer, parameter :: ID_PLOTTYPE_RMSFIELD     = 1011
integer, parameter :: ID_PLOTTYPE_SPOT_VS_FIELD     = 1012
integer, parameter :: ID_PLOTTYPE_ZERN_VS_FIELD     = 1013
integer, parameter :: ID_PLOTTYPE_POWSYM     = 1014
integer, parameter :: ID_PLOTTYPE_SEIDEL     = 1015
integer, parameter :: ID_PLOTTYPE_PLT3DTST     = 1016
integer, parameter :: ID_PLOTTYPE_OPD     = 1017
integer, parameter :: ID_PLOTTYPE_FAN     = 1018
integer, parameter :: ID_PLOTTYPE_LENSDRAW     = 2001
integer, parameter :: ID_PLOTTYPE_RIM     = 1029
integer, parameter :: ID_PLOTTYPE_PSF     = 1030
integer, parameter :: ID_PLOTTYPE_RAD     = 1019
integer, parameter :: ID_PLOTTYPE_FMA     = 1020
integer, parameter :: ID_PLOTTYPE_FOO     = 1021
integer, parameter :: ID_PLOTTYPE_MTF     = 1031


integer, parameter :: ID_TOW_TAB  = 4001
! SEIDEL: a data-only tab of Seidel, wavefront, transverse and longitudinal
! aberration coefficients
integer, parameter :: ID_SEIDEL_TAB  = 4002
! SINRAYTRA: a data-only tab with one real ray and its paraxial ray
integer, parameter :: ID_SINRAYTRA_TAB = 4010



! Plot Setting Types
integer, parameter :: UITYPE_SPINBUTTON = 1
integer, parameter :: UITYPE_ENTRY = 2
integer, parameter :: UITYPE_COMBO = 3
integer, parameter :: UITYPE_TOOLBAR = 4


integer, parameter :: ID_NUMPOINTS = 3001



integer, parameter :: ID_LENSDRAW_PLOT_ORIENTATION = 1401
integer, parameter :: ID_LENSDRAW_YZ_PLOT_ORIENTATION = 1406
integer, parameter :: ID_LENSDRAW_XZ_PLOT_ORIENTATION = 1407
integer, parameter :: ID_LENSDRAW_XY_PLOT_ORIENTATION = 1408
integer, parameter :: ID_LENSDRAW_ORTHO_PLOT_ORIENTATION = 1405

integer, parameter :: ID_LENSDRAW_FIELD_SYMMETRY = 1402
integer, parameter :: ID_LENSDRAW_PLOT_WHOLE_FIELD    = 1409
integer, parameter :: ID_LENSDRAW_PLOT_HALF_FIELD     = 1410
integer, parameter :: ID_LENSDRAW_SCALE = 1403
integer, parameter :: ID_LENSDRAW_AUTOSCALE           = 1411
integer, parameter :: ID_LENSDRAW_MANUALSCALE         = 1412

integer, parameter :: ID_LENSDRAW_AZIMUTH         = 1413
integer, parameter :: ID_LENSDRAW_ELEVATION         = 1414
integer, parameter :: ID_LENSDRAW_AUTOSCALE_VALUE         = 1418
integer, parameter :: ID_LENSDRAW_NUM_FIELD_RAYS    = 1419
integer, parameter :: ID_LENSDRAW_OFFSET_X    = 1420
integer, parameter :: ID_LENSDRAW_OFFSET_Y    = 1421


integer, parameter :: ID_LENS_FIRSTSURFACE         = 1415
integer, parameter :: ID_LENS_LASTSURFACE         = 1416



integer, parameter :: ID_RAYFAN_FANTYPE  =   1505
integer, parameter :: ID_RAYFAN_WFETYPE  =   1504


integer, parameter :: ID_RAYFAN_Y_FAN  =   1506
integer, parameter :: ID_RAYFAN_X_FAN  =   1507
integer, parameter :: ID_RAYFAN_P_FAN  =   1508
integer, parameter :: ID_RAYFAN_N_FAN  =   1509

integer, parameter :: ID_RAYFAN_TRANSVERSE_RAY  =   1510
integer, parameter :: ID_RAYFAN_TRANSVERSE_OPD  =   1511
integer, parameter :: ID_RAYFAN_CHROMATIC     =   1512
integer, parameter :: ID_RAYFAN_LONGITUDINAL  =   1513

integer, parameter :: ID_RAYFAN_NUMRAYS = 1514
integer, parameter :: ID_RAYFAN_WAVELENGTH = 1515

integer, parameter :: ID_RAYFAN_MAX_PUPIL = 1516
integer, parameter :: ID_RAYFAN_MIN_PUPIL = 1517
integer, parameter :: ID_RAYFAN_IMGSURF = 1518
integer, parameter :: ID_RAYFAN_FOB = 1519

integer, parameter :: ID_PLOTTYPE_AST = 1525
integer, parameter :: ID_AST_FIELDXY = 1531
integer, parameter :: ID_AST_FIELD_X = 1532
integer, parameter :: ID_AST_FIELD_Y = 1533

integer, parameter :: ID_SPOT_TRACE_ALGO = 1602
integer, parameter :: ID_SPOT_RECT = 1
integer, parameter :: ID_SPOT_RING = 2
integer, parameter :: ID_SPOT_RAND = 3
integer, parameter :: ID_SPOT_RECT_GRID = 1611
integer, parameter :: ID_SPOT_RAND_NUMRAYS = 1612
integer, parameter :: ID_SPOT_RING_NUMRINGS = 1613
integer, parameter :: ID_SPOT_FIELD = 1614
integer, parameter :: ID_SPOT_WAVELENGTH = 1615




integer, parameter :: ID_RMS_DATA_TYPE = 1620
integer, parameter :: ID_RMS_DATA_SPOT = 1621
integer, parameter :: ID_RMS_DATA_WAVE = 1622


integer, parameter :: SETTING_SCALE = 1623
integer, parameter :: SETTING_MAX_FREQUENCY = 1624
integer, parameter :: SETTING_FREQUENCY_INTERVAL = 1625


! Power of two
integer, parameter ::  ID_DENSITY_POWER_OF_TWO = 1626
integer, parameter ::   ID_16x16 = 1627
integer, parameter ::   ID_32x32 = 1628
integer, parameter ::   ID_64x64 = 1629
integer, parameter :: ID_128x128 = 1630
integer, parameter :: ID_256x256 = 1631
integer, parameter :: ID_512x512 = 1632

! Reference sphere centre (PLTRMS "Reference" setting / the legacy RSPH
! command).  refLocFromID() in plot_setting_manager maps these to the REFLOC
! values the legacy code uses (1 = chief, 3 = no tilt, 4 = tilt and focus).
integer, parameter :: ID_RSPH_CHIEF  = 1633
integer, parameter :: ID_RSPH_NOTILT = 1634
integer, parameter :: ID_RSPH_BEST   = 1635

! Spot diagram: draw the Airy disk (radius 1.22*lambda*F/#) over the rays.
integer, parameter :: ID_AIRY_OFF = 1636
integer, parameter :: ID_AIRY_ON  = 1637

! SEIDEL tables: Seidel and wavefront coefficients in lens units or waves
integer, parameter :: ID_SEIDEL_UNITS = 1638
integer, parameter :: ID_SEIDEL_UNITS_LENS  = 1639
integer, parameter :: ID_SEIDEL_UNITS_WAVES = 1640

!integer :: active_plot = -1

! C               0 = WHITE
! C               1 = LIGHT YELLOW
! C               2 = LIGHT MAGENTA
! C               3 = LIGHT RED
! C               4 = LIGHT CYAN
! C               5 = LIGHT GREEN
! C               6 = LIGHT BLUE
! C               7 = DARK GREY
! C               8 = LIGHT GREY
! C               9 = DARK YELLOW
! C              10 = DARK MAGENTA
! C              11 = DARK RED
! C              12 = DARK CYAN
! C              13 = DARK GREEN
! C              14 = DARK BLUE
! C              15 = BLACK
integer, parameter :: ID_COLOR_WHITE = 0
integer, parameter :: ID_COLOR_YELLOW = 1
integer, parameter :: ID_COLOR_MAGENTA = 2
integer, parameter :: ID_COLOR_RED = 3
integer, parameter :: ID_COLOR_CYAN = 4
integer, parameter :: ID_COLOR_GREEN = 5
integer, parameter :: ID_COLOR_BLUE = 6
integer, parameter :: ID_COLOR_GREY = 7
integer, parameter :: ID_COLOR_BLACK = 15


   ! Constants for plotting
integer, parameter :: PL_PLOT_BLACK = 1
integer, parameter :: PL_PLOT_RED = 2
integer, parameter :: PL_PLOT_YELLOW = 15
integer, parameter :: PL_PLOT_GREEN = 3
integer, parameter :: PL_PLOT_AQUAMARINE = 9
integer, parameter :: PL_PLOT_PINK = 5
integer, parameter :: PL_PLOT_WHEAT = 6
integer, parameter :: PL_PLOT_GREY = 7
integer, parameter :: PL_PLOT_BROWN = 8
integer, parameter :: PL_PLOT_BLUE = 4
integer, parameter :: PL_PLOT_BLUEVIOLET = 10
integer, parameter :: PL_PLOT_CYAN = 11
integer, parameter :: PL_PLOT_TURQUOISE = 12
integer, parameter :: PL_PLOT_MAGENTA = 13
integer, parameter :: PL_PLOT_SALMON = 14
integer, parameter :: PL_PLOT_WHITE = 0


! To redirect output console for some uis
integer, parameter :: ID_TERMINAL_DEFAULT = 1
integer, parameter :: ID_TERMINAL_GLASS = 2
integer, parameter :: ID_TERMINAL_MACRO = 3
integer, parameter :: ID_TERMINAL_LENSLIB  = 4
integer, parameter :: ID_TERMINAL_KDPDUMP  = 5
integer, parameter :: ID_TERMINAL_ACTIVEPLOT  = 6


!f This is so I can send tab indices to a c binding callback function. I assume there is a better way than this
! brute force method, but since this works and isn't too painful I will use this.

integer, parameter :: tabIds(*) = [1001,1002,1003,1004,1005,1006,1007,1008,1009,1010,1011,1012,1013,1014,1015,1016,1017, &
& 1018,1019,1020,1021,1022,1023,1024,1025,1026,1027,1028,1029,1030]

integer, parameter :: ID_SETTING_WAVELENGTH_COMBO = 5001
integer, parameter :: ID_SETTING_WAVELENGTH_ALL = 101
! Field Point dropdown: option id meaning "every field", alongside the plain
! field indices 1..N.
integer, parameter :: ID_SETTING_FIELD_ALL = 102

integer, parameter :: wlIndices(*) = [1,2,3,4,5,6,7,8,9,10,ID_SETTING_WAVELENGTH_ALL]

! Variable Type codes
integer, parameter :: VAR_CURV = 1
integer, parameter :: VAR_THI = 2
integer, parameter :: VAR_K = 3 ! Conic constant
! Asphere coefficient variables (CODE V codes AC..IC).  Contiguous so
! VAR_A4 + (param-2) maps asphere extra-param index (2..10) to its code.
integer, parameter :: VAR_A4  = 4   ! AC
integer, parameter :: VAR_A6  = 5   ! BC
integer, parameter :: VAR_A8  = 6   ! CC
integer, parameter :: VAR_A10 = 7   ! DC
integer, parameter :: VAR_A12 = 8   ! EC
integer, parameter :: VAR_A14 = 9   ! FC
integer, parameter :: VAR_A16 = 10  ! GC
integer, parameter :: VAR_A18 = 11  ! HC
integer, parameter :: VAR_A20 = 12  ! IC
integer, parameter :: VAR_GLA = 13  ! GLC bookkeeping (lens editor); the variables are GLN/GLV
! Tilts and decenters (CODE V XDC..CDC) and the tilt pivot point (XOC..ZOC).
integer, parameter :: VAR_XDE = 14
integer, parameter :: VAR_YDE = 15
integer, parameter :: VAR_ZDE = 16
integer, parameter :: VAR_ADE = 17
integer, parameter :: VAR_BDE = 18
integer, parameter :: VAR_CDE = 19
integer, parameter :: VAR_XOD = 20
integer, parameter :: VAR_YOD = 21
integer, parameter :: VAR_ZOD = 22
! Glass variables (GLC [IND|DLN]): the model glass's nd and vd.
integer, parameter :: VAR_GLN = 23
integer, parameter :: VAR_GLV = 24
integer, parameter :: NUM_VAR_CODES = 24
! CODE V control-code names for VAR_XDE..VAR_ZOD, in code order.
character(len=3), parameter :: TILT_VAR_NAMES(9) = &
  ['XDC', 'YDC', 'ZDC', 'ADC', 'BDC', 'CDC', 'XOC', 'YOC', 'ZOC']


! Constraints
integer, parameter :: ID_CON_EXACT       = 1
integer, parameter :: ID_CON_LESS_THAN    = 2
integer, parameter :: ID_CON_GREATER_THAN = 3

! Merit-entry roles: the same evaluator (EFL, SPO, ...) can serve either as an
! objective term (minimized, weighted residual) or as a hard constraint.
integer, parameter :: ID_ROLE_OBJECTIVE  = 1
integer, parameter :: ID_ROLE_CONSTRAINT = 2
! Display only (CODE V DSP): evaluated and shown each cycle, never part of the
! error function or the constraints.
integer, parameter :: ID_ROLE_DISPLAY    = 3



! Pikups (aka Pickups)
! From original code:
! C       PIKUPS ARE TRACKED IN ALENS(32,SURF). THE INTEGER VALUE
! C       OF THE NUMBER STORED THERE IS THE NUMBER OF PIKUPS STORED
! C       ON THAT PARTICULAR SURFACE. THE ACTUAL PIKUP DATA IS
! C       STORED IN THE PIKUP ARRAY DIMMENSIONED
! C
! C               PIKUP(1:6,0:199,1:SPIK) WHERE THE FIRST DIMENSION
! C                       STORES
! C                       1=PIKUP EXISTENCE FLAG, WHICH IS
! C                       1.0 IF THE PIKUP IS PRESENT AND 0.0
! C                       IF THE PIKUP IS NOT PRESENT
! C                       2 TO 6 STORE THE 5 NUMERIC WORDS
! C                       6 STORES THE SOURCE CONFIGURATION FLAG
! C                               THE SECOND DIMENSION
! C                       STORES DATA FOR EACH OF THE MAXSUR SURFACES
! C                               THE THIRD DIMMENSION ALLOWS
! C                       FOR UP TO 45 DIFFERENT PIKUPS TO BE
! C                       ASSIGNED TO A SURFACE AT ONE TIME
! C
! C
! C       THE THIRD DIMENSION DESIGNATES THE TYPE OF PIKUP
! C                       ENCODED AS:
! C                       1=RD
! C                       2=CV
! C                       3=TH
! C                       4=CC
! C                       5=AD
! C                       6=AE
! C                       7=AF
! C                       8=AG
! C                       9=CVTOR
! C                       10=RDTOR
! C                       11=PRO
! C                       12=NPRO
! C                       13=YD
! C                       14=XD
! C                       15=ALPHA
! C                       16=BETA

! C                       17=GAMMA
! C                       18=CLAP
! C                       19=COBS
! C                       20=GLASS
! C                       21=CCTOR
! C                       22=ADTOR
! C                       23=AETOR
! C                       24=AFTOR
! C                       25=AGTOR
! C                       26=AC
! C                       27=AH
! C                       28=AI
! C                       29=AJ
! C                       30=AK
! C                       31=AL
! C                       32=THOAL
! C                       33=ZD
! C                       34=PIVX
! C                       35=PIVY
! C                       36=PIVZ
! C                       37=GDX
! C                       38=GDX
! C                       39=GDX
! C                       40=GALPHA
! C                       41=GBETA
! C                       42=GGAMMA
! C                       43=GRT
! C                       44=COATING
! C     FOR THOAL NW1 IS STARTING SURFACE NUMBER
! C     FOR THOAL NW2 IS STOPPING SURFACE NUMBER
! C     FOR THOAL NW3 IS MULTIPLICATIVE TERM
! C     FOR THOAL NW4 IS ADDITIVE TERM
! C     FOR THOAL NW5 IS SOURCE CONFIGURATION FLAG
integer, parameter :: ID_PICKUP_RAD  = 1
integer, parameter :: ID_PICKUP_CURV = 2
integer, parameter :: ID_PICKUP_THIC = 3
integer, parameter :: ID_PICKUP_GLASS = 20  ! PIKUP array J for GLASS (pickup_manager kind table)

end module zoa_ui
