Program test
!
  Use kind_parameters_mod
  Use command_line_argument_data_mod
  Use statistical_math_data_mod
  Use coeff_data_mod
  Use mcnp_data_mod
!
  Use gye_data_mod
!
  Implicit None
!
  Integer(KIND=ikind), Parameter :: MAX_BC = 3
!
  Integer(KIND=ikind)                               :: ind, energy, particle, organ, gender, bc, LU
  Real(KIND=rkind)                                  :: temp, mr1, sr1, mr2, sr2
  Real(KIND=rkind), Allocatable, Dimension(:)       :: ZDO1M, ZDO1S
  Real(KIND=rkind), Allocatable, Dimension(:,:)     :: F2M, F2S, WF2M, WF2S, W2M, W2S, DO2M, DO2S, WDO2M, WDO2S, GYE2M, GYE2S, B2M, B2S
  Real(KIND=rkind), Allocatable, Dimension(:,:,:)   :: expt_mean, expt_std, ADO3M, ADO3S
  Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: CD4M, CD4S, F4M, F4S, WF4M, WF4S, D4M, D4S, WD4M, WD4S, C4M, C4S
  Character(LEN=1024)                               :: DIR, FILE, cp
  Logical                                           :: Success, Error, debug = .true.
!
  Type ( Command_Line_Argument_Data )               :: CLAD
  Type ( Coeff_Data )                               :: CD
  Type ( MCNP_Data )                                :: MD
  Type ( GyE_Data )                                 :: GD
!
  Type ( Statistical_Math_Data_4 )                  :: C
  Type ( Statistical_Math_Data_3 )                  :: T, Y
  Type ( Statistical_Math_Data_2 )                  :: B
  Type ( Statistical_Math_Data_1 )                  :: S, X
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Allocate data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( expt_mean ( CD%get_Number_Genders(), GD%get_Max_Organs(), MAX_BC ), source=0.0_rkind )
  Allocate ( expt_std  ( CD%get_Number_Genders(), GD%get_Max_Organs(), MAX_BC ), source=0.0_rkind )
!
  Allocate ( W2M  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles() ), source=0.0_rkind )
  Allocate ( W2S  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles() ), source=0.0_rkind )
!
! F2M/F2S allocated by MD%
!
  Allocate ( WF2M  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles() ), source=0.0_rkind )
  Allocate ( WF2S  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles() ), source=0.0_rkind )
!
  Allocate ( F4M   ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( F4S   ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( WF4M  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( WF4S  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
!
  Allocate ( D4M   ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( D4S   ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( WD4M  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( WD4S  ( CD%get_MAX_Number_Energies(), CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
!
  Allocate ( DO2M  ( CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( DO2S  ( CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( WDO2M ( CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( WDO2S ( CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
!
  Allocate ( ADO3M ( CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( ADO3S ( CD%get_Number_Particles(), CD%get_Number_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( ZDO1M ( CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( ZDO1S ( CD%get_Number_Genders() ), source=0.0_rkind )
!
  Allocate ( GYE2M ( GD%get_Max_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
  Allocate ( GYE2S ( GD%get_Max_Organs(), CD%get_Number_Genders() ), source=0.0_rkind )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! GyE expected data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! GCR GyE expected data
!
  expt_mean (CD%get_Male_Index(),  GD%get_BFO_Index(),     1) =           783773034.838752269744873_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_BFO_Index(),     1) =              391326.521461512835231_rkind
  expt_mean (CD%get_Female_Index(),GD%get_BFO_Index(),     1) =           766725805.636434912681580_rkind
  expt_std  (CD%get_Female_Index(),GD%get_BFO_Index(),     1) =              397349.197822624701075_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_SKIN_Index(),    1) =           707424347.799213171005249_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_SKIN_Index(),    1) =              556973.664657206041738_rkind
  expt_mean (CD%get_Female_Index(),GD%get_SKIN_Index(),    1) =           696492509.736018180847168_rkind
  expt_std  (CD%get_Female_Index(),GD%get_SKIN_Index(),    1) =              563672.532702082418837_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_LENS_Index(),    1) =                   0.000000000000000_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_LENS_Index(),    1) =                   0.000000000000000_rkind
  expt_mean (CD%get_Female_Index(),GD%get_LENS_Index(),    1) =                   0.000000000000000_rkind
  expt_std  (CD%get_Female_Index(),GD%get_LENS_Index(),    1) =                   0.000000000000000_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_HEART_Index(),   1) =           785318758.090352416038513_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_HEART_Index(),   1) =              528824.199940968770534_rkind
  expt_mean (CD%get_Female_Index(),GD%get_HEART_Index(),   1) =           757939639.813633680343628_rkind
  expt_std  (CD%get_Female_Index(),GD%get_HEART_Index(),   1) =              593533.671661274856888_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_CNS_Index(),     1) =           381769895.904167592525482_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_CNS_Index(),     1) =              280134.083152838749811_rkind
  expt_mean (CD%get_Female_Index(),GD%get_CNS_Index(),     1) =           374423498.665826439857483_rkind
  expt_std  (CD%get_Female_Index(),GD%get_CNS_Index(),     1) =              302623.420710670587141_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_CNSzgt10_Index(),1) =            20165174.036882936954498_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_CNSzgt10_Index(),1) =               11890.186025216211419_rkind
  expt_mean (CD%get_Female_Index(),GD%get_CNSzgt10_Index(),1) =            19768785.621848728507757_rkind
  expt_std  (CD%get_Female_Index(),GD%get_CNSzgt10_Index(),1) =               11476.319518434718702_rkind
!
! SPE GyE expected data
!
  expt_mean (CD%get_Male_Index(),  GD%get_BFO_Index(),     2) =        304401688822.968688964843750_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_BFO_Index(),     2) =            91019823.328437373042107_rkind
  expt_mean (CD%get_Female_Index(),GD%get_BFO_Index(),     2) =        321175032753.553771972656250_rkind
  expt_std  (CD%get_Female_Index(),GD%get_BFO_Index(),     2) =           124541704.614944949746132_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_SKIN_Index(),    2) =        618333690048.764282226562500_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_SKIN_Index(),    2) =            60392372.736168622970581_rkind
  expt_mean (CD%get_Female_Index(),GD%get_SKIN_Index(),    2) =        628719423428.970336914062500_rkind
  expt_std  (CD%get_Female_Index(),GD%get_SKIN_Index(),    2) =            60804230.706868894398212_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_LENS_Index(),    2) =                   0.000000000000000_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_LENS_Index(),    2) =                   0.000000000000000_rkind
  expt_mean (CD%get_Female_Index(),GD%get_LENS_Index(),    2) =                   0.000000000000000_rkind
  expt_std  (CD%get_Female_Index(),GD%get_LENS_Index(),    2) =                   0.000000000000000_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_HEART_Index(),   2) =        285558336400.866821289062500_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_HEART_Index(),   2) =           882043572.921368598937988_rkind
  expt_mean (CD%get_Female_Index(),GD%get_HEART_Index(),   2) =        315277624017.003295898437500_rkind
  expt_std  (CD%get_Female_Index(),GD%get_HEART_Index(),   2) =          1014647000.939423680305481_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_CNS_Index(),     2) =        261666173339.487200000000000_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_CNS_Index(),     2) =           260454492.180018800000000_rkind
  expt_mean (CD%get_Female_Index(),GD%get_CNS_Index(),     2) =        275228927893.241800000000000_rkind
  expt_std  (CD%get_Female_Index(),GD%get_CNS_Index(),     2) =           340163419.944660400000000_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_CNSzgt10_Index(),2) =                   0.000000000000000_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_CNSzgt10_Index(),2) =                   0.000000000000000_rkind
  expt_mean (CD%get_Female_Index(),GD%get_CNSzgt10_Index(),2) =                   0.000000000000000_rkind
  expt_std  (CD%get_Female_Index(),GD%get_CNSzgt10_Index(),2) =                   0.000000000000000_rkind
!
! GCR00 GyE expected data
!
  expt_mean (CD%get_Male_Index(),  GD%get_BFO_Index(),     3) =           783772636.884755611419678_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_BFO_Index(),     3) =              391325.888237208942883_rkind
  expt_mean (CD%get_Female_Index(),GD%get_BFO_Index(),     3) =           766725405.701277136802673_rkind
  expt_std  (CD%get_Female_Index(),GD%get_BFO_Index(),     3) =              397348.427702985878568_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_SKIN_Index(),    3) =           707424056.845696687698364_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_SKIN_Index(),    3) =              556974.166551433969289_rkind
  expt_mean (CD%get_Female_Index(),GD%get_SKIN_Index(),    3) =           696492218.707124829292297_rkind
  expt_std  (CD%get_Female_Index(),GD%get_SKIN_Index(),    3) =              563673.142731813481078_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_LENS_Index(),    3) =                   0.000000000000000_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_LENS_Index(),    3) =                   0.000000000000000_rkind
  expt_mean (CD%get_Female_Index(),GD%get_LENS_Index(),    3) =                   0.000000000000000_rkind
  expt_std  (CD%get_Female_Index(),GD%get_LENS_Index(),    3) =                   0.000000000000000_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_HEART_Index(),   3) =           785318330.901659488677979_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_HEART_Index(),   3) =              528823.023062588181347_rkind
  expt_mean (CD%get_Female_Index(),GD%get_HEART_Index(),   3) =           757939230.410135269165039_rkind
  expt_std  (CD%get_Female_Index(),GD%get_HEART_Index(),   3) =              593531.627283210516907_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_CNS_Index(),     3) =           381769659.197783768177032_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_CNS_Index(),     3) =              280134.128821874968708_rkind
  expt_mean (CD%get_Female_Index(),GD%get_CNS_Index(),     3) =           374423273.356688261032104_rkind
  expt_std  (CD%get_Female_Index(),GD%get_CNS_Index(),     3) =              302623.541964346601162_rkind
  expt_mean (CD%get_Male_Index(),  GD%get_CNSzgt10_Index(),3) =            20165204.392111733555794_rkind
  expt_std  (CD%get_Male_Index(),  GD%get_CNSzgt10_Index(),3) =               11890.198223352505011_rkind
  expt_mean (CD%get_Female_Index(),GD%get_CNSzgt10_Index(),3) =            19768819.895742047578096_rkind
  expt_std  (CD%get_Female_Index(),GD%get_CNSzgt10_Index(),3) =               11476.340009208191987_rkind
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get coeff directory
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Error = CLAD%Command_line_Argument ( 1, DIR )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get MCTAL file name
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Error = CLAD%Command_line_Argument ( 2, FILE )
  ind = index ( trim(FILE), '.m' )
  If ( ind .eq. 0 ) Then
     Write (*,*) 'No MCTAL file name given'
     Write (*,*) '   % gye_data-test <where the Sato Coeffs are> <MCTAL file name>'
     Error Stop "Abort Program"
  End If
  bc = 0_ikind
  If ( FILE(ind-3_ikind:ind-1_ikind) .eq. 'gcr' ) bc = 1_ikind
  If ( FILE(ind-3_ikind:ind-1_ikind) .eq. 'spe' ) bc = 2_ikind
  If ( FILE(ind-3_ikind:ind-1_ikind) .eq. 'r00' ) bc = 3_ikind
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Read Coeff Data (MeV,[pSv|pGy|pGy]*cm^2)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call CD%Get_Coeff_Data ( DIR, debug )
  C = CD%get_D()
  Call C%get_Mean ( C4M )
  Call C%get_STD  ( C4S )
!
! Tests for Get_Coeff_Data and get_D
!
  If ( Any ( absolute ( CD%get_D_Mean(), C4M ) ) ) Error Stop "Get_Coeff_Data and get_D Mean failed"
  If ( Any ( absolute ( CD%get_D_STD (), C4S ) ) ) Error Stop "Get_Coeff_Data and get_D STD failed"
!
  If ( debug ) Then
     Open ( newunit=LU, file='CD_D_EPOG.dat', status='replace' )
     Do gender = 1, CD%get_Number_Genders()
        Do organ = 1, CD%get_Number_Organs()
           Write (LU,1)
           Do particle = 1, CD%get_Number_Particles()
              Do energy = 1, CD%get_Number_Energies(particle)
                 Write (LU,2) CD%get_Gender_Name(gender), CD%get_Organ_Name(organ,gender), CD%get_Particle_Name(particle), CD%get_Energy(energy,particle),                                                           &
                                     CD%get_D_Mean(energy,particle,organ,gender), C4M(energy,particle,organ,gender),                 CD%get_D_STD(energy,particle,organ,gender), C4S(energy,particle,organ,gender),  &
                      .not. absolute(CD%get_D_Mean(energy,particle,organ,gender), C4M(energy,particle,organ,gender)), .not. absolute(CD%get_D_STD(energy,particle,organ,gender), C4S(energy,particle,organ,gender))
              End Do
              T = CD%get_D_Reduce_E()
              Call T%get_mean(particle,organ,gender,mr1)
              Call T%get_std (particle,organ,gender,sr1)
              Y = C%Sum_Reduce_43(.true.,.false.,.false.,.false.)
              Call Y%get_mean(particle,organ,gender,mr2)
              Call Y%get_std (particle,organ,gender,sr2)
              Write (LU,3) CD%get_Gender_Name(gender), CD%get_Organ_Name(organ,gender), CD%get_Particle_Name(particle), 'Total', mr1, sr1, mr2, sr2
           End Do
           Write (LU,*)
        End Do
        Write (LU,*)
     End Do
     Close ( unit=LU )
  End If
!           123456 12345678901234567890 1234 12345678901234 12345678901234 12345678901234 12345678901234 12345678901234 1 1
1 Format ( 'Gender Sato Organ Name      Part Energy          Coefficient M  get_D Coeff M  Coefficient S  get_D Coeff S Compare' )
2 Format ( a6, 1x, a20, 1x,          a4, 1x, 1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   L1, 1x, L1 )
3 Format ( a6, 1x, a20, 1x,          a4, 1x, a14,     1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7                   )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Read MCTAL file (MeV,particles/cm^2)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call MD%Get_MCNP_Data ( FILE, 0_ikind, debug )
  B = MD%get_Flux (     )
  Call B%get_Mean ( B2M )
  Call B%get_STD  ( B2S )
!
! Tests for Get_MCNP_Data and get_Flux
!
  If ( Any ( absolute ( MD%get_Flux_Mean(), B2M ) ) ) Error Stop "Get_MCNP_Data and get_Flux Mean failed"
  If ( Any ( absolute ( MD%get_Flux_STD (), B2S ) ) ) Error Stop "Get_MCNP_Data and get_Flux STD failed"
!
  If ( debug ) Then
     Open ( newunit=LU, file='MD_Flux_EP.dat', status='replace' )
     Do particle = 1, MD%get_Number_Particles()
        Write (LU,7)
        Do energy = 1, MD%get_Number_Energies(particle)
           Write (LU,8) MD%get_ZAID(particle), MD%get_Energy(energy,particle), &
                               MD%get_Flux_Mean(energy,particle), B2M(energy,particle),                 MD%get_Flux_STD(energy,particle), B2S(energy,particle),  &
                .not. absolute(MD%get_Flux_Mean(energy,particle), B2M(energy,particle)), .not. absolute(MD%get_Flux_STD(energy,particle), B2S(energy,particle))
        End Do
        S = MD%get_Flux_Reduce_Energy()
        Call S%get_mean(particle,mr1)
        Call S%get_std (particle,sr1)
        X = B%Sum_Reduce_21(.true.,.false.)
        Call X%get_mean(particle,mr2)
        Call X%get_std (particle,sr2)
        Write (LU,9) MD%get_ZAID(particle), 'Total',  mr1, sr1, mr2, sr2
     End Do
     Close ( unit=LU )
  End If
!           12345 12345678901234 12345678901234 12345678901234 12345678901234 12345678901234 1 1
7 Format ( 'Part   Energy         Flux Mean     get_Flux Mean   Flux Std Dev   get_Flux STD  Compare' )
8 Format ( i5, 1x, 1pe14.7, 1x,  1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7,       L1, 1x, L1 )
9 Format ( i5, 1x, a14,     1x,  1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7                   )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Test dimensional values
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( bc .eq. 2_ikind ) Then
     If ( MD%get_Number_Particles() .ne. 6                         ) Error Stop "Coefficients and MCNP number of particles are not equal"
  Else
     If ( MD%get_Number_Particles() .ne. CD%get_Number_Particles() ) Error Stop "Coefficients and MCNP number of particles are not equal"
  End If
  Do particle = 1, MD%get_Number_Particles()
     Write ( cp, '(i7)' ) particle
     If ( MD%get_Number_Energies(particle) .ne. CD%get_Number_Energies(particle) ) Error Stop "Coefficients and MCNP number of energies are not equal for particle " // trim(cp) // ' or ' // CD%get_Particle_Name(particle)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Generate GyE data (pGy)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Success = GD%Generate_Data ( DIR, FILE, 0_ikind, debug )
  If ( .not. Success ) Then
     Error Stop "GD%Generate_Data failed"
  End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write out Flux, Weights, and Weighted Flux
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( debug ) Then
     Open ( newunit=LU, file='GD_W_Flux_EP.dat', status='replace' )
     Do particle = 1, MD%get_Number_Particles()
        Write (LU,4)
        Do energy = 1, MD%get_Number_Energies(particle)
           Write (LU,5) MD%get_ZAID(particle), MD%get_Energy(energy,particle), CD%get_Particle_Name(particle), GD%get_Flux_Mean  (energy,particle), GD%get_Flux_STD  (energy,particle), &
                                                                                                               GD%get_Weight_Mean(energy,particle), GD%get_Weight_STD(energy,particle), &
                                                                                                               GD%get_W_Flux_Mean(energy,particle), GD%get_W_Flux_STD(energy,particle)
        End Do
        Write (LU,*)
     End Do
     Close ( unit=LU )
  End If
!           12345 12345678901234 1234 12345678901234 12345678901234 12345678901234 12345678901234 12345678901234 12345678901234
4 Format ( 'Part      Energy     Part   Flux Mean       Flux STD     Weight Mean     Weight STD    W_Flux Mean     W_Flux STD' )
5 Format (  i5, 1x, 1pe14.7, 1x, a4, 1x, 1pe14.7, 1x, 1pe14.7, 1x,  1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7       )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write out Dose and Weighted Dose
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( debug ) Then
     Open ( newunit=LU, file='GD_W_D_EPOG.dat', status='replace' )
     Do gender = 1, CD%get_Number_Genders()
        Do organ = 1, CD%get_Number_Organs()
           Write (LU,10)
           Do particle = 1, MD%get_Number_Particles()
              Do energy = 1, MD%get_Number_Energies(particle)
                 Write (LU,11) CD%get_Gender_Name(gender), CD%get_Organ_Name(organ,gender), CD%get_Particle_Name(particle), MD%get_Energy(energy,particle), GD%get_D_Mean  (energy,particle,organ,gender), GD%get_D_STD   (energy,particle,organ,gender), &
                                                                                                                                                            GD%get_W_D_Mean(energy,particle,organ,gender), GD%get_W_D_STD (energy,particle,organ,gender)
              End Do
              Write (LU,*)
           End Do
           Write (LU,*)
        End Do
        Write (LU,*)
     End Do
     Close ( unit=LU )
  End If
!            123456 12345678901234567890 1234 12345678901234 12345678901234 12345678901234 12345678901234 12345678901234
10 Format ( 'Gender Sato Organ Name      Part     Energy       Dose Mean       Dose STD     W Dose Mean     W Dose STD' )
11 Format ( a6, 1x, a20, 1x,             a4, 1x, 1pe14.7, 1x, 1pe14.7, 1x,  1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7       )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write out Organ Dose and weighted Organ Dose by gender
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( debug ) Then
     Open ( newunit=LU, file='GD_W_D_Organ_OG.dat', status='replace' )
     Do gender = 1, CD%get_Number_Genders()
        Write (LU,12)
        Do organ = 1, GD%get_Max_Organs()
           Write (LU,13) CD%get_Gender_Name(gender), GD%get_GyE_Organ(organ), GD%get_D_Organ_Mean  (organ,gender), GD%get_D_Organ_STD  (organ,gender), &
                                                                              GD%get_W_D_Organ_Mean(organ,gender), GD%get_W_D_Organ_STD(organ,gender)
        End Do
        Write (LU,*)
     End Do
     Close ( unit=LU )
  End If
!            123456 12345678 12345678901234 12345678901234 12345678901234 12345678901234
12 Format ( 'Gender GYE Organ   Dose Mean      Dose STD     W Dose Mean     W Dose STD' )
13 Format ( a6, 1x, a8, 1x,  1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7, 1x,   1pe14.7       )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Write out Gray Equivalent by gender
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Open ( newunit=LU, file='GD_GyE_OG.dat', status='replace' )
  Do organ = 1, GD%get_Max_Organs()
     Write (LU,'(a,a8,2(1x,a6,1x,a20,2(1x,1pe14.7)))') 'GyE: ', GD%get_GyE_Organ(organ), ( CD%get_Gender_Name(gender), CD%get_Organ_Name(GD%get_Organ_Index(organ),gender), GD%get_GyE_Mean(organ,gender), GD%get_GyE_STD (organ,gender), gender=1,CD%get_Number_Genders() )
  End Do
  Close ( unit=LU )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Testing output
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, GD%get_Max_Organs()
        If ( absolute ( GD%get_GyE_Mean(organ,gender), expt_mean(gender,organ,bc) ) ) Then
           Write (*,'(a,a8,1x,a6,3(1x,1pe22.15))') 'Organ, Gender, values: ', GD%get_GyE_Organ(organ), CD%get_Gender_Name(gender), GD%get_GyE_Mean(organ,gender), expt_mean(gender,organ,bc), (expt_mean(gender,organ,bc)-GD%get_GyE_Mean(organ,gender))/expt_mean(gender,organ,bc)
           Error Stop "GYE mean failed"
        End If
        If ( absolute ( GD%get_GyE_STD (organ,gender),  expt_std (gender,organ,bc) ) ) Then
           Write (*,'(a,a8,1x,a6,3(1x,1pe22.15))') 'Organ, Gender, values: ', GD%get_GyE_Organ(organ), CD%get_Gender_Name(gender), GD%get_GyE_STD (organ,gender), expt_std (gender,organ,bc), (expt_std (gender,organ,bc)-GD%get_GyE_STD (organ,gender))/expt_std (gender,organ,bc)
           Error Stop "GYE std failed"
        End If
     End Do
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate GD%GyE by hand
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! Get dose coefficients
!
  CD4M = CD%get_D_Mean()
  CD4S = CD%get_D_STD ()
!
! Get the MCNP fluxes
!
  F2M = MD%get_Flux_Mean()
  F2S = MD%get_Flux_STD ()
!
! Test the MCNP fluxes
!
  If ( Any ( absolute ( GD%get_Flux_Mean(), F2M ) ) ) Error Stop "GD%Get_Flux_Mean failed"
  If ( Any ( absolute ( GD%get_Flux_STD (), F2S ) ) ) Error Stop "GD%Get_Flux_STD failed"
!
! Set the weights
!
  Do particle = 1, MD%get_Number_Particles()
     If ( particle .eq. 1_ikind ) Then
        Do energy = 1, CD%get_MAX_Number_Energies()
           If ( MD%get_Energy(energy,particle) .le. 1.0_rkind ) Then
              W2M(energy,particle) = 1.0_rkind
           Else If ( MD%get_Energy(energy,particle) .lt. 5.0_rkind ) Then
              W2M(energy,particle) = 6.0_rkind
           Else
              W2M(energy,particle) = 3.5_rkind
           End If
        End Do
     Else If ( particle .eq. 2_ikind  .or.  particle .eq. 3_ikind  .or.  particle .eq. 4_ikind ) Then
        W2M(:,particle) = 1.5_rkind
     Else
        W2M(:,particle) = 2.5_rkind
     End If
  End Do
!
! Test Weights
!
  If ( Any ( absolute ( GD%get_Weight_Mean(), W2M ) ) ) Error Stop "GD%get_Weight_Mean Failed"
  If ( Any ( absolute ( GD%get_Weight_STD (), W2S ) ) ) Error Stop "GD%get_Weight_STD Failed"
!
! Do the statistical_math_4 calculations to get the weighted fluxes
!
  WF2M = F2M * W2M
  Where     ( F2M .eq. 0.0_rkind )
     WF2S = 0.0_rkind
  ElseWhere ( W2M .eq. 0.0_rkind )
     WF2S = 0.0_rkind
  ElseWhere ( F2M .ne. 0.0_rkind  .and.  W2M .ne. 0.0_rkind )
     WF2S = WF2M * SQRT ( (F2S/F2M)**2 + (W2S/W2M)**2 )
  End Where
!
! Test Weighted Flux
!
  If ( Any ( absolute ( GD%get_W_Flux_Mean(), WF2M ) ) ) Error Stop "GD%get_W_Flux_Mean Failed"
  If ( Any ( absolute ( GD%get_W_Flux_STD (), WF2S ) ) ) Error Stop "GD%get_W_Flux_STD Failed"
!
! Convert Flux 2D arrays to 4D arrays
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        F4M(:,:,organ,gender) = F2M
        F4S(:,:,organ,gender) = F2S
     End Do
  End Do
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        WF4M(:,:,organ,gender) = WF2M
        WF4S(:,:,organ,gender) = WF2S
     End Do
  End Do
!
! Calculate Unweighted Dose
!
  D4M = F4M * CD4M
  Where      ( F4M .eq. 0.0_rkind )
     D4S = 0.0_rkind
  ElseWhere ( CD4M .eq. 0.0_rkind )
     D4S = 0.0_rkind
  ElseWhere ( F4M .ne. 0.0_rkind  .and.  CD4M .ne. 0.0_rkind )
     D4S = D4M * SQRT((F4S/F4M)**2+(CD4S/CD4M)**2)
  End Where
!
! Test Unweighted Dose
!
  If ( Any ( absolute ( GD%get_D_Mean  (), D4M  ) ) ) Error Stop "GD%get_D_Mean Failed"
  If ( Any ( absolute ( GD%get_D_STD   (), D4S  ) ) ) Error Stop "GD%get_D_STD Failed"
!
! Calculate Weighted Dose
!
  WD4M = WF4M * CD4M
  Where      ( WF4M .eq. 0.0_rkind )
     WD4S = 0.0_rkind
  ElseWhere ( CD4M .eq. 0.0_rkind )
     WD4S = 0.0_rkind
  ElseWhere ( WF4M .ne. 0.0_rkind  .and.  CD4M .ne. 0.0_rkind )
     WD4S = WD4M * SQRT((WF4S/WF4M)**2+(CD4S/CD4M)**2)
  End Where
!
! Test Weighted Dose
!
  If ( Any ( absolute ( GD%get_W_D_Mean(), WD4M ) ) ) Error Stop "GD%get_W_D_Mean Failed"
  If ( Any ( absolute ( GD%get_W_D_STD (), WD4S ) ) ) Error Stop "GD%get_W_D_STD Failed"
!
! Calculating unweighted organ dose (GD%D_Organ) = DO2M/S
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        DO2M(organ,gender) = sum(D4M(:,:,organ,gender))
     End Do
  End Do
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        temp = 0.0_rkind
        Do particle = 1, CD%get_Number_Particles()
           Do energy = 1, CD%get_Number_Energies(particle)
              temp = SQRT((D4S(energy,particle,organ,gender))**2+temp**2)
           End Do
        End Do
        DO2S(organ,gender) = temp
     End Do
  End Do
!
! Test Organ Dose
!
  If ( Any ( absolute ( GD%get_D_Organ_Mean(), DO2M  ) ) ) Error Stop "GD%get_D_Organ_Mean Failed"
  If ( Any ( absolute ( GD%get_D_Organ_STD (), DO2S  ) ) ) Error Stop "GD%get_D_Organ_STD Failed"
!
! Calculating weighted organ dose (GD%W_D_Organ) = WDO2M/S
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        WDO2M(organ,gender) = sum(WD4M(:,:,organ,gender))
     End Do
  End Do
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        temp = 0.0_rkind
        Do particle = 1, CD%get_Number_Particles()
           Do energy = 1, CD%get_Number_Energies(particle)
              temp = SQRT((WD4S(energy,particle,organ,gender))**2+temp**2)
           End Do
        End Do
        WDO2S(organ,gender) = temp
     End Do
  End Do
!
! Test Weighted Organ Dose
!
  If ( Any ( absolute ( GD%get_W_D_Organ_Mean(), WDO2M  ) ) ) Error Stop "GD%get_D_Organ_Mean Failed"
  If ( Any ( absolute ( GD%get_W_D_Organ_STD (), WDO2S  ) ) ) Error Stop "GD%get_D_Organ_STD Failed"
!
! Calculating unweighted organ dose (GD%D_Organ_allz) = ADO3M/S
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        Do particle = 1, CD%get_Number_Particles()
           ADO3M(particle,organ,gender) = sum(D4M(:,particle,organ,gender))
        End Do
     End Do
  End Do
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, CD%get_Number_Organs()
        Do particle = 1, CD%get_Number_Particles()
           temp = 0.0_rkind
           Do energy = 1, CD%get_Number_Energies(particle)
              temp = SQRT((D4S(energy,particle,organ,gender))**2+temp**2)
           End Do
           ADO3S(particle,organ,gender) = temp
        End Do
     End Do
  End Do
!
! Test unweighted Organ Dose with Z>10
!
  If ( Any ( absolute ( GD%get_D_Organ_allz_Mean(), ADO3M  ) ) ) Error Stop "GD%get_D_Organ_allz_Mean Failed"
  If ( Any ( absolute ( GD%get_D_Organ_allz_STD (), ADO3S  ) ) ) Error Stop "GD%get_D_Organ_allz_STD Failed"
!
! Calculating unweighted organ dose with Z>10 (GD%D_Organ_zgt10) = ZDO1M/S
!
  Do gender = 1, CD%get_Number_Genders()
     organ = GD%get_Organ_Index(GD%get_CNSzgt10_Index())
     temp = 0.0_rkind
     If ( MD%get_Number_Particles() .gt. 10_ikind ) Then
        Do particle = 1, CD%get_Number_Particles()
           If ( MD%get_ZAID(particle)/1000_ikind .gt. 10_ikind ) Then
              temp = temp + sum(D4M(:,particle,organ,gender))
           End If
        End Do
     End If
     ZDO1M(gender) = temp
  End Do
!
  Do gender = 1, CD%get_Number_Genders()
     organ = GD%get_Organ_Index(GD%get_CNSzgt10_Index())
     temp = 0.0_rkind
     If ( MD%get_Number_Particles() .gt. 10_ikind ) Then
        Do particle = 1, CD%get_Number_Particles()
           If ( MD%get_ZAID(particle)/1000_ikind .gt. 10_ikind ) Then
              Do energy = 1, CD%get_Number_Energies(particle)
                 temp = SQRT((D4S(energy,particle,organ,gender))**2+temp**2)
              End Do
           End If
        End Do
     End If
     ZDO1S(gender) = temp
  End Do
!
! Test unweighted Organ Dose with Z>10
!
  If ( Any ( absolute ( GD%get_D_Organ_zgt10_Mean(), ZDO1M  ) ) ) Error Stop "GD%get_D_Organ_zgt10_Mean Failed"
  If ( Any ( absolute ( GD%get_D_Organ_zgt10_STD (), ZDO1S  ) ) ) Error Stop "GD%get_D_Organ_zgt10_STD Failed"
!
! Calculate GYE (GD%GyE) = GYE2M/S
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, GD%get_Max_Organs()
        If ( GD%get_Organ_Index(organ) .gt. 0_ikind ) Then
           If ( organ .le. GD%get_Heart_Index() ) Then
              GYE2M(organ,gender) = WDO2M(GD%get_Organ_Index(organ),gender)
              GYE2S(organ,gender) = WDO2S(GD%get_Organ_Index(organ),gender)
           Else If ( organ .eq. GD%get_CNS_Index() ) Then
              GYE2M(organ,gender) = DO2M(GD%get_Organ_Index(organ),gender)
              GYE2S(organ,gender) = DO2S(GD%get_Organ_Index(organ),gender)
           Else
              GYE2M(organ,gender) = ZDO1M(gender)
              GYE2S(organ,gender) = ZDO1S(gender)
           End If
        End If
     End Do
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Testing calculated output against GD
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Do gender = 1, CD%get_Number_Genders()
     Do organ = 1, GD%get_Max_Organs()
        If ( absolute ( GYE2M(organ,gender), expt_mean(gender,organ,bc) ) ) Then
           Write (*,'(a,a20,1x,a6,3(1x,1pe22.15))') 'Organ, Gender, mean values: ', GD%get_GyE_Organ(organ), CD%get_Gender_Name(gender), GYE2M(organ,gender), expt_mean(gender,organ,bc), (expt_mean(gender,organ,bc)-GYE2M(organ,gender))/expt_mean(gender,organ,bc)
           Error Stop "Calculated GyE mean failed"
        End If
        If ( absolute ( GYE2S(organ,gender), expt_std (gender,organ,bc) ) ) Then
           Write (*,'(a,a20,1x,a6,3(1x,1pe22.15))') 'Organ, Gender, std  values: ', GD%get_GYE_Organ(organ), CD%get_Gender_Name(gender), GYE2S(organ,gender), expt_std (gender,organ,bc), (expt_std (gender,organ,bc)-GYE2S(organ,gender))/expt_std (gender,organ,bc)
           Error Stop "Calculated GyE std failed"
        End If
     End Do
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Everything passed
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Print *, 'Test passed.'
!
Contains
!
  elemental function absolute ( val, expect ) result ( failed )
!
    implicit none
!
    real(KIND=rkind), Intent(in) :: val, expect
    logical                      :: failed
    real(KIND=rkind)             :: re, tol
!
    tol = 1.0e-7_rkind
!
    if ( expect .ne. 0.0_rkind ) Then
       re = abs(val-expect)/expect
    else
       re = abs(val-expect)
    end if
!
    if ( re .le. tol ) then
       failed = .false.
    else
       failed = .true.
    end If
!
 end function absolute
!
End Program test
