Module gye_data_mod
!
! Unita of 
!    Flux    = particles/cm^2
!    W_Flux  = particles/cm^2
!    D       = pGy
!    W_D     = pGy
!    GyE     = pGyE
!
  Use kind_parameters_mod
  Use coeff_data_mod
  Use mcnp_data_mod
  Use statistical_math_data_mod
!
  Implicit None
!
  Private
  Public :: GyE_Data
!
  Integer(KIND=ikind), Parameter                        :: Max_Organs = 6
!                                                           Sato Organs: RBM          SKIN        None        Heart       Brain       Brain
  Integer(KIND=ikind), Parameter, Dimension(Max_Organs) :: GyE_Index = [ 1,           14,         0,          19,         12,         12         ]
  Integer(KIND=ikind), Parameter                        ::                BFO=1,       SKIN=2,     LENS=3,     HEART=4,    CNS=5,      CNSzgt10=6
  Character(LEN=8),    Parameter, Dimension(Max_Organs) :: GyE_Organ = [ "BFO     ",  "Skin    ", "Lens    ", "Heart   ", "CNS     ", "CNS-Z>10" ]
!
  Type GyE_Data
!
     Private
!
     Integer(KIND=ikind)                            :: Number_Genders
     Integer(KIND=ikind), Allocatable, Dimension(:) :: G, EP, OG, POG, EPOG   ! 1, 2, 2, 3, 4
!
     Character(LEN=1024), Allocatable, Dimension(:) :: Gender_Names           ! G
!
     Type ( Statistical_Math_Data_2 )  :: Weight                           ! [energy,particle]
     Type ( Statistical_Math_Data_2 )  :: Flux,       W_Flux               ! [energy,particle]
     Type ( Statistical_Math_Data_4 )  :: D,          W_D                  ! [energy,particle,organ,gender]
     Type ( Statistical_Math_Data_2 )  :: D_Organ,    W_D_Organ            ! [organ,gender]
!
     Type ( Statistical_Math_Data_3 )  :: D_Organ_allz                     ! [particle,organ,gender]
     Type ( Statistical_Math_Data_1 )  :: D_Organ_zgt10                    ! [gender]
!
     Type ( Statistical_Math_Data_2 )  :: GyE                              ! [organ,gender]
!
  Contains
!
    Procedure, Public  :: Generate_Data
!
    Procedure, Private :: Check_Energy
    Procedure, Private :: Create_Shapes
    Procedure, Private :: Weights
    Procedure, Private :: Unweighted_Flux,       Weighted_Flux
    Procedure, Private :: Unweighted_Dose,       Weighted_Dose
    Procedure, Private :: Unweighted_Organ_Dose, Weighted_Organ_Dose
    Procedure, Private :: Organ_Dose,            Organ_Dose_zgt10
    Procedure, Private :: Gray_Equivalent
!
    Procedure, Public  :: get_Number_Genders
    Procedure, Public  :: get_Gender_Name
    Procedure, Public  :: get_Max_Organs
    Procedure, Public  :: get_Organ_Index
    Procedure, Public  :: get_BFO_Index
    Procedure, Public  :: get_Skin_Index
    Procedure, Public  :: get_Lens_Index
    Procedure, Public  :: get_Heart_Index
    Procedure, Public  :: get_CNS_Index
    Procedure, Public  :: get_CNSzgt10_Index
    Procedure, Public  :: get_GyE_Organ
!
    Procedure, Private ::                           get_Weight_Mean_array,        get_Weight_Mean_element
    Generic,   Public  :: get_Weight_Mean        => get_Weight_Mean_array,        get_Weight_Mean_element
    Procedure, Private ::                           get_Flux_Mean_array,          get_Flux_Mean_element
    Generic,   Public  :: get_Flux_Mean          => get_Flux_Mean_array,          get_Flux_Mean_element
    Procedure, Private ::                           get_W_Flux_Mean_array,        get_W_Flux_Mean_element
    Generic,   Public  :: get_W_Flux_Mean        => get_W_Flux_Mean_array,        get_W_Flux_Mean_element
    Procedure, Private ::                           get_D_Mean_array,             get_D_Mean_element
    Generic,   Public  :: get_D_Mean             => get_D_Mean_array,             get_D_Mean_element
    Procedure, Private ::                           get_W_D_Mean_array,           get_W_D_Mean_element
    Generic,   Public  :: get_W_D_Mean           => get_W_D_Mean_array,           get_W_D_Mean_element
    Procedure, Private ::                           get_D_Organ_Mean_array,       get_D_Organ_Mean_element
    Generic,   Public  :: get_D_Organ_Mean       => get_D_Organ_Mean_array,       get_D_Organ_Mean_element
    Procedure, Private ::                           get_W_D_Organ_Mean_array,     get_W_D_Organ_Mean_element
    Generic,   Public  :: get_W_D_Organ_Mean     => get_W_D_Organ_Mean_array,     get_W_D_Organ_Mean_element
    Procedure, Private ::                           get_D_Organ_allz_Mean_array,  get_D_Organ_allz_Mean_element
    Generic,   Public  :: get_D_Organ_allz_Mean  => get_D_Organ_allz_Mean_array,  get_D_Organ_allz_Mean_element
    Procedure, Private ::                           get_D_Organ_zgt10_Mean_array, get_D_Organ_zgt10_Mean_element
    Generic,   Public  :: get_D_Organ_zgt10_Mean => get_D_Organ_zgt10_Mean_array, get_D_Organ_zgt10_Mean_element
    Procedure, Private ::                           get_GYE_Mean_array,           get_GYE_Mean_element
    Generic,   Public  :: get_GYE_Mean           => get_GYE_Mean_array,           get_GYE_Mean_element
!
    Procedure, Private ::                           get_Weight_STD_array,        get_Weight_STD_element
    Generic,   Public  :: get_Weight_STD         => get_Weight_STD_array,        get_Weight_STD_element
    Procedure, Private ::                           get_Flux_STD_array,          get_Flux_STD_element
    Generic,   Public  :: get_Flux_STD           => get_Flux_STD_array,          get_Flux_STD_element
    Procedure, Private ::                           get_W_Flux_STD_array,        get_W_Flux_STD_element
    Generic,   Public  :: get_W_Flux_STD         => get_W_Flux_STD_array,        get_W_Flux_STD_element
    Procedure, Private ::                           get_D_STD_array,             get_D_STD_element
    Generic,   Public  :: get_D_STD              => get_D_STD_array,             get_D_STD_element
    Procedure, Private ::                           get_W_D_STD_array,           get_W_D_STD_element
    Generic,   Public  :: get_W_D_STD            => get_W_D_STD_array,           get_W_D_STD_element
    Procedure, Private ::                           get_D_Organ_STD_array,       get_D_Organ_STD_element
    Generic,   Public  :: get_D_Organ_STD        => get_D_Organ_STD_array,       get_D_Organ_STD_element
    Procedure, Private ::                           get_W_D_Organ_STD_array,     get_W_D_Organ_STD_element
    Generic,   Public  :: get_W_D_Organ_STD      => get_W_D_Organ_STD_array,     get_W_D_Organ_STD_element
    Procedure, Private ::                           get_D_Organ_allz_STD_array,  get_D_Organ_allz_STD_element
    Generic,   Public  :: get_D_Organ_allz_STD   => get_D_Organ_allz_STD_array,  get_D_Organ_allz_STD_element
    Procedure, Private ::                           get_D_Organ_zgt10_STD_array, get_D_Organ_zgt10_STD_element
    Generic,   Public  :: get_D_Organ_zgt10_STD  => get_D_Organ_zgt10_STD_array, get_D_Organ_zgt10_STD_element
    Procedure, Private ::                           get_GYE_STD_array,           get_GYE_STD_element
    Generic,   Public  :: get_GYE_STD            => get_GYE_STD_array,           get_GYE_STD_element
!
  End Type GyE_Data
!
  Interface
!
!****************************************************************************************************
! Generate the GYE values
!****************************************************************************************************
!
     Module Function Generate_Data ( GD, DIR, FILE, Tally_Num, debug ) Result ( Success )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Character(LEN=*),    Intent(in)    :: DIR, FILE
       Integer(KIND=ikind), Intent(in)    :: Tally_Num
       Logical,             Intent(in)    :: debug
       Logical                            :: Success
     End Function Generate_Data
!
!****************************************************************************************************
! Processes to get GYE
!****************************************************************************************************
!
     Module Function Check_Energy ( GD, CD, MD ) Result ( pass_test )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Type ( Coeff_Data ), Intent(in)    :: CD
       Type ( MCNP_Data ),  Intent(inout) :: MD
       Logical                            :: pass_test
     End Function Check_Energy
!
     Module Subroutine Create_Shapes ( GD, CD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Type ( Coeff_Data ), Intent(in)    :: CD
     End Subroutine Create_Shapes
!
     Module Subroutine Weights ( GD, CD, MD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Type ( Coeff_Data ), Intent(in)    :: CD
       Type ( MCNP_Data ),  Intent(inout) :: MD
     End Subroutine Weights
!
     Module Subroutine Unweighted_Flux ( GD, MD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Type ( MCNP_Data ),  Intent(inout) :: MD
     End Subroutine Unweighted_Flux
!
     Module Subroutine Weighted_Flux ( GD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
     End Subroutine Weighted_Flux
!
     Module Subroutine Unweighted_Dose ( GD, CD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Type ( Coeff_Data ), Intent(in)    :: CD
     End Subroutine Unweighted_Dose
!
     Module Subroutine Weighted_Dose ( GD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
     End Subroutine Weighted_Dose
!
     Module Subroutine Unweighted_Organ_Dose ( GD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
     End Subroutine Unweighted_Organ_Dose
!
     Module Subroutine Weighted_Organ_Dose ( GD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
     End Subroutine Weighted_Organ_Dose
!
     Module Subroutine Organ_Dose ( GD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
     End Subroutine Organ_Dose
!
     Module Subroutine Organ_Dose_zgt10 ( GD, CD, MD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Type ( Coeff_Data ), Intent(in)    :: CD
       Type ( MCNP_Data ),  Intent(inout) :: MD
     End Subroutine Organ_Dose_zgt10
!
     Module Subroutine Gray_Equivalent ( GD, CD )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Type ( Coeff_Data ), Intent(in)    :: CD
     End Subroutine Gray_Equivalent
!
!****************************************************************************************************
! get the number of genders
!****************************************************************************************************
!
     Module Function get_Number_Genders ( GD ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind)                :: num
     End Function get_Number_Genders
!
     Module Function get_Gender_Name ( GD, pidx ) Result ( name )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: pidx
       Character(LEN=6)                   :: name
     End Function get_Gender_Name
!
!****************************************************************************************************
! get the number of organs
!****************************************************************************************************
!
     Module Function get_Max_Organs ( GD ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind)                :: num
     End Function get_Max_Organs
!
!****************************************************************************************************
! get indices
!****************************************************************************************************
!
     Module Function get_Organ_Index ( GD, indx ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: indx
       Integer(KIND=ikind)                :: num
     End Function get_Organ_Index
!
     Module Function get_BFO_Index ( GD ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind)                :: num
     End Function get_BFO_Index
!
     Module Function get_Skin_Index ( GD ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind)                :: num
     End Function get_Skin_Index
!
     Module Function get_Lens_Index ( GD ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind)                :: num
     End Function get_Lens_Index
!
     Module Function get_Heart_Index ( GD ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind)                :: num
     End Function get_Heart_Index
!
     Module Function get_CNS_Index ( GD ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind)                :: num
     End Function get_CNS_Index
!
     Module Function get_CNSzgt10_Index ( GD ) Result ( num )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind)                :: num
     End Function get_CNSzgt10_Index
!
!****************************************************************************************************
! get GYE organ name
!****************************************************************************************************
!
     Module Function get_GyE_Organ ( GD, indx ) Result ( name )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: indx
       Character(LEN=8)                   :: name
     End Function get_GyE_Organ
!
!****************************************************************************************************
! get Weights
!****************************************************************************************************
!
     Module Function get_Weight_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_Weight_Mean_array
!
     Module Function get_Weight_Mean_element ( GD, energy, particle ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle
       Real(KIND=rkind)                   :: element
     End    Function get_Weight_Mean_element
!
     Module Function get_Weight_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_Weight_STD_array
!
     Module Function get_Weight_STD_element ( GD, energy, particle ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle
       Real(KIND=rkind)                   :: element
     End    Function get_Weight_STD_element
!
!****************************************************************************************************
! get Flux
!****************************************************************************************************
!
     Module Function get_Flux_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_Flux_Mean_array
!
     Module Function get_Flux_Mean_element ( GD, energy, particle ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle
       Real(KIND=rkind)                   :: element
     End    Function get_Flux_Mean_element
!
     Module Function get_Flux_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_Flux_STD_array
!
     Module Function get_Flux_STD_element ( GD, energy, particle ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle
       Real(KIND=rkind)                   :: element
     End    Function get_Flux_STD_element
!
!****************************************************************************************************
! get W_Flux
!****************************************************************************************************
!
     Module Function get_W_Flux_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_W_Flux_Mean_array
!
     Module Function get_W_Flux_Mean_element ( GD, energy, particle ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle
       Real(KIND=rkind)                   :: element
     End    Function get_W_Flux_Mean_element
!
     Module Function get_W_Flux_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_W_Flux_STD_array
!
     Module Function get_W_Flux_STD_element ( GD, energy, particle ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle
       Real(KIND=rkind)                   :: element
     End    Function get_W_Flux_STD_element
!
!****************************************************************************************************
! get D
!****************************************************************************************************
!
     Module Function get_D_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),                 Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: array
     End    Function get_D_Mean_array
!
     Module Function get_D_Mean_element ( GD, energy, particle, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle, organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_D_Mean_element
!
     Module Function get_D_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),                 Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: array
     End    Function get_D_STD_array
!
     Module Function get_D_STD_element ( GD, energy, particle, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle, organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_D_STD_element
!
!****************************************************************************************************
! get W_D
!****************************************************************************************************
!
     Module Function get_W_D_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),                 Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: array
     End    Function get_W_D_Mean_array
!
     Module Function get_W_D_Mean_element ( GD, energy, particle, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle, organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_W_D_Mean_element
!
     Module Function get_W_D_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),                 Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:,:,:) :: array
     End    Function get_W_D_STD_array
!
     Module Function get_W_D_STD_element ( GD, energy, particle, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: energy, particle, organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_W_D_STD_element
!
!****************************************************************************************************
! get D_Organ
!****************************************************************************************************
!
     Module Function get_D_Organ_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_D_Organ_Mean_array
!
     Module Function get_D_Organ_Mean_element ( GD, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_D_Organ_Mean_element
!
     Module Function get_D_Organ_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_D_Organ_STD_array
!
     Module Function get_D_Organ_STD_element ( GD, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_D_Organ_STD_element
!
!****************************************************************************************************
! get W_D_Organ
!****************************************************************************************************
!
     Module Function get_W_D_Organ_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_W_D_Organ_Mean_array
!
     Module Function get_W_D_Organ_Mean_element ( GD, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_W_D_Organ_Mean_element
!
     Module Function get_W_D_Organ_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_W_D_Organ_STD_array
!
     Module Function get_W_D_Organ_STD_element ( GD, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_W_D_Organ_STD_element
!
!****************************************************************************************************
! get D_Organ_allz
!****************************************************************************************************
!
     Module Function get_D_Organ_allz_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),               Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: array
     End    Function get_D_Organ_allz_Mean_array
!
     Module Function get_D_Organ_allz_Mean_element ( GD, particle, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: particle, organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_D_Organ_allz_Mean_element
!
     Module Function get_D_Organ_allz_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),               Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: array
     End    Function get_D_Organ_allz_STD_array
!
     Module Function get_D_Organ_allz_STD_element ( GD, particle, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: particle, organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_D_Organ_allz_STD_element
!
!****************************************************************************************************
! get D_Organ_zgt10
!****************************************************************************************************
!
     Module Function get_D_Organ_zgt10_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),           Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:) :: array
     End    Function get_D_Organ_zgt10_Mean_array
!
     Module Function get_D_Organ_zgt10_Mean_element ( GD, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: gender
       Real(KIND=rkind)                   :: element
     End    Function get_D_Organ_zgt10_Mean_element
!
     Module Function get_D_Organ_zgt10_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),           Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:) :: array
     End    Function get_D_Organ_zgt10_STD_array
!
     Module Function get_D_Organ_zgt10_STD_element ( GD, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: gender
       Real(KIND=rkind)                   :: element
     End    Function get_D_Organ_zgt10_STD_element
!
!****************************************************************************************************
! get GyE
!****************************************************************************************************
!
     Module Function get_GyE_Mean_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_GyE_Mean_array
!
     Module Function get_GyE_Mean_element ( GD, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_GyE_Mean_element
!
     Module Function get_GyE_STD_array ( GD ) Result ( array )
       Implicit None
       Class ( GyE_Data ),             Intent(inout) :: GD
       Real(KIND=rkind), Allocatable, Dimension(:,:) :: array
     End    Function get_GyE_STD_array
!
     Module Function get_GyE_STD_element ( GD, organ, gender ) Result ( element )
       Implicit None
       Class ( GyE_Data ),  Intent(inout) :: GD
       Integer(KIND=ikind), Intent(in)    :: organ, gender
       Real(KIND=rkind)                   :: element
     End    Function get_GyE_STD_element
!
!****************************************************************************************************
! End Interface
!****************************************************************************************************
!
  End Interface
!
End Module gye_data_mod
