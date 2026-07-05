Submodule ( gye_data_mod ) gye_data_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Main Routine
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Generate_Data
!
     Use coeff_data_mod
     Use mcnp_data_mod
!
     Type ( Coeff_Data ) :: CD
     Type ( MCNP_Data )  :: MD
!
! Set the success flag to false
!
     Success = .false.
!
! Get the Coefficient and MCNP data
!
     Call CD%Get_Coeff_Data ( DIR,             debug )
     Call MD%Get_MCNP_Data  ( FILE, Tally_Num, debug )
!
! Energies check
!
     If ( GD%Check_Energy ( CD, MD ) ) Then
!
! Create the mold values
!
        Call GD%Create_Shapes ( CD )
!
! Calculate the weights according to NCRP-132 (Weights)
!
        Call GD%Weights ( CD, MD )
!
! Get the unweighted flux from MCTAL file (Flux)
!
        Call GD%Unweighted_Flux ( MD )
!
! Weight the flux (W_Flux)
!
        Call GD%Weighted_Flux ( )
!
! Calculate the unweighted dose (D)
!
        Call GD%Unweighted_Dose ( CD )
!
! Calculate weighted dose (W_D)
!
        Call GD%Weighted_Dose ( )
!
! Calculate the unweighted dose by organ and gender (D_Organ)
!
        Call GD%Unweighted_Organ_Dose ( )
!
! Calculated the weighted dose per organ and gender (W_D_Organ)
!
        Call GD%Weighted_Organ_Dose ( )
!
! Calculate the unweighted dose per particle and organ and gender (D_Organ_allz)
!
        Call GD%Organ_Dose ( )
!
! Calculate the unweighted dose per particle (Z>10) and organ and gender (D_Organ_zgt10)
!
        Call GD%Organ_Dose_zgt10 ( CD, MD )
!
! Calculate the gray equivalent (GyE)
!
        Call GD%Gray_Equivalent ( CD )
!
! If energies don't check
!
     Else
!
        Write (*,*) 'Energies between Sato Data and MCNP Data do not match!'
        Error Stop "Abort Program at Generate_GyE_Data"
!
     End If
!
! Set the success flag to true
!
     Success = .true.
!
   End Procedure Generate_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Create the mold values
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
   Module Procedure Create_Shapes
!
      Integer(KIND=ikind) :: gender
!
      Allocate ( GD%G   (1), source=[                                                                              CD%get_Number_Genders()] )
      Allocate ( GD%EP  (2), source=[CD%get_MAX_Number_Energies(),CD%get_Number_Particles()                                               ] )
      Allocate ( GD%OG  (2), source=[                                                       CD%get_Number_Organs(),CD%get_Number_Genders()] )
      Allocate ( GD%POG (3), source=[                             CD%get_Number_Particles(),CD%get_Number_Organs(),CD%get_Number_Genders()] )
      Allocate ( GD%EPOG(4), source=[CD%get_MAX_Number_Energies(),CD%get_Number_Particles(),CD%get_Number_Organs(),CD%get_Number_Genders()] )
!
      GD%Number_Genders = CD%get_Number_Genders()
!
      Allocate ( GD%Gender_Names(GD%get_Number_Genders()) )
      Do gender = 1, GD%get_Number_Genders()
         GD%Gender_Names(gender) = CD%get_Gender_Name(gender)
      End Do
!
   End Procedure Create_Shapes
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check the energy bin structure between MCTAL and Sato Coeffs
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Check_Energy
!
    Integer(KIND=ikind) :: i, j
!
    pass_test = .true.
!
    Do j = 1, MD%get_Number_Particles()
       If ( CD%get_Number_Energies(j) .ne.  MD%get_Number_Energies(j) ) Then
          Write (*,*) 'Number of energies do not match at particle index ', j, CD%get_Particle_Name(j)
          pass_test = .false.
          Exit
       End If
    End Do
!
    If ( pass_test ) Then
P:     Do j = 1, MD%get_Number_Particles()
          Do i = 1, CD%get_Number_Energies(j)
             If ( CD%get_Energy(i,j) .ne. MD%get_Energy(i,j) ) Then
                Write (*,*) 'Energies do not match at particle/energy index ', j, CD%get_Particle_Name(j), i
                pass_test = .false.
                Exit P
             End If
          End Do
       End Do P
    End If
!
  End Procedure Check_Energy
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up the weights
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Weights
!
     Integer(KIND=ikind)                           :: energy, particle
     Real(KIND=rkind), Allocatable, Dimension(:)   :: zeq1, zgt1
     Real(KIND=rkind), Allocatable, Dimension(:,:) :: tmean, tstd
!
! Set the arrays needed to set_mean
!
     Allocate ( zeq1(CD%get_MAX_Number_Energies()), zgt1(CD%get_MAX_Number_Energies()) )
     zeq1 = 1.5_rkind
     zgt1 = 2.5_rkind
!
! Set up weights
!
     Call GD%Weight%set_mean ( constant=0.0_rkind, mean_shape=GD%EP )
     Call GD%Weight%set_std  ( constant=0.0_rkind )
!
! Set weights according to NCRP-132
!
     Do particle = 1, MD%get_Number_Particles()
        If ( particle .eq. 1 ) Then
           Do energy = 1, CD%get_MAX_Number_Energies()
              If      ( MD%get_Energy(energy,particle) .le. 1.0_rkind ) Then
                 Call GD%Weight%set_mean(energy,particle,1.0_rkind)                          ! Z=0: E <= 1.0, W = 1.0
              Else If ( MD%get_Energy(energy,particle) .lt. 5.0_rkind ) Then
                 Call GD%Weight%set_mean(energy,particle,6.0_rkind)                          ! Z=0: 1.0 < E <= 5.0, W=6.0
              Else
                 Call GD%Weight%set_mean(energy,particle,3.5_rkind)                          ! Z=0: E > 5, W = 3.5
              End If
           End Do
        Else If ( particle .eq. 2  .or.  particle .eq. 3  .or.  particle .eq. 4 ) Then
           Call GD%Weight%set_mean(.true.,.false.,particle,zeq1)                             ! Z=1: all E, W = 1.5
        Else
           Call GD%Weight%set_mean(.true.,.false.,particle,zgt1)                             ! Z>1: all E, W = 2.5
        End If
     End Do
!
  End Procedure Weights
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get the unweighted flux from the MCTAL data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Unweighted_Flux
!
! Store the unweighted flux
!
     real(kind=rkind), allocatable, dimension(:,:) :: m, s
     m = MD%get_Flux_Mean()
     s = MD%get_Flux_STD ()
     Call GD%Flux%set_mean ( array=m, mean_shape=GD%EP )
     Call GD%Flux%set_std  ( array=s )
!
  End Procedure Unweighted_Flux
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Weight the flux
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Weighted_Flux
!
! Weight and store the flux
!
     Call GD%W_Flux%set_mean ( constant=0.0_rkind, mean_shape=GD%EP )
     Call GD%W_Flux%set_std  ( constant=0.0_rkind )
     GD%W_Flux = GD%Flux * GD%Weight
!
  End Procedure Weighted_Flux
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate the unweighted dose
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Unweighted_Dose
!
! Determine the unweighted dose from the unweighted flux
!
     Call GD%D%set_mean ( constant=0.0_rkind, mean_shape=GD%EPOG )
     Call GD%D%set_std  ( constant=0.0_rkind )
     GD%D = CD%get_D() * GD%Flux
!
  End Procedure Unweighted_Dose
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate the weighted dose
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Weighted_Dose
!
! Determine the weighted dose from the weighted flux
!
     Call GD%W_D%set_mean ( constant=0.0_rkind, mean_shape=GD%EPOG )
     Call GD%W_D%set_std  ( constant=0.0_rkind )
     GD%W_D = GD%D * GD%Weight
!
  End Procedure Weighted_Dose
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate the unweighted organ dose
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Unweighted_Organ_Dose
!
! Determine the unweighted organ dose
!
     Call GD%D_Organ%set_mean ( constant=0.0_rkind, mean_shape=GD%OG )
     Call GD%D_Organ%set_std  ( constant=0.0_rkind )
     GD%D_Organ = GD%D%Sum_Reduce_42 ( .true., .true., .false., .false. )
!
  End Procedure Unweighted_Organ_Dose
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate the weighted organ dose
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Weighted_Organ_Dose
!
! Determine the weighted organ dose from Sato coeffs
!
     Call GD%W_D_Organ%set_mean ( constant=0.0_rkind, mean_shape=GD%OG )
     Call GD%W_D_Organ%set_std  ( constant=0.0_rkind )
     GD%W_D_Organ = GD%W_D%Sum_Reduce_42 ( .true., .true., .false., .false. )
!
  End Procedure Weighted_Organ_Dose
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate the organ dose for all particles
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Organ_Dose
!
! Determine the organ dose for all particles
!
     Call GD%D_Organ_allz%set_mean ( constant=0.0_rkind, mean_shape=GD%POG )
     Call GD%D_Organ_allz%set_std  ( constant=0.0_rkind )
     GD%D_Organ_allz = GD%D%Sum_Reduce_43 ( .true., .false., .false., .false. )
!
  End Procedure Organ_Dose
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate the organ dose for Z>10
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Organ_Dose_zgt10
!
     Integer(KIND=ikind) :: particle, organ, gender
     Real(KIND=rkind)    :: t0mean, t0std, t1mean, t1std
!
! Determine the organ dose for Z>10
!
     Call GD%D_Organ_zgt10%set_mean ( constant=0.0_rkind, mean_shape=GD%G )
     Call GD%D_Organ_zgt10%set_std  ( constant=0.0_rkind )
!
     Do gender = 1, CD%get_Number_Genders()
!
        organ = GD%get_Organ_Index(GD%get_CNSzgt10_Index())
        t0mean = 0.0_rkind
        t0std  = 0.0_rkind
!
        If ( MD%get_Number_Particles() .gt. 10_ikind ) Then
!
           Do particle = 1, MD%get_Number_Particles()
              If ( MD%get_ZAID(particle)/1000_ikind .gt. 10_ikind ) Then
                 Call GD%D_Organ_allz%get_mean ( particle, organ, gender, t1mean )
                 t0mean = t0mean + t1mean
                 Call GD%D_Organ_allz%get_std  ( particle, organ, gender, t1std  )
                 t0std  = SQRT ( t0std**2 + t1std**2 )
              End If
           End Do
!
        End If
!
        Call GD%D_Organ_zgt10%set_mean ( gender, t0mean )
        Call GD%D_Organ_zgt10%set_std  ( gender, t0std  )
!
     End Do
!
  End Procedure Organ_Dose_zgt10
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Calculate gray equivalent
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Gray_Equivalent
!
     Integer(KIND=ikind) :: organ, gender
     Real(KIND=rkind)    :: t1mean, t1std
!
! Initialize GyE results to 0
!
     Call GD%GyE%set_mean ( constant=0.0_rkind, mean_shape=GD%OG )
     Call GD%GyE%set_std  ( constant=0.0_rkind )
!
! BFO(1), SKIN(2), LENS(3), HEART(4) using weighted   dose GD%W_D (pGyE)
! CNS(5) and CNSZ>10(6)              using unweighted dose GD%D   (pGy)
!
     Do gender = 1, CD%get_Number_Genders()
        Do organ = 1, GD%get_Max_Organs()
           If ( GD%get_Organ_Index(organ) .gt. 0 ) Then
              If ( organ .le. GD%get_Heart_Index() ) Then
                 Call GD%W_D_Organ%get_mean     ( GD%get_Organ_Index(organ), gender, t1mean )
                 Call GD%W_D_Organ%get_std      ( GD%get_Organ_Index(organ), gender, t1std  )
                 Call GD%GyE%set_mean           ( organ,                     gender, t1mean )
                 Call GD%GyE%set_std            ( organ,                     gender, t1std  )
              Else If ( organ .eq. GD%get_CNS_Index() ) Then
                 Call GD%D_Organ%get_mean       ( GD%get_Organ_Index(organ), gender, t1mean )
                 Call GD%D_Organ%get_std        ( GD%get_Organ_Index(organ), gender, t1std  )
                 Call GD%GyE%set_mean           ( organ,                     gender, t1mean )
                 Call GD%GyE%set_std            ( organ,                     gender, t1std  )
              Else
                 Call GD%D_Organ_zgt10%get_mean (                            gender, t1mean )
                 Call GD%D_Organ_zgt10%get_std  (                            gender, t1std  )
                 Call GD%GyE%set_mean           ( organ,                     gender, t1mean )
                 Call GD%GyE%set_std            ( organ,                     gender, t1std  )
              End If
           End If
        End Do
     End Do
!
  End Procedure Gray_Equivalent
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get Accessors
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_Number_Genders
     num = GD%Number_Genders
  End Procedure get_Number_Genders
!
  Module Procedure get_Gender_Name
     name = GD%Gender_Names(pidx)
  End Procedure get_Gender_Name
!
  Module Procedure get_Max_Organs
     num = Max_Organs
  End Procedure get_Max_Organs
!
  Module Procedure get_Organ_Index
     num = GyE_Index(indx)
  End Procedure get_Organ_Index
!
  Module Procedure get_BFO_Index
     num = BFO
  End Procedure get_BFO_Index
!
  Module Procedure get_Skin_Index
     num = Skin
  End Procedure get_Skin_Index
!
  Module Procedure get_Lens_Index
     num = Lens
  End Procedure get_Lens_Index
!
  Module Procedure get_Heart_Index
     num = Heart
  End Procedure get_Heart_Index
!
  Module Procedure get_CNS_Index
     num = CNS
  End Procedure get_CNS_Index
!
  Module Procedure get_CNSzgt10_Index
     num = CNSzgt10
  End Procedure get_CNSzgt10_Index
!
  Module Procedure get_GyE_Organ
     name = GyE_Organ(indx)
  End Procedure get_GyE_Organ
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! End of submodule
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule gye_data_smod
