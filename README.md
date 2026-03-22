# Description

This project reads the MCNP6 flux data (mctal file format in flux = particles/cm^2/MeV) and the Sato Coefficients for dose (pGy/flux) with a mean and standard deviation value for each energy, particle, organ, and gender. The gray-equivalents (pGyE = dose times weight) are calculated for BFO, Skin, Lens, and Heart.  Then the CNS dose for all particles and the CNS dose for particles greater than a Z of 10 are calculated (pGy).  Weights to convert from dose (pGy) to gray-equivalent (pGyE) are from NCRP-132:


| Particle | Energy (low MeV) | Energy (high MeV) | Weight |
| :---     | :---             | :---              | :---   |
| Neutron  | 0.0              | 1.0               | 1.0    |
| Neutron  | 1.0              | 5.0               | 6.0    |
| Neutron  | 5.0              | infinity          | 3.5    |
| Proton   | 0.0              | infinity          | 1.5    |
| Z>1      | 0.0              | infinity          | 2.5    |


# Objects Created

Objects created
- GyE_Data

Public functions
- Generate_Data ( DIR, FILE, Tally_Num, debug )
   * DIR       - char(len=*): the directory where the sato coefficient data exists
   * FILE      - char(len=*): the MCTAL file name
   * Tally_Num - ikind: The starting tally number for the tallies of interest in the MCTAL file
   * debug     - logical: debug output flag
   * Results   - logical: .true. if sucessful, .false. if not
- get_Number_Genders ()
   * Results - ikind: The number of genders
- get_Gender_Name ( pidx )
   * pidx    - ikind: index of gender <1|2>
   * Results - char(LEN=6): Male or Female
- get_Max_Organs ()
   * Results - ikind: The maximum number of organs
- get_GyE_Organ ( indx )
   * indx    - ikind: the index of the organ
   * Results - char(len=8): the name of the organ
- get_Organ_Index ()
   * indx    - ikind: the index of the GyE organ
   * Results - ikind: the index of the Sato organ to get
- get_BFO_Index ()
   * Results - ikind: the index of the GyE BFO organ
- get_Skin_Index ()
   * Results - ikind: the index of the GyE skin organ
- get_Lens_Index ()
   * Results - ikind: the index of the GyE lens organ
- get_CNS_Index ()
   * Results - ikind: the index of the GyE CNS organ
- get_CNS_zgt10_Index ()
   * Results - ikind: the index of the GyE CNS>10 organ
- get_Weight_Mean ()
   * Results - rkind,alloc,dimen(:,:): mean weight array by energy and particle
- get_Weight_Mean ( energy, particle )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * Results  - rkind: mean weight value for an energy and particle
- get_Weight_STD ()
   * Results - rkind,alloc,dimen(:,:): standard deviation weight array by energy and particle
- get_Weight_STD ( energy, particle )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * Results - rkind: standard deviation weight value for an energy and particle
- get_Flux_Mean ()
   * Results - rkind,alloc,dimen(:,:): mean flux array by energy and particle
- get_Flux_Mean ( energy, particle )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * Results  - rkind: mean flux value for an energy and particle
- get_Flux_STD ()
   * Results - rkind,alloc,dimen(:,:): standard deviation flux array by energy and particle
- get_Flux_STD ( energy, particle )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * Results - rkind: standard deviation flux value for an energy and particle
- get_W_Flux_Mean ()
   * Results - rkind,alloc,dimen(:,:): mean weighted flux array by energy and particle
- get_W_Flux_Mean ( energy, particle )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * Results  - rkind: mean weighted flux value for an energy and particle
- get_W_Flux_STD ()
   * Results - rkind,alloc,dimen(:,:): standard deviation weighted flux array by energy and particle
- get_W_Flux_STD ( energy, particle )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * Results - rkind: standard deviation weighted flux value for an energy and particle
- get_D_Mean ()
   * Results - rkind,alloc,dimen(:,:,:,:): mean dose array by energy, particle, organ, and gender
- get_D_Mean ( energy, particle, organ, gender )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * organ    - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results  - rkind: mean dose value for an energy, particle, organ, and gender
- get_D_STD ()
   * Results - rkind,alloc,dimen(:,:,:,:): standard deviation dose array by energy, particle, organ, and gender
- get_D_STD ( energy, particle, organ, gender )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * organ    - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results - rkind: standard deviation dose value for an energy, particle, organ, and gender
- get_W_D_Mean ()
   * Results - rkind,alloc,dimen(:,:,:,:): mean weighted dose array by energy, particle, organ, and gender
- get_W_D_Mean ( energy, particle, organ, gender )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * organ    - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results  - rkind: mean weighted dose value for an energy and particle
- get_W_D_STD ()
   * Results - rkind,alloc,dimen(:,:,:,:): standard deviation dose flux array by energy and particle
- get_W_D_STD ( energy, particle, organ, gender )
   * energy   - ikind: index of energy wanted
   * particle - ikind: index of particle wanted
   * organ    - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results - rkind: standard deviation weighted dose value for an energy and particle
- get_D_Organ_Mean ()
   * Results - rkind,alloc,dimen(:,:): mean organ dose array by organ and gender
- get_D_Organ_Mean ( organ, gender )
   * organ    - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results  - rkind: mean organ dose value for an organ and gender
- get_D_Organ_STD ()
   * Results - rkind,alloc,dimen(:,:): standard deviation organ dose array by organ and gender
- get_D_Organ_STD ( organ, gender )
   * organ    - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results  - rkind: standard deviation organ dose value for an organ and gender
- get_W_D_Organ_Mean ()
   * Results - rkind,alloc,dimen(:,:): all the mean weighted organ dose values
- get_W_D_Organ_Mean ( organ, gender )
   * organ   - ikind: index of the GyE organ wanted
   * gender  - ikind: index of the gender wanted
   * Results - rkind: the mean weighted organ dose value for that organ and gender
- get_W_D_Organ_STD ()
   * Results - rkind,alloc,dimen(:,:): all the standard deviation weighted organ dose values
- get_W_D_Organ_STD ( organ, gender )
   * organ   - ikind: index of the GyE organ wanted
   * gender  - ikind: index of the gender wanted
   * Results - rkind: the standard deviation weighted organ dose value for that organ and gender
- get_D_Organ_allz_Mean ()
   * Results - rkind,alloc,dimen(:,:,:): all the mean organ dose for all Z values
- get_D_Organ_allz_Mean ( particle, organ, gender )
   * particle - ikind: index of particle wanted
   * organ    - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results  - rkind: the mean organ dose for all Z values for a particle, organ, and gender
- get_D_Organ_allz_STD ()
   * Results - rkind,alloc,dimen(:,:,:): all the standard deviation organ dose for all Z values
- get_D_Organ_allz_STD ( particle, organ, gender )
   * particle - ikind: index of particle wanted
   * organ    - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results  - rkind: the standard deviation organ dose for all Z values for a particle, organ, and gender
- get_D_Organ_zgt10_Mean ()
   * Results - rkind,alloc,dimen(:): all the mean organ dose for Z>10 values
- get_D_Organ_zgt10_Mean ( gender )
   * gender  - ikind: index of the gender wanted
   * Results - rkind: the mean organ dose for Z>10 values for a gender
- get_D_Organ_zgt10_STD ()
   * Results - rkind,alloc,dimen(:): all the standard deviation organ dose for Z>10 values
- get_D_Organ_zgt10_STD ( gender )
   * gender   - ikind: index of the gender wanted
   * Results - rkind: the standard deviation organ dose for Z>10 values for a gender
- get_GyE_Mean ()
   * Results - rkind,alloc,dimen(:,:): all the mean GYE values
- get_GyE_Mean ( organ, gender )
   * organ   - ikind: index of the GyE organ wanted
   * gender  - ikind: index of the gender wanted
   * Results - rkind: the mean GYE value for the organ and gender
- get_GyE_STD ()
   * Results - rkind,alloc,dimen(:,:): all the standard deviation GYE values
- get_GyE_STD ( organ, gender )
   * organ   - ikind: index of the GyE organ wanted
   * gender   - ikind: index of the gender wanted
   * Results - rkind: the standard deviation GYE value for the organ and gender

Public subroutines

- none

Public data

- none

# Use

```fortran
Use kind_parameters_mod
Use gye_data_mod
!
Integer(KIND=ikind) :: Tally_Number, organ, gender
Character(LEN=1024) :: DIR, FILE
Logical             :: Success, debug = .true.
Type ( GYE_Data )   :: GD
!
! Get the base tally number to get data from ( 0 means tally numbers < 1000, 1000 means tally numbers between 1000 and 2000, etc )
! Get the directory name of where the spreadsheets (csv) for each isotope is (Sato data)
! Get MCNP mctal file name ( FILE )
!
Success = GD%Generate_Data ( DIR, FILE, Tally_Num, debug )
!
If ( Success ) Then
   Do gender = 1, GD%get_Number_Genders()
      Do organ = 1, GD%get_Max_Organs()
      	 Write (*,*) GD%get_Gender_Name(gender), GD%get_GyE_Organ(organ), GD%get_E_Mean(organ,gender), GD%get_E_STD(organ,gender)
      End Do
   End Do
Else
   Write (*,*) 'An error occured in generating the Grey Equivalent Dose Data'
End If
```

# Called Objects

- kind_parameters_mod
- coeff_data_mod
- mcnp_data_mod
- statistical_data_mod

# Testing

- Two GCR and one SPE data sets are used for testing.  Intermediate output files are created for specific values.  No other testing is used.

# Left to do

1. add more Sato organs to the effective.dat organs - currently a 1 to 1 organ match which is not accurate!
