Submodule ( gye_data_mod ) gye_accessor_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get Weight
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_Weight_Mean_array
     Call GD%Weight%get_mean(array)
  End    Procedure get_Weight_Mean_array
!
  Module Procedure get_Weight_Mean_element
     Call GD%Weight%get_mean(energy,particle,element)
  End    Procedure get_Weight_Mean_element
!
  Module Procedure get_Weight_STD_array
     Call GD%Weight%get_std(array)
  End    Procedure get_Weight_STD_array
!
  Module Procedure get_Weight_STD_element
     Call GD%Weight%get_std(energy,particle,element)
  End    Procedure get_Weight_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get Flux
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_Flux_Mean_array
     Call GD%Flux%get_mean(array)
  End    Procedure get_Flux_Mean_array
!
  Module Procedure get_Flux_Mean_element
     Call GD%Flux%get_mean(energy,particle,element)
  End    Procedure get_Flux_Mean_element
!
  Module Procedure get_Flux_STD_array
     Call GD%Flux%get_std(array)
  End    Procedure get_Flux_STD_array
!
  Module Procedure get_Flux_STD_element
     Call GD%Flux%get_std(energy,particle,element)
  End    Procedure get_Flux_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get W_Flux
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_W_Flux_Mean_array
     Call GD%W_Flux%get_mean(array)
  End    Procedure get_W_Flux_Mean_array
!
  Module Procedure get_W_Flux_Mean_element
     Call GD%W_Flux%get_mean(energy,particle,element)
  End    Procedure get_W_Flux_Mean_element
!
  Module Procedure get_W_Flux_STD_array
     Call GD%W_Flux%get_std(array)
  End    Procedure get_W_Flux_STD_array
!
  Module Procedure get_W_Flux_STD_element
     Call GD%W_Flux%get_std(energy,particle,element)
  End    Procedure get_W_Flux_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get D
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_D_Mean_array
     Call GD%D%get_mean(array)
  End    Procedure get_D_Mean_array
!
  Module Procedure get_D_Mean_element
     Call GD%D%get_mean(energy,particle,organ,gender,element)
  End    Procedure get_D_Mean_element
!
  Module Procedure get_D_STD_array
     Call GD%D%get_std(array)
  End    Procedure get_D_STD_array
!
  Module Procedure get_D_STD_element
     Call GD%D%get_std(energy,particle,organ,gender,element)
  End    Procedure get_D_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get W_D
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_W_D_Mean_array
     Call GD%W_D%get_mean(array)
  End    Procedure get_W_D_Mean_array
!
  Module Procedure get_W_D_Mean_element
     Call GD%W_D%get_mean(energy,particle,organ,gender,element)
  End    Procedure get_W_D_Mean_element
!
  Module Procedure get_W_D_STD_array
     Call GD%W_D%get_std(array)
  End    Procedure get_W_D_STD_array
!
  Module Procedure get_W_D_STD_element
     Call GD%W_D%get_std(energy,particle,organ,gender,element)
  End    Procedure get_W_D_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get D_Organ
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_D_Organ_Mean_array
     Call GD%D_Organ%get_mean(array)
  End    Procedure get_D_Organ_Mean_array
!
  Module Procedure get_D_Organ_Mean_element
     Call GD%D_Organ%get_mean(organ,gender,element)
  End    Procedure get_D_Organ_Mean_element
!
  Module Procedure get_D_Organ_STD_array
     Call GD%D_Organ%get_std(array)
  End    Procedure get_D_Organ_STD_array
!
  Module Procedure get_D_Organ_STD_element
     Call GD%D_Organ%get_std(organ,gender,element)
  End    Procedure get_D_Organ_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get W_D_Organ
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_W_D_Organ_Mean_array
     Call GD%W_D_Organ%get_mean(array)
  End    Procedure get_W_D_Organ_Mean_array
!
  Module Procedure get_W_D_Organ_Mean_element
     Call GD%W_D_Organ%get_mean(organ,gender,element)
  End    Procedure get_W_D_Organ_Mean_element
!
  Module Procedure get_W_D_Organ_STD_array
     Call GD%W_D_Organ%get_std(array)
  End    Procedure get_W_D_Organ_STD_array
!
  Module Procedure get_W_D_Organ_STD_element
     Call GD%W_D_Organ%get_std(organ,gender,element)
  End    Procedure get_W_D_Organ_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get D_Organ_allz
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_D_Organ_allz_Mean_array
     Call GD%D_Organ_allz%get_mean(array)
  End    Procedure get_D_Organ_allz_Mean_array
!
  Module Procedure get_D_Organ_allz_Mean_element
     Call GD%D_Organ_allz%get_mean(particle,organ,gender,element)
  End    Procedure get_D_Organ_allz_Mean_element
!
  Module Procedure get_D_Organ_allz_STD_array
     Call GD%D_Organ_allz%get_std(array)
  End    Procedure get_D_Organ_allz_STD_array
!
  Module Procedure get_D_Organ_allz_STD_element
     Call GD%D_Organ_allz%get_std(particle,organ,gender,element)
  End    Procedure get_D_Organ_allz_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get D_Organ_zgt10
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_D_Organ_zgt10_Mean_array
     Call GD%D_Organ_zgt10%get_mean(array)
  End    Procedure get_D_Organ_zgt10_Mean_array
!
  Module Procedure get_D_Organ_zgt10_Mean_element
     Call GD%D_Organ_zgt10%get_mean(gender,element)
  End    Procedure get_D_Organ_zgt10_Mean_element
!
  Module Procedure get_D_Organ_zgt10_STD_array
     Call GD%D_Organ_zgt10%get_std(array)
  End    Procedure get_D_Organ_zgt10_STD_array
!
  Module Procedure get_D_Organ_zgt10_STD_element
     Call GD%D_Organ_zgt10%get_std(gender,element)
  End    Procedure get_D_Organ_zgt10_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Get GyE
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_GyE_Mean_array
     Call GD%GyE%get_mean(array)
  End    Procedure get_GyE_Mean_array
!
  Module Procedure get_GyE_Mean_element
     Call GD%GyE%get_mean(organ,gender,element)
  End    Procedure get_GyE_Mean_element
!
  Module Procedure get_GyE_STD_array
     Call GD%GyE%get_std(array)
  End    Procedure get_GyE_STD_array
!
  Module Procedure get_GyE_STD_element
     Call GD%GyE%get_std(organ,gender,element)
  End    Procedure get_GyE_STD_element
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! End of submodule
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule gye_accessor_smod
