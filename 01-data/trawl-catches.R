###############
# Catch data
###############

dfB_catch<-catch_all |> mutate(year=SurveyYear)|> 
  filter(year>=min_year & year<=max_year) |> 
  mutate(CatchNumberAtLength=as.numeric(CatchNumberAtLength)) |> 
  mutate(length=as.numeric(CatchLengthClass)) |> 
  mutate(HaulNumber=as.numeric(HaulNumber)) |> 
  mutate(catch=as.numeric(CatchSpeciesCategoryNumber)) |> # Note that this contains doubles!
  mutate(catch=round(catch,0)) |> 
  #mutate(species=ifelse(CatchSpeciesCode==126417,1,2))  |> # 1: Herring, 2:other
  # mutate(species=ifelse(CatchSpeciesCode==126417,1,
  #                       ifelse(CatchSpeciesCode==126425,2,3))) |>  # 1: Herring, 2:sprat, 3:other
  mutate(species=ifelse(CatchSpeciesCode==126417,1,
                         ifelse(CatchSpeciesCode==126425,2,
                                ifelse(CatchSpeciesCode==126505,3,4)))) |>  # 1: Herring, 2:sprat, 3:stickleback, 4:other
  full_join(df_rec) |> 
  select(year,rec_ruhnu, everything())|> 
  select(-CatchDataType, -CatchSpeciesValidity)


# The catch data is a combination of two datasets:
# 1: Total catch, separated to species
# 2: Catch sample data with measured lengths
# Because these two are combined, CatchNumberAtLength contains duplicates of
# species specific catches.
  
# Thus for the sake of clarity, split the data in two versions:
# dfB_catch_all, containing data only about species specific total catches
# dfB_catch_sample, containing data on the length samples

dfB_catch_all<-dfB_catch |> 
  select(year, rec_ruhnu, HaulNumber, CatchSpeciesCode, species, catch) |> 
  distinct()
#dfB_catch_all

# Sum together species other than herring or sprat
dfB_catch_all_species<-dfB_catch_all |> 
  group_by(year, rec_ruhnu, HaulNumber, species) |> 
  summarise(catch_sp=sum(catch))
  
dfB_catch_sample<-dfB_catch |> 
  select(year, rec_ruhnu, HaulNumber, CatchSpeciesCode, species, length, CatchNumberAtLength) 
#dfB_catch_sample

dfB_catch_all |> 
       group_by(year, species) |> 
       summarise(catchTOT=sum(catch))

# ==============================================================================
# Species composition
# ==============================================================================
TotCatch<-dfB_catch_all_species |>
  group_by(year,rec_ruhnu,HaulNumber) |> 
  summarise(tot_catch=sum(catch_sp, na.rm=T))
TotCatch

df_p<-full_join(dfB_catch_all_species,TotCatch) |> 
  mutate(p=catch_sp/tot_catch) |> 
  select(-catch_sp, -tot_catch) |> 
  ungroup()

# Snew: scale species composition so that each haul corresponds to common
# (eg 1000 or 100) sample size
df_Snew<-df_p |> mutate(catch_sp=round(p*100,0)) |> select(-p)

df_Cnew<-df_Snew |> group_by(year, rec_ruhnu, HaulNumber) |> 
  summarise(tot_catch=sum(catch_sp))


# Cobs: total catch per trawl haul
#########################################
# group by rec & haul, calculate total catch

# Calculate maximum number of hauls per rectangle in the data
tmp<-TotCatch |> group_by(year, rec_ruhnu,HaulNumber) |> summarise(n=n()) |> 
  select(-HaulNumber) |> summarise(n=n()) |> select(n)
max_number_of_hauls<-max(tmp$n)


# Cobs[h,r,y]
# Build tot catch table in which rows are hauls and columns are rectangles 
C_obs<-array(NA, dim=c(max_number_of_hauls,Nrec,Nyears))
for(y in 1:Nyears){
  for(r in 1:Nrec){
    apu<-1
    for(i in 1:length(TotCatch$rec_ruhnu)){
      if(TotCatch$year[i]==(y+min_year-1) & TotCatch$rec_ruhnu[i]==r){
        C_obs[apu,r,y]<-TotCatch$tot_catch[i]
        apu<-apu+1
      }}}
}
C_obs

# Cnew_obs: same as C_obs but scaled into 1000 sample
Cnew_obs<-array(NA, dim=c(max_number_of_hauls,Nrec,Nyears))
for(y in 1:Nyears){
  for(r in 1:Nrec){
    # y<-1
    # r<-1
    apu<-1
    for(i in 1:length(df_Cnew$rec_ruhnu)){
      if(df_Cnew$year[i]==(y+min_year-1) & df_Cnew$rec_ruhnu[i]==r){
        Cnew_obs[apu,r,y]<-df_Cnew$tot_catch[i]
        apu<-apu+1
      }
      }
    }
}
Cnew_obs


# Sobs: Number of individuals per species in the catch
# Sobs[1:Nspecies,h,r,y]
###############################################
# Species:
# 1: herring
# 2: sprat
# 3: stickleback
# 4: other
# group by rec, haul & species, calculate total catch

S_obs<-array(NA, dim=c(Nspecies, max_number_of_hauls,Nrec,Nyears))
for(y in 1:Nyears){
  for(r in 1:Nrec){
    #  y<-6;r<-4
    dat<-dfB_catch_all_species |> 
      filter(year==(y+min_year-1) &rec_ruhnu ==r)
    
    for(s in 1:Nspecies){
      if(dim(dat |> filter(species==s))[1]==0){
        dat<-full_join(dat, tibble(year=y+min_year-1, rec_ruhnu=r, HaulNumber=8000, species=s, catch_sp=NA ))
      }
    }

    df<-t(as.data.frame(dat |>
                          arrange(species) |> 
                          pivot_wider(names_from = species, values_from = catch_sp) |> 
                    ungroup() |>  select(-year, -rec_ruhnu, -HaulNumber)))
    S_obs[,1:dim(df)[2],r,y]<-df
  }
}
S_obs

# Replace NA's with 0 in cases where haul took place but
# did not contain the particular species
for(y in 1:Nyears){
  for(r in 1:Nrec){
    for(h in 1:max_number_of_hauls){
      for(s in 1:Nspecies){
        if(is.na(C_obs[h,r,y])==F&
          is.na(S_obs[s,h,r,y])==T){
          S_obs[s,h,r,y]<-0
        }
      }
    }
  }
}
S_obs

# Snew_obs: Same as C_obs but scaled into 1000 sample

Snew_obs<-array(NA, dim=c(Nspecies, max_number_of_hauls,Nrec,Nyears))
for(y in 1:Nyears){
  for(r in 1:Nrec){
    #  y<-6;r<-4
    dat<-df_Snew |> 
      filter(year==(y+min_year-1) &rec_ruhnu ==r)
    
    for(s in 1:Nspecies){
      if(dim(dat |> filter(species==s))[1]==0){
        dat<-full_join(dat, tibble(year=y+min_year-1, rec_ruhnu=r, HaulNumber=8000, species=s, catch_sp=NA ))
      }
    }
    
    df<-t(as.data.frame(dat |>
                          arrange(species) |> 
                          pivot_wider(names_from = species, values_from = catch_sp) |> 
                          ungroup() |>  select(-year, -rec_ruhnu, -HaulNumber)))
    Snew_obs[,1:dim(df)[2],r,y]<-df
  }
}
Snew_obs

# Replace NA's with 0 in cases where haul took place but
# did not contain the particular species
for(y in 1:Nyears){
  for(r in 1:Nrec){
    for(h in 1:max_number_of_hauls){
      for(s in 1:Nspecies){
        if(is.na(Cnew_obs[h,r,y])==F&
           is.na(Snew_obs[s,h,r,y])==T){
          Snew_obs[s,h,r,y]<-0
        }
      }
    }
  }
}
Snew_obs



# pS_obs: proportion per species per trawl haul
###################################################


df_p<-full_join(dfB_catch_all_species,TotCatch) |> 
  mutate(p=catch_sp/tot_catch) |> 
  select(-catch_sp, -tot_catch) |> 
  ungroup()

pS_obs<-array(NA, dim=c(Nspecies, max_number_of_hauls,Nrec,Nyears))
for(y in 1:Nyears){
  #y<-1;r<-2   
  for(r in 1:Nrec){
    dat<-df_p |>  
      filter(year==(y+min_year-1) &rec_ruhnu ==r)
    
    # This goes through 4 species at each r,y combination and adds a "haul" if 
    # the species is missing in all
    for(s in 1:Nspecies){
      if(dim(dat |> filter(species==s))[1]==0){
        dat<-full_join(dat, 
          tibble(year=y+min_year-1, rec_ruhnu=r, HaulNumber=8000, species=s, p=NA ))
      }
    }
    
    df<-t(as.data.frame(dat |>
                          arrange(species) |> 
                          pivot_wider(names_from = species, values_from = p) |> 
                          ungroup() |>  select(-year, -rec_ruhnu, -HaulNumber)))
    pS_obs[,1:dim(df)[2],r,y]<-df
    
  }
  }    

pS_obs

# Replace NA's with 0 in cases where haul took place but
# did not contain the particular species
for(y in 1:Nyears){
  for(r in 1:Nrec){
    for(h in 1:max_number_of_hauls){
      for(s in 1:Nspecies){
        if(is.na(C_obs[h,r,y])==F&
           is.na(pS_obs[s,h,r,y])==T){
          pS_obs[s,h,r,y]<-0
        }
      }
    }
  }
}

pS_obs


# nLobs[h,s,r,y]: Sample size per haul, rectangle and species
# Lobs[1:Nlengths[s],h,s,r,y]: Number of fish of species s in a haul h at rectangle r from length groups 1:Nlengths[s]
#######################################################################################
# nLobs
#==========================
# catch sample size per ruhnu rectangle and species (1=herring, 2=other)
sample_size<-dfB_catch_sample  |>
  group_by(year,rec_ruhnu,HaulNumber,species) |> 
  summarise(tot_sample=sum(CatchNumberAtLength))#|> 
sample_size


# Sample size per species and rec in a form that feeds to the model
nL_obs<-array(NA, dim=c(max(Nhaul),Nspecies,Nrec,Nyears))
for(y in 1:Nyears){
  for(r in 1:Nrec){
    for(s in 1:Nspecies){
#      y<-1;r<-2;s<-1
      tmp<-sample_size |> 
        filter(year==(y+min_year-1), rec_ruhnu==r, species==s)
      
      if(dim(tmp)[1]!=0){ # skips this if df is empty -> NA's remain
        tmp<-tmp|>
        arrange(HaulNumber) |> 
        pivot_wider(names_from = HaulNumber, values_from = tot_sample) |> 
        ungroup() |> 
        select(-species, -year, -rec_ruhnu)
    
        nL_obs[1:dim(tmp)[2],s,r,y]<-t(as.matrix(tmp)) #dim(tmp)[2] = number of haul
      }
  }
}}


for(y in 1:Nyears){
  for(r in 1:Nrec){
    for(s in 1:Nspecies){
      #y<-1;r<-2;s<-1
      tmp<-(sample_size |> filter(year==(y+min_year-1),  species==s, rec_ruhnu==r))$tot_sample
      
      if(length(tmp)==0){
        nL_obs[,s,r,y]<-rep(NA,8)
      }else{
        nL_obs[1:length(tmp),s,r,y]<-tmp    
      }
    
    }
    }
  }
nL_obs

# Lobs 
#==========================
# min and max length per species
print(x=dfB_catch_sample |>group_by(CatchSpeciesCode) |>  
  summarise(median= median(length),min=min(length), max=max(length)), n=100)

  # Define length groups per species and calculate
# number of individuals in each group
# NOTE! Number of groups differs for different species

numbers_at_length<-dfB_catch_sample  |> 
  group_by(year,rec_ruhnu, HaulNumber, species, length)|>  
summarise(n=sum(CatchNumberAtLength)) 
numbers_at_length
#View(numbers_at_length)

# See length limits also in workflow-data-bayesmodel.R  !!!!!

# Number of herring/other species in the sample per rectangle and length group
numbers_at_length_herring<-numbers_at_length|>
  filter(species==1) |> 
  mutate(length_group=ifelse(length<60, 1, NA)) |> 
  mutate(length_group=ifelse(length>=60  & length<70, 2, length_group)) |> 
  mutate(length_group=ifelse(length>=70 & length<80, 3, length_group)) |> 
  mutate(length_group=ifelse(length>=80 & length<90, 4, length_group)) |> 
  mutate(length_group=ifelse(length>=90 & length<100, 5, length_group)) |> 
  mutate(length_group=ifelse(length>=100 & length<110, 6, length_group)) |> 
  mutate(length_group=ifelse(length>=110 & length<120, 7, length_group)) |> 
  mutate(length_group=ifelse(length>=120 & length<130, 8, length_group)) |> 
  mutate(length_group=ifelse(length>=130 & length<140, 9, length_group)) |> 
  mutate(length_group=ifelse(length>=140 & length<150, 10, length_group)) |> 
  mutate(length_group=ifelse(length>=150 & length<160, 11, length_group)) |> 
  mutate(length_group=ifelse(length>=160 & length<170, 12, length_group)) |> 
  mutate(length_group=ifelse(length>=170 & length<180, 13, length_group)) |> 
  mutate(length_group=ifelse(length>=180, 14, length_group)) 

numbers_at_length_sprat<-numbers_at_length|>
  filter(species==2) |> 
  mutate(length_group=ifelse(length<80, 1, NA)) |> 
  mutate(length_group=ifelse(length>=80  & length<90, 2, length_group)) |> 
  mutate(length_group=ifelse(length>=90 & length<100, 3, length_group)) |> 
  mutate(length_group=ifelse(length>=100 & length<110, 4, length_group)) |> 
  mutate(length_group=ifelse(length>=110 & length<120, 5, length_group)) |> 
  mutate(length_group=ifelse(length>=120 & length<130, 6, length_group)) |> 
  mutate(length_group=ifelse(length>=130 & length<140, 7, length_group)) |> 
  mutate(length_group=ifelse(length>=140, 8, length_group)) 

numbers_at_length_stickl<-numbers_at_length|>
  filter(species==3) |> 
  mutate(length_group=ifelse(length<45, 1, NA)) |> 
  mutate(length_group=ifelse(length>=45  & length<50, 2, length_group)) |> 
  mutate(length_group=ifelse(length>=50  & length<55, 3, length_group)) |> 
  mutate(length_group=ifelse(length>=55 & length<60, 4, length_group)) |> 
  mutate(length_group=ifelse(length>=60 & length<65, 5, length_group)) |> 
  mutate(length_group=ifelse(length>=65 & length<70, 6, length_group)) |> 
  mutate(length_group=ifelse(length>=70 & length<75, 7, length_group)) |> 
  mutate(length_group=ifelse(length>=75, 8, length_group)) 

numbers_at_length_other<-numbers_at_length|>
  filter(species==4) |> 
  mutate(length_group=ifelse(length<60, 1, NA)) |> 
  mutate(length_group=ifelse(length>=60  & length<80, 2, length_group)) |> 
  mutate(length_group=ifelse(length>=80 & length<100, 3, length_group)) |> 
  mutate(length_group=ifelse(length>=100 & length<120, 4, length_group)) |> 
  mutate(length_group=ifelse(length>=120 & length<140, 5, length_group)) |> 
  mutate(length_group=ifelse(length>=140 & length<160, 6, length_group)) |> 
  mutate(length_group=ifelse(length>=160 & length<180, 7, length_group)) |> 
  mutate(length_group=ifelse(length>=180, 8, length_group))

numbers_at_length_all_species<-full_join(numbers_at_length_herring, numbers_at_length_sprat) |> 
  full_join(numbers_at_length_stickl)|> 
  full_join(numbers_at_length_other)

#===============================
# Median lengths in length groups
#===============================
# check out histograms on length
# summary(filter(dfB_catch, species==2) |> select(length) )
# df_h<-filter(dfB_catch, species==1) |> select(length)
# df_s<-filter(dfB_catch, species==2) |> select(length)
# df_o<-filter(dfB_catch, species==3) |> select(length)
#ggplot(df_o, aes(x=length))+
#  geom_histogram()


# ========== Herring  =======================
medianL_herring<-c()
N_lh<-length(length_limits_herring)+1 # Number of length groups

# Smallest group: filter small individuals and calculate their median length
medianL_herring<-as.data.frame(dfB_catch|>
              filter(length<length_limits_herring[1], species==1) |> 
                select(-species) |> 
              summarise(medianL=median(length)))[[1]]
for(i in 1:(N_lh-2)){ # groups 2-14
  medianL_herring[i+1]<-length_limits_herring[i]+
    (length_limits_herring[i+1]-length_limits_herring[i])/2
}


# Largest group
medianL_herring[N_lh]<-
  as.data.frame(
    dfB_catch|>
      filter(length>length_limits_herring[N_lh-1], species==1) |> 
      select(-species) |> 
      summarise(medianL=median(length))
  )[[1]]
medianL_herring

# ========== Sprat  =======================

# Just to check out: median lengths of sprat
dfB_catch|>
  filter(#length>140, 
    species==2) |> 
  group_by(length) |> 
  summarise(n=n()) 


N_lsprat<-length(length_limits_sprat)+1 # Number of length groups
medianL_sprat<-c()

# Smallest group: filter small individuals and calculate their median length
medianL_sprat<-as.data.frame(dfB_catch|>
                  filter(length<length_limits_sprat[1], species==2) |> 
                                 select(-species) |> 
                                 summarise(medianL=median(length)))[[1]]
for(i in 1:(N_lsprat-2)){ 
  medianL_sprat[i+1]<-length_limits_sprat[i]+
    (length_limits_sprat[i+1]-length_limits_sprat[i])/2
}


# Largest group
medianL_sprat[N_lsprat]<-
  as.data.frame(
    dfB_catch|>
      filter(length>length_limits_sprat[N_lsprat-1], species==2) |> 
      select(-species) |> 
      summarise(medianL=median(length))
  )[[1]]
medianL_sprat

# ========== Stickleback  =======================

# Just to check out: median lengths of stickleback
dfB_catch|>
  filter(
    species==3) |> 
  group_by(length) |> 
  summarise(n=n()) 


N_lstickl<-length(length_limits_stickl)+1 # Number of length groups
medianL_stickl<-c()

# Smallest group: filter small individuals and calculate their median length
medianL_stickl<-as.data.frame(dfB_catch|>
                               filter(length<length_limits_stickl[1], species==3) |> 
                               select(-species) |> 
                               summarise(medianL=median(length)))[[1]]
for(i in 1:(N_lstickl-2)){ 
  medianL_stickl[i+1]<-length_limits_stickl[i]+
    (length_limits_stickl[i+1]-length_limits_stickl[i])/2
}


# Largest group
medianL_stickl[N_lstickl]<-
  as.data.frame(
    dfB_catch|>
      filter(length>length_limits_stickl[N_lstickl-1], species==3) |> 
      select(-species) |> 
      summarise(medianL=median(length))
  )[[1]]
medianL_stickl


# ========== Other species  =======================
# Just to check out: median lengths of different species other than herring
dfB_catch|>
  filter( 
    species==4) |> 
  group_by(CatchSpeciesCode) |> 
  summarise(x=median(length), n=n()) |> 
  arrange(x)

N_lo<-length(length_limits_other)+1 # Number of length groups
medianL_other<-c()

# Smallest group: filter small individuals and calculate their median length
medianL_other<-as.data.frame(dfB_catch|>
                  filter(length<length_limits_other[1], species==4) |> 
                               select(-species) |> 
                               summarise(medianL=median(length)))[[1]]
for(i in 1:(N_lo-2)){ 
  medianL_other[i+1]<-length_limits_other[i]+
    (length_limits_other[i+1]-length_limits_other[i])/2
}


# Largest group
medianL_other[N_lo]<-
  as.data.frame(
    dfB_catch|>
      filter(length>length_limits_other[N_lo-1], species==4) |> 
      select(-species) |> 
      summarise(medianL=median(length))
  )[[1]]
medianL_other
length_limits_other

# Vector for mid lengths is called meanL, although the points are medians
meanL<-array(NA, dim=c(max(N_lh,N_lsprat,N_lstickl,N_lo),Nspecies))
meanL[,1]<-medianL_herring
meanL[1:N_lsprat,2]<-medianL_sprat
meanL[1:N_lstickl,3]<-medianL_stickl
meanL[1:N_lo,4]<-medianL_other
meanL


# ==============================================

# Sample size per species and rec in a form that feeds to the model
# Lobs[1:Nlengths[s],h,r,s,y]
N_l<-c(N_lh,N_lsprat, N_lstickl, N_lo)

numbers_per_length_group<-numbers_at_length_all_species|> 
  group_by(species, year, rec_ruhnu, HaulNumber, length_group) |> 
  summarise(number_at_length=sum(n)) |> 
  arrange(species,year,HaulNumber,length_group) 
print(n=100, x=numbers_per_length_group)
#View(numbers_per_length_group)


max_group_num<-max(numbers_per_length_group$length_group) #14
L_obs<-array(NA, dim=c(max_group_num, max(Nhaul), Nspecies, Nrec, Nyears)) 
for(y in 1:Nyears){
  for(r in 1:Nrec){
    for(s in 1:Nspecies){
     # y<-5;s<-1; r<-4
      tmp<-numbers_per_length_group|> 
        filter(species==s, year==(y+min_year-1), rec_ruhnu==r) 
      if(dim(tmp)[1]!=0){ # skips this if df is empty -> NA's remain
        tmp<-tmp|>
        arrange(HaulNumber) |> 
        pivot_wider(names_from = HaulNumber, values_from = number_at_length) |> 
        complete(length_group=c(1:14)) |> 
        arrange(length_group) |> 
        ungroup() |> 
        select(-species, -year, -rec_ruhnu, -length_group)
      
        L_obs[,1:dim(tmp)[2],s,r,y]<-as.matrix(tmp) #dim(tmp)[2] = number of hauls  
      }
    }
  }
}
  
L_obs
nL_obs

# NOTE! REPLACE NA's IN LENGTH DATA WHERE NA NOT SUITABLE OR IN REALITY 0
##########################################################################
# For computational reasons, sample size can't be missing so imput sample of 1000 
# for all that are currently NA. Numbers per length will be then predicted by the model 
# (THIS PROPABLY DOES NOT HAPPEN BUT IF IT WOULD, THIS PIECE OF CODE WOULD DEAL WITH IT)
# ...well it certainly does happen, eg. stickleback in rec 2 in 2020...
# in such cases the L_obs must be NA, and not 0

# Note that if you make changes below you must always run the previous Lobs/nLobs 
# code as well, otherwise the loop never goes to the is.na part (if it's already replaced)

# AND
# In cases where sample was not missing, the NA's in G_obs should be replaced with 0s
for(y in 1:Nyears){
  for(r in 1:Nrec){
    for(s in 1:Nspecies){
      for(h in 1:max(Nhaul)){
        #    y<-1;r<-2;s<-3
        if(is.na(nL_obs[h,s,r,y])==T){ # no catch of a particular species
          nL_obs[h,s,r,y]<-1000 # Input imaginary 1000 sample where no sample exists
          
          for(l in 1:N_l[s]){# different species have different number of length groups
            L_obs[l,h,s,r,y]<-NA # replace all observed lengths with NA when no sample exists
          }
        }else{ 
          for(l in 1:N_l[s]){ # different species have different number of length groups
            if(is.na(L_obs[l,h,s,r,y])==T){
              L_obs[l,h,s,r,y]<-0 # Input zero when sample size is not NA but none was observed (==real 0s)
            }
          }
          

        }
    }
  }
  }
}
L_obs
nL_obs

#L_obs[,,2,4,6]
