library(tidyverse)
library(dplyr)
library(ggthemes)
library(datasets)
library(tibble)
library(here)
library(skimr)
library(janitor)
library(lubridate)


# Cargamos los datasets

daily_activity_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/dailyActivity_merged.csv")
heartrate_seconds_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/heartrate_seconds_merged.csv")
hourlyCalories_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/hourlyCalories_merged.csv")
hourlyIntensities_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/hourlyIntensities_merged.csv")
hourlySteps_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/hourlySteps_merged.csv")
minuteCaloriesNarrow_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/minuteCaloriesNarrow_merged.csv")
minuteIntensitiesNarrow_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/minuteIntensitiesNarrow_merged.csv")
minuteMETsNarrow_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/minuteMETsNarrow_merged.csv")
sleepDay_csv <-read.csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_4.12.16-5.12.16/Fitabase Data 4.12.16-5.12.16/sleepDay_merged.csv")
#minuteSleep_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/minuteSleep_merged.csv")
minuteStepsNarrow_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/minuteStepsNarrow_merged.csv")
weightLogInfo_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/weightLogInfo_merged.csv")


#is.na(), is.null(x), unique(), duplicated(), str(), summary()
View(minuteSleep_merged_csv) 

is.na(minuteMets_split)
sum(is.na(minuteCaloriesNarrow_merged_csv))
any(is.na(minuteCaloriesNarrow_merged_csv))
is.null(minuteCaloriesNarrow_merged_csv)

any(daily_activity_csv[,"TotalSteps"] == 0)

daily_activity_csv %>% summarise(TotalSteps == 0)

unique(minuteSleep_merged_csv)

str(weightLogInfo_merged_csv)

#Modifica los valores 1,2,3 del dataset minuteSleep_merged por su traduccion (Asleep, Restless, Awake)
#haciendo un parse previo a character

sleepDay_csv <- sleepDay_csv %>%
  mutate(value = as.character(TotalSleepRecords)) %>% 
  mutate(value = case_when(
    value == "1" ~ "Asleep",
    value == "2" ~ "Restless",
    value == "3" ~ "Awake",
    TRUE ~ value  # mantiene otros valores si los hubiera
  ))

#Limpia las columnas con NA en el dataset weightLogInfo_merged
cleaned_weight_csv <- weightLogInfo_merged_csv[, colSums(is.na(weightLogInfo_merged_csv)) == 0]

#Limpiamos la columna LoggedActivitiesDistance de daily_activity, ya que presenta en su mayoria valores 0

daily_activity_csv <- daily_activity_csv %>% select(-LoggedActivitiesDistance)

#Pasamos las fechas a POSIXCT

daily_activity_csv$ActivityDate <- as.POSIXct(daily_activity_csv$ActivityDate, format = "%m/%d/%Y")
t
minuteMETsNarrow_merged_csv <- as.POSIXct(minuteMETsNarrow_merged_csv$ActivityMinute, format = "%m/%d/%Y %I:%M:%S %p")
sleepDay_csv$date <- as.POSIXct(sleepDay_csv$date, format = "%m/%d/%Y %I:%M:%S %p")

heartrate_seconds_csv$Time <- as.POSIXct(heartrate_seconds_csv$Time, format = "%m/%d/%Y %I:%M:%S %p")

#Borramos los NA generados debido al cambio a POSIXct
cleaned_minuteSleep_merged_csv <-na.omit(cleaned_minuteSleep_merged_csv)


##Estudio de la frecuencia cardiaca

#Mediante la columna de Time sacamos la hora y si es por la mañana o la tarde (AM/PM)
heartrate_seconds_csv$Hour <- format(heartrate_seconds_csv$Time,"%H")
heartrate_seconds_csv$AMPM <- format(heartrate_seconds_csv$Time,"%p")

#Recogemos una muestra significativa
heartrate_sample <- heartrate_seconds_csv[1:750000,]

#Agrupamos por hora y mañana o tarde
heartrate_sample_split <- heartrate_sample %>% group_by(AMPM,Hour) %>% summarise(avg_heartrate = mean(Value))

#Mostramos datos
ggplot(data = heartrate_sample_split) + geom_col(aes(x = Hour,y=avg_heartrate),fill = "salmon")+
geom_line(aes(x = Hour,y=avg_heartrate,group = 1,fill = "black"))+  
labs(title="Distribución de ritmo cardiaco a lo largo del día",y="Ritmo cardiaco medio",y="Hora")



#Estudio de las horas diarias de sueño

#Contamos los dias del estudio
# length(unique(cleaned_minuteSleep_merged_csv$Day))
# #Contamos participantes
# length(unique(cleaned_minuteSleep_merged_csv$Id))
# #Cuantas veces aparece cada valor
# table(cleaned_minuteSleep_merged_csv$value)
# #A completar, funcion que devuelve la media de horas de sueño de un participante del estudio
# table(participante1$value=="Asleep")["TRUE"] / 60 / length(unique(participante1$logId))
# #Para todos los participantes
# (table(cleaned_minuteSleep_merged_csv$value=="Asleep")["TRUE"] / 60) / length(unique(cleaned_minuteSleep_merged_csv$logId))

#Transformamos en horas los minutos de sueño de sleepDaily
sleepDay_csv <- mutate(sleepDay_csv,sleep_hours = sleepDay_csv$TotalMinutesAsleep/60, bed_hours=(sleepDay_csv$TotalTimeInBed/60))

#La media nos indica que la cantidad diaria de sueño es de 6.9 horas
mean(sleepDay_csv$TotalMinutesAsleep)/60

ggplot(sleepDay_csv) + geom_point(aes(x=sleep_hours,y=bed_hours,color = value)) + 
geom_point(data =sleepDay_csv %>% filter(sleep_hours == 6.9),
aes(x = sleep_hours, y = bed_hours),
color = "orange", size = 5, shape = 10, fill = "yellow")+
geom_vline(xintercept = 7, linetype = "twodash", color = "black", linewidth = 1) +
geom_vline(xintercept = 9, linetype = "twodash", color = "black", linewidth = 1) +
labs(subtitle ="Horas de sueño vs horas en cama", x = "Horas de sueño", y = "Horas en cama") +
#annotate("text",x=6.5,y=3,label = "7 horas",color="black",fontface = "bold",size=3.5,angle=90) +
#annotate("text",x=8.5,y=3,label = "9 horas",color="black",fontface = "bold",size=3.5,angle=90) +
annotate("text",x=3.5,y=16,label = "En naranja, la media de horas de sueño, unas 6:45 horas",color="black",size=2.3) +
annotate("rect",xmin=7,xmax = 9,ymin = 0,ymax = 17,alpha = .2) +
annotate("text",x=8,y=1,label = "Horas recomendadas",color="black",fontface = "bold",size=2.2)+
scale_color_stata()+
theme_stata()

#Estudio de pasos diarios

#Limpiamos las filas con pasos a 0, entendemos que esto es algun tipo de fallo en el registro

cleaned_steps <- daily_activity_csv %>% filter(TotalSteps != 0)


as.POSIXct(cleaned_steps$ActivityDate, ActivityDate = "%Y/%m/%d")
cleaned_steps$day <- format(cleaned_steps$ActivityDate,"%d")

cleaned_steps_split <- cleaned_steps %>% group_by(day) %>% summarise(avg_steps = mean(TotalSteps))

#Para evitar que nos de un error de valor discreto en escala continua pasamos a numerico el valor de pasos medios

average_steps <-cleaned_steps %>%   summarise(average = mean(TotalSteps, na.rm = TRUE)) %>%
  mutate(average = as.numeric(average))

ggplot(data = cleaned_steps_split) + geom_col(aes(x=day,y=avg_steps),fill="Salmon") + 
  geom_hline(yintercept = 10000,linetype = "twodash",color="black")+
  geom_hline(yintercept = average_steps$average,linetype = "twodash",color="black")+
  labs(title = "Distribución de pasos",x="Dia",y="Media de pasos")+
  annotate("text",x=27,y=8000,label = "Pasos medios",color="black",fontface = "bold",size=3)+
  annotate("text",x=27,y=9550,label = "Pasos recomendados",color="black",fontface = "bold",size=3)

#Estudio de los METs por hora. Los METs son una medida que indica la intensidad
#de la actividad fisica en relacion al gasto energetico en reposo

minuteMets_csv <- read.csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/minuteMETsNarrow_merged.csv")


minuteMets_csv$ActivityMinute <- as.POSIXct(minuteMets_csv$ActivityMinute, format = "%m/%d/%Y %I:%M:%S %p")

#Creamos columnas para la hora 
minuteMets_csv$Hour <- format(strptime(minuteMets_csv$ActivityMinute,"%I:%M:%S %p"), "%H:%M:%S")
minuteMets_csv$Hour <- format(minuteMets_csv$ActivityMinute,"%H")

#Agrupamos en un nuevo dataset por momento del dia y hora
minuteMets_split<-minuteMets_csv %>% group_by(Hour) %>% summarise(avg_mets = mean(METs,na.rm = TRUE))

minuteMets_split <- na.omit(minuteMets_split)

average_mets <-minuteMets_csv %>%   summarise(average = mean(METs, na.rm = TRUE)) %>%
  mutate(average = as.numeric(average))

ggplot(minuteMets_split,aes(x=avg_mets,y=Hour)) + geom_col(fill = "salmon")+
  geom_line(aes(x = avg_mets,y=Hour,group = avg_mets))+
  geom_vline(xintercept = average_mets$average,linetype = "twodash",color="black")+
  labs(title = "Distribución METs por hora",x="METs",y="Hora")+
  annotate("text",x=13,y=3,label = "METs medios",color="black",fontface = "bold",size=3)



ggplot(minuteMets_split,aes(x=Hour,y=avg_mets)) + geom_col(fill = "darkolivegreen3")+
  geom_line(aes(x = Hour,y=avg_mets,group = 1))+
  geom_hline(yintercept = average_mets$average,linetype = "twodash",color="black")+
  labs(title = "Distribución METs por hora",x="Hora",y="METs")+
  annotate("text",y=13,x=3,label = "METs medios",color="black",fontface = "bold",size=3)
  #coord_flip()
  
#Estudio de consumo de calorías por hora

minuteCaloriesNarrow_merged_csv <-read_csv("C:/Users/garci/Desktop/Google Data Analyst course/Casos de estudio/Caso2/datasets/mturkfitbit_export_3.12.16-4.11.16/Fitabase Data 3.12.16-4.11.16/minuteCaloriesNarrow_merged.csv")

minuteCaloriesNarrow_merged_csv$ActivityMinute <- as.POSIXct(minuteCaloriesNarrow_merged_csv$ActivityMinute, format = "%m/%d/%Y %I:%M:%S %p")

#Creamos columnas para la hora 
#minuteCaloriesNarrow_merged_csv$Hour <- format(strptime(minuteMets_csv$ActivityMinute,"%I:%M:%S %p"), "%H:%M:%S")
minuteCaloriesNarrow_merged_csv$Hour <- format(minuteCaloriesNarrow_merged_csv$ActivityMinute,"%H")

#Agrupamos por hora
minuteCalories_split<-minuteCaloriesNarrow_merged_csv %>% group_by(Hour) %>% summarise(sum_calories = sum(Calories,na.rm = TRUE))

minuteCalories_split <- na.omit(minuteCalories_split)

average_calories <-minuteCalories_split %>%   summarise(average = mean(sum_calories, na.rm = TRUE)) %>%
  mutate(average = as.numeric(average))

ggplot(minuteCalories_split,aes(x=Hour,y=sum_calories)) + geom_col(fill = "darkolivegreen3")+
  geom_line(aes(x = Hour,y=sum_calories,group = 1))+
  geom_hline(yintercept = average_calories$average,linetype = "twodash",color="black")+
  labs(title = "Distribución calorías quemadas por hora a lo largo del estudio",x="Hora",y="Calorías")+
  annotate("text",y=90000,x=3,label = "Calorías medias",color="black",fontface = "bold",size=3)