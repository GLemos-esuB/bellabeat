#Instalando e carregando pacotes

install.packages("tidyverse")
install.packages("skimr")
install.packages("scales")

library(tidyverse)
library(skimr)
library(scales)

#Carregando .csv

activity <- read.csv("dailyActivity_merged.csv")
calories <- read.csv("hourlyCalories_merged.csv")
intensities <- read.csv("hourlyIntensities_merged.csv")
steps<- read.csv("hourlySteps_merged.csv")
sleep <- read.csv("sleepDay_merged.csv")
weight<- read.csv("weightLogInfo_merged.csv")

#Explorando Arquivos

View(activity)
str(activity)

View(calories)
str(calories)

View(intensities)
str(intensities)

View(steps)
str(steps)

View(sleep)
str(sleep)

View(weight)
str(weight)

#Verificando quantos Id's únicos existem

n_unique(activity$Id)
n_unique(calories$Id)
n_unique(intensities$Id)
n_unique(sleep$Id)
n_unique(steps$Id)
n_unique(weight$Id)

#Verificando Id's duplicados

sum(duplicated(activity))
sum(duplicated(calories))
sum(duplicated(intensities))
sum(duplicated(sleep))
sum(duplicated(steps))
sum(duplicated(weight))

#Removendo tabelas que possuem Id's únicos insuficientes

rm(weight) #Possui apenas 8 Id's únicos

#sleep que posuia 24 Id's únicos foi mantido apenas para estudo, normalmente seria excluído

#Removendo valores duplicados revelados pelo "sum"

sleep <- sleep %>% 
  distinct() %>% 
  drop_na()

#Padroniação de Datas

activity <- activity %>% 
  mutate(ActivityDate = mdy(ActivityDate))

calories <- calories %>% 
  mutate(ActivityHour = mdy_hms(ActivityHour)) %>% 
  mutate(
    Date = as_date(ActivityHour),
    Time = format(ActivityHour, "%H:%M:%S")
  )

intensities <- intensities %>% 
  mutate(ActivityHour = mdy_hms(ActivityHour)) %>% 
  mutate(
    Date = as_date(ActivityHour),
    Time = format(ActivityHour, "%H:%M:%S")
  )

sleep <- sleep %>% 
  mutate(SleepDay = mdy_hms(SleepDay)) %>% 
  mutate(
    Date = as_date(SleepDay),
    Time = format(SleepDay, "%H:%M:%S")
  )

steps <- steps %>% 
  mutate(ActivityHour = mdy_hms(ActivityHour)) %>% 
  mutate(
    Date = as_date(ActivityHour),
    Time = format(ActivityHour, "%H:%M:%S")
  )

#Unindo Datasets

activity_sleep_merged <- activity %>% 
  left_join(sleep, by = c("Id" = "Id", "ActivityDate" = "Date"))

#Criando categorias baseado na quantidade de passos

activity_sleep_merged <- activity_sleep_merged %>%
  mutate(UserType = case_when(
    TotalSteps < 5000 ~ "Sedentário",
    TotalSteps >= 5000 & TotalSteps < 7500 ~ "Pouco Ativo",
    TotalSteps >= 7500 & TotalSteps < 10000 ~ "Moderadamente Ativo",
    TotalSteps >= 10000 & TotalSteps < 12500 ~ "Ativo",
    TotalSteps >= 12500 ~ "Muito Ativo"
  ))

#Ajustando hierarquia

activity_sleep_merged$UserType <- factor(
  activity_sleep_merged$UserType, 
  levels = c("Sedentário", "Pouco Ativo", "Moderadamente Ativo", "Ativo", "Muito Ativo")
  )

activity_summary$UserType <- factor(
  activity_summary$UserType, 
  levels = c("Sedentário", "Pouco Ativo", "Moderadamente Ativo", "Ativo", "Muito Ativo")
)

sleep_efficiency$UserType <- factor(
  sleep_efficiency$UserType, 
  levels = c("Sedentário", "Pouco Ativo", "Moderadamente Ativo", "Ativo", "Muito Ativo")
  )

# Criando a tabela de frequências (%)

activity_summary <- activity_sleep_merged %>%
  group_by(UserType) %>%
  summarise(count = n()) %>%
  mutate(percent = count / sum(count))

#Criando a tabela de média de intensidade

intensities_avg <- intensities %>% 
  group_by(Time) %>% 
  summarise(AvgIntensity = mean(TotalIntensity))

#Criando a tabela média de atividades por hora

intensities_avg <- intensities_avg %>% 
  mutate(Time = hms(Time)) %>% 
  mutate(Time = hour(Time))

#Criando a tabela de Eficiência do Sono

sleep_efficiency <- activity_sleep_merged %>% 
  mutate(Efficiency = (TotalMinutesAsleep / TotalTimeInBed)*100)

#Criando tabela com dias da semana

days_steps_sleep <- activity_sleep_merged %>% 
  mutate(weekday = wday(ActivityDate, label = TRUE, abbr = FALSE)) %>% 
  mutate(weekday = factor(weekday,
                          levels = c("segunda-feira", "terça-feira", "quarta-feira", 
                                     "quinta-feira", "sexta-feira", "sábado", "domingo")))

#Criando tabela de  média de passos por dia

summary_days <- days_steps_sleep %>% 
  group_by(weekday) %>% 
  summarise(
    steps_mean = mean(TotalSteps),
    sleep_mean = mean(TotalMinutesAsleep, na.rm = TRUE)
    )

#Visualiações:

#Passos x Sono

ggplot(data = activity_sleep_merged, mapping = aes(x=TotalSteps, y=TotalMinutesAsleep))+
#Pontos de Dispersão
  geom_point(alpha = 0.5, aes(color = UserType))+
#Linha de Variação Média
  geom_smooth(color = "black")+
#Linha Horizontal para Comparação
  geom_hline(yintercept = 420, color = "red", linetype = "dotted", size = 1)+
#Anotação "Meta: 7h" no grafico
  annotate("text", x = 19000, y = 450, label = "Meta: 7h", color = "red")+
#Limitador do Tamanho do Gráfico
  scale_x_continuous(limits = c(0, 20000), labels = label_number(big.mark = "."))+
#Elementos Descritivos do Gráfico
  labs(title = "Quantidade de Passos x Minutos de Sono",
       x = "Total de Passos",
       y = "Minutos Dormidos",
       color = "Perfil do Usuário")+
#Deixa o Gráfico mais "Clean"
  theme_minimal()



#Passos x Sono 2

ggplot(activity_sleep_merged, aes(x=TotalSteps, y=TotalMinutesAsleep, color = UserType))+
#Pontos de Dispersão
  geom_point(alpha = 0.5)+
#Linha Reta de Variação Média
  geom_smooth(method = "lm", color = "black")+
#
  facet_wrap(~UserType, scales = "free_x")+
#Linha Horizontal para Comparação
  geom_hline(yintercept = 420, color = "red", linetype = "dotted", size = 1)+
#Elementos Descritivos do Gráfico
  labs(title = "Quantidade de Passos x Minutos de Sono",
       x = "Total de Passos",
       y = "Minutos Dormidos")+
#Deixa o Gráfico mais "Clean"
  theme_minimal()+
#Retirando a legenda que ficaria redundante
  theme(legend.position = "none")



#Distribuição por Nível de Atividade

ggplot(activity_summary, aes(x = UserType, y = count, fill = UserType))+
#Gráfico de Barras baseado na tabela de frequencias, por isso o identity
  geom_bar(stat = "identity")+
#Adicionando a % para que não seja necessário fazer um gráfico de Pizza
  geom_text(aes(label = percent(percent)), vjust = -0.5, size = 4)+
#Elementos Descritivos do Gráfico
  labs(title = "Distribuição dos Níveis de Atividade",
       x = "Nível de Atividade",
       y = "Quantidade de Registros")+
#Retirando a legenda que ficaria redundante 
  theme(legend.position = "none")



#Intensiade Média de Atividade por Hora

ggplot(data = intensities_avg, aes(x = Time, y = AvgIntensity))+
#Linha da média
  geom_line(color = "lightblue", size = 1)+
#Pontos para destacar cada hora
  geom_point(color = "blue", size = 2)+
#Garante que as horas apareçam de 2 em 2
  scale_x_continuous(breaks = seq(0, 23, by = 2))+
#Elementos Descritivos do Gráfico
  labs(title = "Intensidade Média de Atividade por Hora",
       subtitle = "Picos de atividade durante o dia",
       x = "Hora do Dia (0-23h)",
       y = "Intensidade Média")+
#Deixa o Gráfico mais "Clean"
  theme_minimal()



#Caloria x Passos

ggplot(activity_sleep_merged, aes(x = TotalSteps, y = Calories, color = UserType))+
#Pontos de Dispersão
  geom_point(alpha = 0.5)+
#Linha Reta de Variação Média
  geom_smooth(method = "lm", color = "black")+
  facet_wrap(~UserType, scales = "free_x")+
  labs(title = "Esforço Físico x Queima Calórica",
       x = "Total de Passos",
       y = "Calorias Queimadas",)+
#Deixa o Gráfico mais "Clean"
  theme_minimal()+
#Retirando a legenda que ficaria redundante
  theme(legend.position = "none")


  
#Eficiência do Sono

ggplot(data = sleep_efficiency, aes(x = UserType, y = Efficiency, fill = UserType))+
#Destaca usuários com sono muito ruim
  geom_boxplot(outlier.color = "red", outlier.shape = 1)+
#
  facet_wrap(~UserType, scales = "free_x")+
#Elementos Descritivos do Gráfico
  labs(title = "Análise da Qualidade do Sono",
       subtitle = "Eficiência = (Tempo Dormindo / Tempo na Cama) * 100",
       x = "Nível de Atividade",
       y = "Eficiência do Sono (%)")+
#Deixa o Gráfico mais "Clean"
  theme_minimal()+
#Retirando a legenda que ficaria redundante
  theme(legend.position = "none")



#
ggplot(summary_days, aes(x = weekday, y = steps_mean, fill = weekday)) +
  geom_col() +
  geom_hline(yintercept = 7500)+
  labs(title = "Atividade por Dia", x = "", y = "Média de Passos") +
  theme_minimal() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))

#
ggplot(summary_days, aes(x = weekday, y = sleep_mean, fill = weekday)) +
  geom_col() +
  geom_hline(yintercept = 420)+
  labs(title = "Sono por Dia", x = "", y = "Média de Minutos") +
  theme_minimal() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))
