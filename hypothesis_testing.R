pokemon <- read.csv('Pokemon.csv', header = T, sep =',')
pokemon_atk <- pokemon$Attack
pokemon_atck <- pokemon["Attack"]
pokemon123 <- pokemon[ , c(1:4,7)]
pokemon_1_30 <- pokemon [1:30,]
pokemon_1_30_100 <- pokemon [1:30,100]
pokemon_fire <- pokemon[pokemon$Type.1=="Fire",]
pokemon_no_fire <- pokemon[pokemon[6]!="Fire",]
pokemon_big_char <- pokemon[pokemon[7]>150]
fire_big_char <- pokemon [
  pokemon[7]>150 & pokemon[6]=="Fire",
]
pokemon_type <- pokemon[pokemon$Type.2 %in%
                          c("Bug","Fire"),]
sum(is.na(pokemon))
pokemon_NA <-pokemon
pokemon_NA[100,c(1, 3, 7)] <- c(NA, NA, NA)
pokemon_NA[100,]
sum(is.na(pokemon_NA))
colSums(is.na(pokemon_NA)) 
sum(is.na(pokemon_NA$Attack))        
mean(pokemon$Attack)
mean(pokemon_NA$Attack)
mean(pokemon_NA$Attack, na.rm = TRUE)
install.packages('Hmisc', dependencies = TRUE) 
library(Hmisc) 
mean(pokemon$Type.2) 
pokemon_NA[c(100, 345, 678, 701),1] <- c(NA, NA, NA, NA) 
mean(pokemon_NA$Attack, na.rm = TRUE)
pokemon_NA$Attack<-impute(pokemon_NA$Attack, mean)  
mean(pokemon_NA$Attack)
pokemon_NA[c(100, 345, 678, 701),1] <- c(NA, NA, NA, NA)
pokemon_NA$Attack<-impute(pokemon_NA$Attack, mean)
mean(pokemon_NA$Attack)
pokemon_NA[c(100, 345, 678, 701),1] <- c(NA, NA, NA, NA)
pokemon_NA$Attack<-impute(pokemon_NA$Attack, mean)
mean(pokemon_NA$Attack)
pokemon$Type.1<-as.factor(pokemon$Type.1)
pokemon$Type.2<-as.factor(pokemon$Type.2)
summary(pokemon)
mean(pokemon$Attack[pokemon$Type.2=='Fire'])
mean(pokemon$Attack[pokemon$Type.2=='Bug'])
library(dplyr) 
pokemon %>% 
  group_by(Type.2) %>% 
  summarize( 
    avg_Attack = mean(Attack), 
    median_Attack = median(Attack), 
    var_Attack = var(Attack), 
    avg_Speed = mean(Speed), 
    count_values = n() 
  )
t.test(pokemon$Attack, mu=83) 
t.test(pokemon$Attack, mu=83, alternative = "greater") 
pokemons_without_element <- pokemon[pokemon$Type.2 == "", ]
pokemons_with_element <- pokemon[pokemon$Type.2 != "", ]
combined_pokemons <- rbind(pokemons_with_element, pokemons_without_element)
t.test(speed_vector~pokemon_status, pokemon)
vector_from_dataframe <- c(combined_pokemons)
speed_vector <- unlist(pokemon$Speed)
class(combined_pokemons)
pokemon_status <- factor(
  rep("Со стихией", nrow(pokemons_with_element)),
  levels = c("Без стихии", "Со стихией")
)
pokemon_status <- c(
  pokemon_status,
  rep("Без стихии", nrow(pokemons_without_element))
)
combined_pokemons$status <- pokemon_status
# Создание переменной статуса
pokemons_with_element$pokemon_status <- "with_element"
pokemons_without_element$pokemon_status <- "without_element"

# Объединяем данные
combined_pokemons <- rbind(pokemons_with_element, pokemons_without_element)

# Проверка структуры объединенного датафрейма
head(combined_pokemons)

# Выполняем t-тест
t.test(Speed ~ pokemon_status, data = combined_pokemons)
plot(pokemon$Attack, pokemon$Speed, main = "Сила атики", 
     xlab = "Сила", ylab = "Скорость") 
# Столбчатая диаграмма для фактора 
plot(factor(pokemon$Type.1), main = "Стихия покемона", xlab = 
       "Стихия", ylab = "Количество покемонов") 
plot(factor(pokemon$Type.1), pokemon$Attack, main = "Сила атаки",
     xlab = "Стихия покемонов", ylab = "Сила")
plot(pokemon$Attack, pokemon$Defense,
     col = ifelse(combined_pokemons$pokemon_status == "with_element", "red","blue"),
     main = "Наличие 2 стихии",xlab = "Сила",
     ylab = "Защита" ) 
legend("topleft", cex = .8, pch = 1, col = c("red", "blue"), c('есть', 'нет'))

# Создадим таблицу частот для region 
frequency_type <- data.frame(table(pokemon$Type.1)) 
# Переименуем первый столбец таблицы 
colnames(frequency_type)[1] <- "type" 
# Вывод таблицы на экран 
frequency_type
par(mar = c(4, 8, 4, 2)) # изменим поля графика 
barplot(height=frequency_type$Freq, names.arg=frequency_type$type, 
        horiz = TRUE, las = 1, 
        xlab = "Количество покемонов",  
        main = "Распределение покемонов по стихиям") 
# Круговая диаграмма по данным frequency_region 
par(mar = c(2, 3, 3, 2)) # изменим поля графика 
pie(frequency_type$Freq, labels=frequency_type$type, 
    main = "Распределение покемонов по стихиям") 

frequency_type<-frequency_type[order(-frequency_type$Freq, 
                                         decreasing = TRUE),]
# "Ящик с усами" по переменной atk  
par(mar = c(5, 4, 4, 2))# изменим поля графика 
boxplot(pokemon$Attack, main = "Сила")

# "Ящик с усами" по переменной charges с группировкой по smoker 
boxplot(speed_vector~pokemon_status, pokemon,  
        xlab = "Наличие 2 стихии", 
        ylab = "Скорость",  
        main = "Скорость у кого есть/нет 2 стихии")

# Гистограмма по переменной charges с 40 столбиками  
hist(pokemon$Defense, breaks=40, 
     xlab = "Защита", 
     ylab = "Частота",  
     main = "Уровень защиты")

# Гистограмма по переменной charges с вероятностью по оси Y  
hist(pokemon$Defense, prob=TRUE, 
     xlab = "Защита", 
     ylab = "Вероятность",  
     main = "Уровень защиты")