


df <- read.csv("WA_Fn-UseC_-Telco-Customer-Churn.csv")
str(df)
colSums(is.na(df))
library(dplyr)
library(ggplot2)
df %>% filter(is.na(TotalCharges)) %>% select(customerID,tenure,MonthlyCharges,TotalCharges,Churn)

df_clean = df %>% select(-customerID) %>% mutate(TotalCharges= ifelse(is.na(TotalCharges),0,TotalCharges),SeniorCitizen = factor(SeniorCitizen,levels=c(0,1),labels = c("No","Yes")),across(where(is.character),as.factor))
sum(is.na(df_clean))
df_clean
table(df_clean$Churn)
prop.table(table(df_clean$Churn))*100

ggplot(df_clean,aes(x = Churn,fill = Churn))+geom_bar(width = 0.5) + labs(title = "Customer Churn Distribution",subtitle = "Retained vs Churned",x = "Customer Churn Status",y = "no.of customers")+ theme_minimal()
ggplot(df_clean,aes(x = Contract,fill = Churn))+ geom_bar(position = "fill")+labs(title = "churnrate vs contracttype",x = "contract type",y = "proportion of customers")+ theme_minimal()
contract_table <- table(df_clean$Contract,df_clean$Churn)
contract_table
chisq.test(contract_table)
View(df_clean)
ggplot(df_clean,aes(x = Churn,y = tenure,fill = Churn))+geom_boxplot()+labs(title = "customers tenure by churn status",x = "churnstatus",y = "tenure(months))")+ theme_minimal()
wilcox.test(tenure ~ Churn,data = df_clean)
ggplot(df_clean,aes(x = Churn,y = MonthlyCharges,fill = Churn))+ geom_boxplot()+labs(title = "monthly charges by churn",x = "churn status",y = "monthlycharges")+ theme_minimal()
wilcox.test(MonthlyCharges ~ Churn,data = df_clean)

ggplot(df_clean,aes(x = InternetService,fill = Churn))+geom_bar(position = "fill")+labs(title = "churn rate by intrnetservicetype",x = "internetservice",y = "proportion of customers")+ theme_minimal()
ggplot(df_clean,aes(x = InternetService,y = MonthlyCharges,fill = Churn))+geom_boxplot()+labs(title = "Monthlychargesby internet service and churn",x = "internet service",y = "monthly charges")+ theme_minimal()
chisq.test(table(df_clean$InternetService,df_clean$Churn))


df_model <- df_clean %>% mutate(TenureGroup = case_when(tenure <= 12 ~ "0-1 year",tenure <= 24 ~ "1-2 year",tenure <= 48 ~ "2-4 years",TRUE ~ "4+years") %>% as.factor)
table(df_model$TenureGroup,df_model$Churn)

set.seed(42)



sample_index <- sample(1:nrow(df_model),size = 0.8 * nrow(df_model))
train_data <- df_model[sample_index,]
test_data <- df_model[-sample_index,]
nrow(train_data)
nrow(test_data)
nrow(test_data)
log_model <- glm(Churn ~ .,data = train_data,family = "binomial")
summary(log_model)
pred_probs <- predict(log_model,newdata = test_data ,type = "response")
head(pred_probs)
pred_class <- ifelse(pred_probs > 0.5,"Yes","No") %>% as.factor()
conf_matrix <- table(Predicted = pred_class,Actual = test_data$Churn)
accuracy <- sum(diag(conf_matrix))/sum(conf_matrix)
recall <- conf_matrix["Yes","Yes"]/sum(conf_matrix[,"Yes"])
precision <- conf_matrix["Yes","Yes"]/sum(conf_matrix["Yes",])
pred_class_tuned <- ifelse(pred_probs > 0.35,"Yes","No") %>% as.factor()
conf_tuned <- table(Predicted = pred_class_tuned,Actual = test_data$Churn)
conf_tuned["Yes","Yes"]/sum(conf_tuned[,"Yes"]) * 100