library(tidyverse)

#criar vetores função c()
clientes <- c("Ana","Alisson","Regis","Otis","Elis","Aria")
valor_fatura <- c(120,3000,10000,561,98,7895)
pago <- c(TRUE,FALSE,TRUE,FALSE,FALSE,TRUE)

tabela_faturas <- data.frame(clientes,valor_fatura,pago)
# 2. Transformações
tabela_faturas <- tabela_faturas |> mutate(perfil=ifelse(valor_fatura>1000,"VIP","COMUM"))
tabela_faturas <- tabela_faturas |> mutate(valor_final=ifelse(pago==FALSE,valor_fatura*1.10,valor_fatura))
# 3. Resumo
resumo_grupos <- tabela_faturas |> group_by(perfil) |> summarise(total_clientes=n(),media_valorf= mean(valor_final))
# 4. Gráfico
grafico <- ggplot(data= tabela_faturas)+ geom_col(aes(x=clientes,y=valor_final,fill= perfil))+labs(
    title="Relatório de Cobrança: Valor Final com Juros",
    subtitle = "Clientes VIP vs COMUM - Destaque de faturamento",
    x = "Nome do Cliente",
    y = "Valor Final (R$)",
    fill = "Categoria de Cliente"
)+ theme_minimal()+scale_fill_manual(values=c("VIP" = "#2c3e50", "COMUM" = "#e74c3c"))
# --- MOSTRAR RESULTADOS ---
print("--- TABELA PROCESSADA ---")
print(tabela_faturas)

print("--- RESUMO POR PERFIL ---")
print(resumo_grupos)

# Exibir o gráfico
httpgd::hgd()
print(grafico)

ggsave("grafico_cobranca.png", plot = grafico, width = 8, height = 6)

