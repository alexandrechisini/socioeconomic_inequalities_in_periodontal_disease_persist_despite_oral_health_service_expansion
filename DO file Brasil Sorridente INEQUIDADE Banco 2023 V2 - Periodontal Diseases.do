********************************************************************************
* Do File - Análise Brasil Sorridente 2023 - Organização das Variáveis Inequidade - Doença periodontal

* Do file realizado em 04-07-2026
********************************************************************************


********************************************************************************
* Vamos trabalhar com 12 em diante. Em 12 não se mediu bolsa****
drop if idade < 6

* Região			regiao
* Sexo é 			sexo
* Renda é 			rendafamiliar
* Escolaridade		escola
* Raça				raça
* CPOD				cpod

********************************************************************************
* Covariáveis

* Idade
generate idade_cat = idade
recode idade_cat 5=0 12=1 15/19=2 35/44=3 65/74=4

la val idade_cat idade_cat
la define idade_cat 0"5 years" 1"12 years" 2"15 to 19 years" 3"35 to 44 years" 4"65 to 74 years" 

********************************************************************************
* Estratificadores

* Renda
generate renda = rendafamiliar
recode renda 0/500=0 501/1500=1 1501/2500=2 2501/max=3 
recode renda 1500.9=2 2500.08=3   2500.9=3
la val renda renda
la define renda 0"0 - 500" 1"501 - 1.500" 2"1.501 a 2.500" 3"2.501 a max" 

* Renda Corrigida Pela Inflação
generate renda_corrigida = rendafamiliar
recode renda_corrigida 0/1438=0 1439/4314=1 4315/7190=2 7191/max=3
la val renda_corrigida renda_corrigida
la define renda_corrigida 0"0 - 500" 1"501 - 1.500" 2"1.501 a 2.500" 3"2.501 a max"

* Escolaridade 
generate escola = anosestudo
recode escola 0/8=0 9/11=1 12/max=2 88=.
la val escola escola
la define escola 0"0 a 8 Anos" 1"9 a 11 Anos" 2"12 ou mais"

* Cárie Não tratada
*generate carie2 = cariado_total
*recode carie2 1/max=1
*la val carie2 carie2
* la define carie2 0"sem carie" 1"com carie"

* Raça
generate raça = cor_raca
recode raça 9=.
la val raça raça
la define raça 1"Branco" 2"Preta" 3"Amarela" 4"Parda" 5"Indigena"

* Número de bens (varia de 0 a 11)
recode televisao 9=0
recode geladeira 9=0
recode aparelhosom 9=0
recode microondas 9=0
recode telfixo 9=0
recode telcelular 9=0
recode maqlavarroupa 9=0
recode maqlavarlouca 9=0
recode computador 9=0 
recode carros 9=0
egen bens = rowtotal(televisao geladeira aparelhosom microondas telfixo telcelular maqlavarroupa  maqlavarlouca computador carros )
xtile bens_5 = bens, nq (5)

* Crowding - Densidade domiciliar
* pessoas_dom      * Quantas pessoas residem nesta casa?
* dormitorio_dom   * Quantos cômodos servem de dormitório neste domicílio?
generate crowding =  pessoas_dom / dormitorio_dom 

* Dor dental
*generate dor = dor_dente
*recode dor 9=.
*la val dor dor
*la define dor 0"não" 1"sim"

* Perda dental
* Ao menos uma perda dental permanente: perdido_cat
*generate perdido_cat = perdido
*recode perdido_cat 1/32=1
*la val perdido_cat perdido_cat
*la define perdido_cat 0"Sem perda dental" 1"Perda (ao menos um dente perdido)"

* Dentição Funcional
*generate dentiçao_funcional = perdido    ********************AJUSTAR a partir daqui
*recode dentiçao_funcional 0/21=1
*la val dentiçao_funcional dentiçao_funcional
*la define dentiçao_funcional 0"Com Dentição Funcional" 1"Sem Dentição Funcional"

* Cárie Radicular
*generate carie_radicular = raiz_cariada_total
*recode carie_radicular 1/max=1
*la val carie_radicular carie_radicular
*la define carie_radicular 0"Sem Cárie" 1"Com Cárie"

********************************************************************************
* Desfecho - Cárie Radicular
********************************************************************************
* Doença Periodontal CPI
generate CPI_cat = cpi
recode CPI_cat 0/2=0 3/4=1 9=.
la val CPI_cat CPI_cat
la define CPI_cat 0"Saudável" 1"Periodontite CPI(3/4)"
ta CPI_cat

generate CPI_cat_adolescentes = cpi
recode CPI_cat_adolescentes 9=.
recode CPI_cat_adolescentes 0/9=. if idade_cat!=1

generate CPI_cat_adolescentes_Sang = CPI_cat_adolescentes
recode CPI_cat_adolescentes_Sang 2=0
la val CPI_cat_adolescentes_Sang CPI_cat_adolescentes_Sang
la define CPI_cat_adolescentes_Sang 0"Saudável" 1"Sangramento"

generate CPI_cat_adolescentes_Calc = CPI_cat_adolescentes
recode CPI_cat_adolescentes_Calc 1=0 2=1
la val CPI_cat_adolescentes_Calc CPI_cat_adolescentes_Calc
la define CPI_cat_adolescentes_Calc 0"Saudável" 1"Cálculo"

* Doença Periodontal PIP
generate PIP = pip 
recode PIP 1/4=1 9=.
la val PIP PIP
la define PIP 0"Sem perda de inserção" 1"Peerda de inserção >=4"
ta PIP


********************************************************************************
* ANÁLISE FATORIAL EXPLORATÓRIA E CONFIRMATÓRIA
********************************************************************************
xtile crowding_cat = crowding, n(5)

* Exploratória
factor bens escola rendafamiliar if idade_cat>=3, factor(1)
factor  bens rendafamiliar crowding if idade_cat<3


* Confirmatória
*sem (SES ->  bens escola rendafamiliar), method(mlmv)
gsem (bens <- SES) (rendafamiliar <- SES) (escola <- SES, ologit) (escola <- crowding) if idade_cat >= 3, latent(SES) 


* Gerando o Fator
predict fator_ses if idade_cat >= 3, latent(SES)
xtile SES_adulto = fator_ses, nq(5)

* Cargas padronizadas
*sem, standardized

* Índices de Modificação
*estat mindices

* Ajuste global do modelo (fit)
*estat gof, stats(all)

gsem (bens <- SES) (crowding <- SES) (rendafamiliar <- SES) if idade_cat < 3, latent(SES) 
predict fator_ses_2 if idade_cat < 3, latent(SES)
xtile SES_criança = fator_ses_2, nq(5)

* vou apagar para gerar dentro do MICE
drop SES_criança fator_ses_2 SES_adulto fator_ses


* Pontos de corte recomendados
* https://imaging.mrc-cbu.cam.ac.uk/statswiki/FAQ/thresholds

********************************************************************************
* Aqui eu vou criar uma variável ID, pra depois ficar mais fácil de importar
* Depois vou exportar para o R para rodar a análise
********************************************************************************
* Criar ID sequencial
*gen ID = _n

*keep ID bens escola rendafamiliar crowding crowding_cat idade_cat

********************************************************************************
* Vamos importar do R
********************************************************************************
*merge 1:1 ID using "C:\BACKUP 3\02 - PESQUISA - Alexandre 24-09-2025\00 - ARTIGOS\SB Brasil 2023\XX - Artigo Inequidade Dor Dental Adultos\01 - Análise\Análise R - SEM\Banco_SES_2023_Adulto.dta"
*drop _merge

*merge 1:1 ID using "C:\BACKUP 3\02 - PESQUISA - Alexandre 24-09-2025\00 - ARTIGOS\SB Brasil 2023\XX - Artigo Inequidade Dor Dental Adultos\01 - Análise\Análise R - SEM\Banco_SES_2023_criança.dta"
*drop _merge

*gen SES = .
*replace SES = SES_pred_2 if idade_cat < 3
*replace SES = SES_pred if idade_cat >= 3

*xtile SES_5_crianca = SES if idade_cat < 3, n(5)
*xtile SES_5_adulto = SES if idade_cat >= 3, n(5)



********************************************************************************
* Verificação das variáveis com missing
********************************************************************************
* Frequência de missing
misstable summarize regiao sexo idade_cat raça escolaridade CPI_cat PIP renda  bens crowding

local N = _N
misstable summarize regiao sexo idade_cat raça escolaridade CPI_cat PIP renda  bens crowding , generate(miss_)
foreach var of varlist miss_* {
    quietly summarize `var'
    display "`var': " r(mean)*100 "% missing"
}



*Calcular os Standardized Mean Differences (SMDs) Diferenças padronizadas das médias para Attition Level Evaluation

* Geral a variável missing (presença / ausência)
generate renda_missing = rendafamiliar
recode renda_missing 0=1 2/max=1
recode renda_missing .=0 if renda_missing==.
la val renda_missing renda_missing
la define renda_missing 0"missing" 1"Não Missing"

generate CPI_cat_missing = cpi
recode CPI_cat_missing 0=1 2/max=1
recode CPI_cat_missing .=0 if CPI_cat_missing==.
la val CPI_cat_missing CPI_cat_missing
la define CPI_cat_missing 0"missing" 1"Não Missing"
ta CPI_cat_missing

generate PIP_missing = pip
recode PIP_missing 0=1 2/max=1
recode PIP_missing .=0 if PIP_missing==.
recode PIP_missing 0=. if idade_cat<3
recode PIP_missing 1=. if idade_cat<3
la val PIP_missing PIP_missing
la define PIP_missing 0"missing" 1"Não Mis
ta PIP_missing



* 1. Instalar o pacote stddiff
* ssc install stddiff

// 2. Calcular SMDs para todas as variáveis contínuas
* stddiff varlist, by(grupo)     // varlist são suas variáveis de interesse. grupo é a variável que indica se o participante foi seguido ou perdido (0 = seguido, 1 = perdido)

// 2. Calcular SMDs para todas as variáveis CATEGÓRICAS. Tem que adicionar o "i."
* stddiff i.varlist, by(grupo)   

stddiff i.regiao i.sexo i.idade_cat i.raça i.escola  i.CPI_cat i.PIP bens crowding , by(renda_missing)

stddiff i.regiao i.sexo i.idade_cat i.raça i.escola i.renda_corrigida  bens crowding , by(CPI_cat_missing)

stddiff i.regiao i.sexo i.idade_cat i.raça i.escola  i.renda_corrigida i.CPI_cat bens crowding , by(PIP_missing)

* Interpretação:
* SMD < 0,1 → Diferença desprezível.
* 0,1 – 0,3 → Pequena diferença.
* 0,3 – 0,5 → Diferença moderada.
* > 0,5 → Grande diferença.



********************************************************************************
* Descritiva
********************************************************************************
svyset setor [pweight=wi_pesodel], strata(estrato) vce(linearized) singleunit(certainty)

* Tabela 1
svy: prop i.regiao
svy: prop i.sexo

* Tabela 2

* Essa para a primeira coluna:
svy: prop regiao if CPI_cat!=.

svy: prop CPI_cat if regiao==1 & idade_cat>1
svy: prop PIP if idade_cat>2 & regiao==1

svy: prop CPI_cat_adolescentes_Sang if  regiao==1
svy: prop CPI_cat_adolescentes_Calc  if regiao==1


********************************************************************************
* MICE
********************************************************************************
* Limpar configuração (se precisar)
mi stset, clear

* Definir para colocar as variáveis/bancos no formato long
mi set mlong 

* Variáveis que serão imputadas
mi register imputed  escola rendafamiliar crowding  idade_cat 

* Variáveis preditoras
mi register regular regiao sexo i.raça bens

mi impute chained ///
    (regress) crowding rendafamiliar ///
	(ologit, augment)   escola ///
    = i.regiao i.sexo i.idade_cat i.bens, add(40) rseed(21) force

**** SELECIONAR MELHOR MODELO ****
* Se for ordinal                 Usar    (ologit)
* Se for multinomial (sem ordem) Usar    (mlogit)
* Se for contínua                Usar    (regress)
* Se for Binária                 Usar    (logit)


* Testar esse abaixo:

*mi impute chained ///
*    (regress) crowding rendafamiliar idade ///
*    (ologit, augment) escola bens idade_cat ///
*    (logit) sexo ///
*    = crowding rendafamiliar idade escola bens idade_cat sexo ///
*      i.regiao i.raça, add(40) rseed(21)


********************************************************************************
* Qualquer recategorização aqui vai precisar ser feita usando "mi xeq:"
* ----------------------------------------------------------------------
* Criando os desfechos como decil
*mi xeq: xtile posição_social_10 = pos_social, nq(10)

* ---------------------------------------------------------------------------

********************************************************************************
* IPW - Inverse Probability of Weighting
********************************************************************************
* É importante criar o IPW em dados sem missig (preditores) pois se nao ele nao consegue estimar
* os pesos das pessoas com missing ele só estima de quem tem os dados completos. detalhe importante

mi xeq: generate missing = CPI_cat_missing
mi xeq: recode missing 1=0 0=1
mi xeq: recode missing 0=1 if cpi==9 
mi xeq: la val missing missing 
mi xeq: la define missing 0"Acompanhado" 1"missing"

mi xeq: logit missing  i.regiao i.sexo i.idade_cat i.raça rendafamiliar i.escola i.bens
mi xeq: predict p_missing, pr
mi xeq: generate p_obs = 1 - p_missing
* Estabilizar pesos. Vamos ver a média
*mi xeq: mean p_obs
* Aqui é necessário mudar pelo valor médio
*mi xeq: generate iptw_stab = 0.82 / p_obs

* Aqui faz automático:
mi xeq: summarize p_obs
mi xeq: egen mean_p = mean(p_obs)
mi xeq: generate iptw_stab = mean_p / p_obs
mi xeq: summarize iptw_stab


* Como tinha alguns missing values nos preditores, alguns missing permaneceram. 
* então vou precisar ajustar pois geraram alguns IPTW missing.
mi xeq: replace iptw_stab = 1 if iptw_stab==.
mi xeq: summarize iptw_stab


********************************************************************************
* ANÁLISE FATORIAL EXPLORATÓRIA E CONFIRMATÓRIA dentro do MICE
********************************************************************************

* Confirmatória
*sem (SES ->  bens escola rendafamiliar), method(mlmv)
mi xeq: gsem (bens <- SES) (rendafamiliar <- SES) (escola <- SES, ologit) if idade_cat >= 3, latent(SES) 

* Gerando o Fator
mi xeq: predict fator_ses if idade_cat >= 3, latent(SES)
mi xeq: xtile SES_adulto = fator_ses, nq(5)

* Confirmatória
mi xeq: gsem (bens <- SES) (crowding <- SES) (rendafamiliar <- SES) if idade_cat < 3, latent(SES) 
mi xeq: predict fator_ses_2 if idade_cat < 3, latent(SES)
mi xeq: xtile SES_criança = fator_ses_2, nq(5)


********************************************************************************
* Análise de Inequidade
********************************************************************************
* Ajustar pesos com IPTW
mi xeq: generate peso = wi_pesodel * iptw_stab 
mi xeq: gen peso2 = round(peso)
mi xeq: gen wi_pesodel2 = round(wi_pesodel)

* SVY 
* A variável "wi_pesodel" é a variável de peso. Porém, ela está com virgula. é necessário mudar para ponto
* svyset [pweight=peso], strata(estrato) psu(psu)
* svyset setor [pweight=peso], strata(estrato) vce(linearized) singleunit(certainty)

*--------------------- PPD ≥4 mm -----------------------------------------------
* Sensibilidade
mi estimate, cmdok: siilogit SES_criança CPI_cat if idade_cat==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==4 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_criança CPI_cat if idade_cat==2 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==4 [w=wi_pesodel], nograph
*-----
* * Sensibilidade
mi estimate, cmdok: cixr SES_criança CPI_cat if idade_cat==2 [w=peso2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==3 [w=peso2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==4 [w=peso2], nograph
* 
mi estimate, cmdok: cixr SES_criança CPI_cat if idade_cat==2 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==3 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==4 [w=wi_pesodel2], nograph

*--------------------- CAL ≥4 mm  -----------------------------------------------
* Sensibilidade
mi estimate, cmdok: siilogit SES_adulto PIP if idade_cat==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_adulto PIP if idade_cat==4 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_adulto PIP if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto PIP if idade_cat==4 [w=wi_pesodel], nograph
*-----
* Sensibilidade
mi estimate, cmdok: cixr SES_adulto PIP if idade_cat==3 [w=peso2], nograph
mi estimate, cmdok: cixr SES_adulto PIP if idade_cat==4 [w=peso2], nograph
* 
mi estimate, cmdok: cixr SES_adulto PIP if idade_cat==3 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto PIP if idade_cat==4 [w=wi_pesodel2], nograph

*--------------------- Gingival Bleedeing  --------------------------------------
* Sensibilidade
mi estimate, cmdok: siilogit SES_criança CPI_cat_adolescentes_Sang if idade_cat==1 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_criança CPI_cat_adolescentes_Sang if idade_cat==1 [w=wi_pesodel], nograph
*-----
* Sensibilidade
mi estimate, cmdok: cixr SES_criança CPI_cat_adolescentes_Sang if idade_cat==1 [w=peso2], nograph
*
mi estimate, cmdok: cixr SES_criança CPI_cat_adolescentes_Sang if idade_cat==1 [w=wi_pesodel2], nograph

*--------------------- Calculus  -----------------------------------------------
* Sensibilidade
mi estimate, cmdok: siilogit SES_criança CPI_cat_adolescentes_Calc if idade_cat==1 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_criança CPI_cat_adolescentes_Calc if idade_cat==1 [w=wi_pesodel], nograph
*-----
* Sensibilidade
mi estimate, cmdok: cixr SES_criança CPI_cat_adolescentes_Calc if idade_cat==1 [w=peso2], nograph
*
mi estimate, cmdok: cixr SES_criança CPI_cat_adolescentes_Calc if idade_cat==1 [w=wi_pesodel2], nograph


********************************************************************************
* Análise de Sensibilidade Pattern-Mixture
********************************************************************************
* Criar indicador de valores imputados (1 se imputado, 0 se observado)
mi passive: generate imputado = (_mi_m > 0)

********************************************************************************
* Maior
********************************************************************************
*Gerar renda_maior
mi passive: generate SES_criança_maior = SES_criança
mi passive: generate SES_adulto_maior = SES_adulto

* Adicionar um aumento nas variável renda_corrigida, mas só nas variáveis imputadas
mi passive: replace SES_criança_maior = SES_criança_maior + 1 if ((missing==1) & (imputado==1))
mi passive: replace SES_adulto_maior = SES_adulto_maior + 1 if ((missing==1) & (imputado==1))

* Limitar ao máximo da escala
mi passive: replace SES_criança_maior = 5 if SES_criança_maior > 5
mi passive: replace SES_adulto_maior = 5 if SES_adulto_maior > 5


* Realizar as análises de sensibilidade 
*--------------------- PPD ≥4 mm -----------------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_maior CPI_cat if idade_cat==2 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_maior CPI_cat if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_maior CPI_cat if idade_cat==4 [w=wi_pesodel], nograph
*-----
mi estimate, cmdok: cixr SES_criança_maior CPI_cat if idade_cat==2 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto_maior CPI_cat if idade_cat==3 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto_maior CPI_cat if idade_cat==4 [w=wi_pesodel2], nograph

*--------------------- CAL ≥4 mm  -----------------------------------------------
*
mi estimate, cmdok: siilogit SES_adulto_maior PIP if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_maior PIP if idade_cat==4 [w=wi_pesodel], nograph
*-----
mi estimate, cmdok: cixr SES_adulto_maior PIP if idade_cat==3 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto_maior PIP if idade_cat==4 [w=wi_pesodel2], nograph

*--------------------- Gingival Bleedeing  --------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_maior CPI_cat_adolescentes_Sang if idade_cat==1 [w=wi_pesodel], nograph
*-----
mi estimate, cmdok: cixr SES_criança_maior CPI_cat_adolescentes_Sang if idade_cat==1 [w=wi_pesodel2], nograph

*--------------------- Calculus  ------------------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_maior CPI_cat_adolescentes_Calc if idade_cat==1 [w=wi_pesodel], nograph
*-----
mi estimate, cmdok: cixr SES_criança_maior CPI_cat_adolescentes_Calc if idade_cat==1 [w=wi_pesodel2], nograph

********************************************************************************
* Menor
********************************************************************************
*Gerar renda_menor
mi passive: generate SES_criança_menor = SES_criança
mi passive: generate SES_adulto_menor = SES_adulto

* Adicionar um aumento nas variável renda_corrigida, mas só nas variáveis imputadas
mi passive: replace SES_criança_menor = SES_criança_menor - 1 if ((missing==1) & (imputado==1))
mi passive: replace SES_adulto_menor = SES_adulto_menor - 1 if ((missing==1) & (imputado==1))

* Limitar ao máximo da escala
mi passive: replace SES_criança_menor = 1 if SES_criança_menor < 1
mi passive: replace SES_adulto_menor = 1 if SES_adulto_menor < 1


* Realizar as análises de sensibilidade 
*--------------------- PPD ≥4 mm -----------------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_menor CPI_cat if idade_cat==2 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_menor CPI_cat if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_menor CPI_cat if idade_cat==4 [w=wi_pesodel], nograph
*-----
mi estimate, cmdok: cixr SES_criança_menor CPI_cat if idade_cat==2 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto_menor CPI_cat if idade_cat==3 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto_menor CPI_cat if idade_cat==4 [w=wi_pesodel2], nograph

*--------------------- CAL ≥4 mm  -----------------------------------------------
*
mi estimate, cmdok: siilogit SES_adulto_menor PIP if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_menor PIP if idade_cat==4 [w=wi_pesodel], nograph
*-----
mi estimate, cmdok: cixr SES_adulto_menor PIP if idade_cat==3 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto_menor PIP if idade_cat==4 [w=wi_pesodel2], nograph

*--------------------- Gingival Bleedeing  --------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_menor CPI_cat_adolescentes_Sang if idade_cat==1 [w=wi_pesodel], nograph
*-----
mi estimate, cmdok: cixr SES_criança_menor CPI_cat_adolescentes_Sang if idade_cat==1 [w=wi_pesodel2], nograph

*--------------------- Calculus  ------------------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_menor CPI_cat_adolescentes_Calc if idade_cat==1 [w=wi_pesodel], nograph
*-----
mi estimate, cmdok: cixr SES_criança_menor CPI_cat_adolescentes_Calc if idade_cat==1 [w=wi_pesodel2], nograph


********************************************************************************
* Resultados dos Gráficos
********************************************************************************

mi svyset setor [pweight=wi_pesodel],  vce(linearized) singleunit(certainty)
mi estimate: svy: prop CPI_cat if SES_criança==1

mi xeq 0: svy: prop CPI_cat if SES_criança==1 & idade_cat==2
mi xeq 0: svy: prop CPI_cat if SES_criança==2 & idade_cat==2
mi xeq 0: svy: prop CPI_cat if SES_criança==3 & idade_cat==2
mi xeq 0: svy: prop CPI_cat if SES_criança==4 & idade_cat==2
mi xeq 0: svy: prop CPI_cat if SES_criança==5 & idade_cat==2

mi xeq 0: svy: prop CPI_cat if SES_adulto==1 & idade_cat==3
mi xeq 0: svy: prop CPI_cat if SES_adulto==2 & idade_cat==3
mi xeq 0: svy: prop CPI_cat if SES_adulto==3 & idade_cat==3
mi xeq 0: svy: prop CPI_cat if SES_adulto==4 & idade_cat==3
mi xeq 0: svy: prop CPI_cat if SES_adulto==5 & idade_cat==3

mi xeq 0: svy: prop CPI_cat if SES_adulto==1 & idade_cat==4
mi xeq 0: svy: prop CPI_cat if SES_adulto==2 & idade_cat==4
mi xeq 0: svy: prop CPI_cat if SES_adulto==3 & idade_cat==4
mi xeq 0: svy: prop CPI_cat if SES_adulto==4 & idade_cat==4
mi xeq 0: svy: prop CPI_cat if SES_adulto==5 & idade_cat==4

mi xeq 0: svy: prop PIP if SES_adulto==1 & idade_cat==3
mi xeq 0: svy: prop PIP if SES_adulto==2 & idade_cat==3
mi xeq 0: svy: prop PIP if SES_adulto==3 & idade_cat==3
mi xeq 0: svy: prop PIP if SES_adulto==4 & idade_cat==3
mi xeq 0: svy: prop PIP if SES_adulto==5 & idade_cat==3

mi xeq 0: svy: prop PIP if SES_adulto==1 & idade_cat==4
mi xeq 0: svy: prop PIP if SES_adulto==2 & idade_cat==4
mi xeq 0: svy: prop PIP if SES_adulto==3 & idade_cat==4
mi xeq 0: svy: prop PIP if SES_adulto==4 & idade_cat==4
mi xeq 0: svy: prop PIP if SES_adulto==5 & idade_cat==4

mi xeq 0: svy: prop CPI_cat_adolescentes_Sang if SES_criança==1 & idade_cat==1
mi xeq 0: svy: prop CPI_cat_adolescentes_Sang if SES_criança==2 & idade_cat==1
mi xeq 0: svy: prop CPI_cat_adolescentes_Sang if SES_criança==3 & idade_cat==1
mi xeq 0: svy: prop CPI_cat_adolescentes_Sang if SES_criança==4 & idade_cat==1
mi xeq 0: svy: prop CPI_cat_adolescentes_Sang if SES_criança==5 & idade_cat==1

mi xeq 0: svy: prop CPI_cat_adolescentes_Calc if SES_criança==1 & idade_cat==1
mi xeq 0: svy: prop CPI_cat_adolescentes_Calc if SES_criança==2 & idade_cat==1
mi xeq 0: svy: prop CPI_cat_adolescentes_Calc if SES_criança==3 & idade_cat==1
mi xeq 0: svy: prop CPI_cat_adolescentes_Calc if SES_criança==4 & idade_cat==1
mi xeq 0: svy: prop CPI_cat_adolescentes_Calc if SES_criança==5 & idade_cat==1



*-------------------------- PERDA DENTAL --------------------------------------- ************************************************************************
mi xeq 0: svy: prop edentulismo if SES_criança==1 & idade_cat==2
mi xeq 0: svy: prop edentulismo if SES_criança==2 & idade_cat==2
mi xeq 0: svy: prop edentulismo if SES_criança==3 & idade_cat==2
mi xeq 0: svy: prop edentulismo if SES_criança==4 & idade_cat==2
mi xeq 0: svy: prop edentulismo if SES_criança==5 & idade_cat==2

mi xeq 0: svy: prop edentulismo if SES_adulto==1 & idade_cat==3
mi xeq 0: svy: prop edentulismo if SES_adulto==2 & idade_cat==3
mi xeq 0: svy: prop edentulismo if SES_adulto==3 & idade_cat==3
mi xeq 0: svy: prop edentulismo if SES_adulto==4 & idade_cat==3
mi xeq 0: svy: prop edentulismo if SES_adulto==5 & idade_cat==3

mi xeq 0: svy: prop edentulismo if SES_adulto==1 & idade_cat==4
mi xeq 0: svy: prop edentulismo if SES_adulto==2 & idade_cat==4
mi xeq 0: svy: prop edentulismo if SES_adulto==3 & idade_cat==4
mi xeq 0: svy: prop edentulismo if SES_adulto==4 & idade_cat==4
mi xeq 0: svy: prop edentulismo if SES_adulto==5 & idade_cat==4









******************************************************************************
* Comparando as estimativas 
* Entrar coeficientes e erros-padrão originais
local beta2010 = -1.1
local se2010   = 01.45901 

local beta2023 = -10.0
local se2023   = 2.09697   

* Diferença
local delta = `beta2023' - `beta2010'

* Erro-padrão da diferença (amostras independentes)
local sed = sqrt(`se2010'^2 + `se2023'^2)

* IC95%
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'

* Estatística Wald
local z = `delta'/`sed'

* p-valor bicaudal
local p = 2*(1-normal(abs(`z')))

display "Delta = " %6.2f `delta'
display "SE(delta) = " %6.2f `sed'
display "95% CI = (" %6.2f `low' ", " %6.2f `high' ")"
display "p = " %6.4f `p'



******************************************************************************
******************************************************************************
******************************************************************************
******************************************************************************
******************************************************
* Comparison of inequality estimates: SB Brasil 2023 vs 2010
* Complete cases only
* Delta = Estimate2023 - Estimate2010
* Wald test assuming independent samples
******************************************************
******************************************************
* Comparison of inequality estimates: SB Brasil 2023 vs 2010
* Complete cases only
* Delta = Estimate2023 - Estimate2010
* Wald test assuming independent samples
******************************************************

******************************************************
* PPD ≥4 mm
******************************************************

******************************************************
* SII - 15-19 years
******************************************************
local beta2010 = -8.5
local se2010   = 3.12889
local beta2023 = -2.7
local se2023   = 1.57164

local delta = `beta2023' - `beta2010'
local sed = sqrt(`se2010'^2 + `se2023'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "PPD SII 15-19"
display "Delta = " %6.2f `delta'
display "95% CI = (" %6.2f `low' ", " %6.2f `high' ")"
display "p = " %6.4f `p'
display " "

******************************************************
* SII - 35-44 years
******************************************************
local beta2010 = -20.8
local se2010   = 4.6563
local beta2023 = -5.4
local se2023   = 4.11725  

local delta = `beta2023' - `beta2010'
local sed = sqrt(`se2010'^2 + `se2023'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "PPD SII 35-44"
display "Delta = " %6.2f `delta'
display "95% CI = (" %6.2f `low' ", " %6.2f `high' ")"
display "p = " %6.4f `p'
display " "

******************************************************
* SII - 65-74 years
******************************************************
local beta2010 = -41.7
local se2010   = 13.97983
local beta2023 = -12.0
local se2023   = 10.22208

local delta = `beta2023' - `beta2010'
local sed = sqrt(`se2010'^2 + `se2023'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "PPD SII 65-74"
display "Delta = " %6.2f `delta'
display "95% CI = (" %6.2f `low' ", " %6.2f `high' ")"
display "p = " %6.4f `p'
display " "

******************************************************
* CIX - 15-19 years
******************************************************
local beta2010 = -14.3
local se2010   = 5.73234
local beta2023 = -11.1
local se2023   = 5.97277

local delta = `beta2023' - `beta2010'
local sed = sqrt(`se2010'^2 + `se2023'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "PPD CIX 15-19"
display "Delta = " %6.2f `delta'
display "95% CI = (" %6.2f `low' ", " %6.2f `high' ")"
display "p = " %6.4f `p'
display " "

******************************************************
* CIX - 35-44 years
******************************************************
local beta2010 = -11.1
local se2010   = 2.89693
local beta2023 = -5.1
local se2023   = 4.6366

local delta = `beta2023' - `beta2010'
local sed = sqrt(`se2010'^2 + `se2023'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "PPD CIX 35-44"
display "Delta = " %6.2f `delta'
display "95% CI = (" %6.2f `low' ", " %6.2f `high' ")"
display "p = " %6.4f `p'
display " "

******************************************************
* CIX - 65-74 years
******************************************************
local beta2010 = -18.8
local se2010   = 7.02201
local beta2023 = -8.0
local se2023   = 7.8459

local delta = `beta2023' - `beta2010'
local sed = sqrt(`se2010'^2 + `se2023'^2)
local low = `delta' - invnormal(0.975)*`sed'
local high = `delta' + invnormal(0.975)*`sed'
local z = `delta'/`sed'
local p = 2*(1-normal(abs(`z')))

display "PPD CIX 65-74"
display "Delta = " %6.2f `delta'
display "95% CI = (" %6.2f `low' ", " %6.2f `high' ")"
display "p = " %6.4f `p'
display " "

******************************************************
* Clinical Attachment Loss ≥4 mm
******************************************************

* SII 35-44
local beta2010=-16.6
local se2010=4.57517
local beta2023=-11.2
local se2023=4.58498

local delta=`beta2023'-`beta2010'
local sed=sqrt(`se2010'^2+`se2023'^2)
local low=`delta'-invnormal(.975)*`sed'
local high=`delta'+invnormal(.975)*`sed'
local p=2*(1-normal(abs(`delta'/`sed')))
display "CAL SII 35-44"
display "Delta=" %6.2f `delta' " (" %6.2f `low' ", " %6.2f `high' ") p=" %6.4f `p'
display " "



* SII 65-74
local beta2010=-11.1
local se2010=17.31829
local beta2023=-15.7
local se2023=11.81999

local delta=`beta2023'-`beta2010'
local sed=sqrt(`se2010'^2+`se2023'^2)
local low=`delta'-invnormal(.975)*`sed'
local high=`delta'+invnormal(.975)*`sed'
local p=2*(1-normal(abs(`delta'/`sed')))
display "CAL SII 65-74"
display "Delta=" %6.2f `delta' " (" %6.2f `low' ", " %6.2f `high' ") p=" %6.4f `p'
display " "

* CIX 35-44
local beta2010=-9.4
local se2010=2.90818
local beta2023=-10.3
local se2023=4.4559

local delta=`beta2023'-`beta2010'
local sed=sqrt(`se2010'^2+`se2023'^2)
local low=`delta'-invnormal(.975)*`sed'
local high=`delta'+invnormal(.975)*`sed'
local p=2*(1-normal(abs(`delta'/`sed')))
display "CAL CIX 35-44"
display "Delta=" %6.2f `delta' " (" %6.2f `low' ", " %6.2f `high' ") p=" %6.4f `p'
display " "

* CIX 65-74
local beta2010=-3.9
local se2010=6.81615
local beta2023=-4.2
local se2023=5.14173

local delta=`beta2023'-`beta2010'
local sed=sqrt(`se2010'^2+`se2023'^2)
local low=`delta'-invnormal(.975)*`sed'
local high=`delta'+invnormal(.975)*`sed'
local p=2*(1-normal(abs(`delta'/`sed')))
display "CAL CIX 65-74"
display "Delta=" %6.2f `delta' " (" %6.2f `low' ", " %6.2f `high' ") p=" %6.4f `p'
display " "

******************************************************
* Gingival bleeding
******************************************************

* SII
local beta2010=-3.2
local se2010=2.80967
local beta2023=2.2
local se2023=3.01242
local delta=`beta2023'-`beta2010'
local sed=sqrt(`se2010'^2+`se2023'^2)
local low=`delta'-invnormal(.975)*`sed'
local high=`delta'+invnormal(.975)*`sed'
local p=2*(1-normal(abs(`delta'/`sed')))
display "Bleeding SII"
display "Delta=" %6.2f `delta' " (" %6.2f `low' ", " %6.2f `high' ") p=" %6.4f `p'
display " "

* CIX
local beta2010=-5.1
local se2010=4.11746
local beta2023=3.2
local se2023=4.12423

local delta=`beta2023'-`beta2010'
local sed=sqrt(`se2010'^2+`se2023'^2)
local low=`delta'-invnormal(.975)*`sed'
local high=`delta'+invnormal(.975)*`sed'
local p=2*(1-normal(abs(`delta'/`sed')))
display "Bleeding CIX"
display "Delta=" %6.2f `delta' " (" %6.2f `low' ", " %6.2f `high' ") p=" %6.4f `p'
display " "

******************************************************
* Calculus
******************************************************

* SII
local beta2010=-20.8
local se2010=4.19495
local beta2023=-7.2
local se2023=4.21082

local delta=`beta2023'-`beta2010'
local sed=sqrt(`se2010'^2+`se2023'^2)
local low=`delta'-invnormal(.975)*`sed'
local high=`delta'+invnormal(.975)*`sed'
local p=2*(1-normal(abs(`delta'/`sed')))
display "Calculus SII"
display "Delta=" %6.2f `delta' " (" %6.2f `low' ", " %6.2f `high' ") p=" %6.4f `p'
display " "

* CIX
local beta2010=-13.9
local se2010=3.4732
local beta2023=-5.4
local se2023=2.87962

local delta=`beta2023'-`beta2010'
local sed=sqrt(`se2010'^2+`se2023'^2)
local low=`delta'-invnormal(.975)*`sed'
local high=`delta'+invnormal(.975)*`sed'
local p=2*(1-normal(abs(`delta'/`sed')))
display "Calculus CIX"
display "Delta=" %6.2f `delta' " (" %6.2f `low' ", " %6.2f `high' ") p=" %6.4f `p'
display " "

********************************************************************************
* Análise de sesibilidade sigerida pelo gustavo
********************************************************************************
* Aqui vou considerar indivíduos com ao menos dois sextantes com bolsa rasa/profunda


* Doença Periodontal CPI ao menos 2 sextantes - Análise de sensibilidade
mi xeq: generate CPI_cat_2s = nsextantes_bolsarasa
mi xeq:recode CPI_cat_2s 1=0 2/6=1
mi xeq:recode CPI_cat_2s 0=1 if nsextantes_bolsaprofunda==2
mi xeq: recode CPI_cat_2s 0=1 if nsextantes_bolsaprofunda==1 & nsextantes_bolsarasa==1


mi estimate, cmdok: siilogit SES_criança CPI_cat_2s if idade_cat==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat_2s if idade_cat==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat_2s if idade_cat==4 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_criança CPI_cat_2s if idade_cat==2 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat_2s if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat_2s if idade_cat==4 [w=wi_pesodel], nograph
*-----
* * Sensibilidade
mi estimate, cmdok: cixr SES_criança CPI_cat_2s if idade_cat==2 [w=peso2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat_2s if idade_cat==3 [w=peso2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat_2s if idade_cat==4 [w=peso2], nograph
* 
mi estimate, cmdok: cixr SES_criança CPI_cat_2s if idade_cat==2 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat_2s if idade_cat==3 [w=wi_pesodel2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat_2s if idade_cat==4 [w=wi_pesodel2], nograph



******************************************************
* End
******************************************************


********************************************************************************
* Probabilistic Bias Analysis - misclassificação do desfecho periodontal (CPI)
* devido a protocolo de registro parcial (sextantes) vs. exame boca-toda
********************************************************************************


mi estimate, cmdok: siilogit SES_criança_menor CPI_cat if idade_cat==2 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_menor CPI_cat if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_menor CPI_cat if idade_cat==4 [w=wi_pesodel], nograph



******************************************************
* Probabilistic Bias Analysis
* Nondifferential outcome misclassification (CPI)
******************************************************
* Manter só um banco imputado
mi extract 1, clear


mi estimate, cmdok: siilogit SES_criança CPI_cat if idade_cat==2 [w=wi_pesodel], nograph  // 
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==3 [w=wi_pesodel], nograph   // 
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==4 [w=wi_pesodel], nograph   // 

mi estimate, cmdok: cixr SES_criança CPI_cat if idade_cat==2 [w=peso2], nograph  // 
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==3 [w=peso2], nograph  //
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==4 [w=peso2], nograph  //


*-------------------------------------------------------------------------------


******************************************************
* Triangular distribution using point estimate and limits
******************************************************

capture program drop rtri
program define rtri, rclass

    args mode width

    local lower = max(0, `mode' - `width')
    local upper = min(1, `mode' + `width')

    tempname u x

    scalar `u' = runiform()

    if (`u' < (`mode'-`lower')/(`upper'-`lower')) {
        scalar `x' = `lower' + ///
            sqrt(`u'*(`upper'-`lower')*(`mode'-`lower'))
    }
    else {
        scalar `x' = `upper' - ///
            sqrt((1-`u')*(`upper'-`lower')*(`upper'-`mode'))
    }

    return scalar x = `x'

end


******************************************************
* Probabilistic Bias Analysis - SII - M1
******************************************************
*-------------------------------------------------------------------------------
* Original no M1:
siilogit SES_criança CPI_cat if idade_cat==2 [w=wi_pesodel], nograph

capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true sii using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=wi_pesodel] if idade_cat==2
scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

forvalues i = 1/1000 {

    preserve

    * Sensibilidade: 81,7% ±5 pontos percentuais
    quietly rtri 0.817 0.05
    scalar Se = r(x)

    * Especificidade: 89,1% ±5 pontos percentuais
    quietly rtri 0.891 0.05
    scalar Sp = r(x)

    * Sorteia prevalência observada considerando a incerteza amostral
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)

    * Garante valores possíveis
    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    * Corrige prevalência (Rogan-Gladen)
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)

    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * Probabilidades de ser verdadeiramente positivo
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    * Imputa o verdadeiro status do desfecho
    generate CPI_true_sim = .

    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    * Reestima o SII
    quietly siilogit SES_criança CPI_true_sim if idade_cat==2 [w=wi_pesodel], nograph

    post `resultados' ///
        (`i') ///
        (Se) ///
        (Sp) ///
        (p_cpi_obs) ///
        (p_true) ///
        (r(sii))

    restore
}

postclose `resultados'


* Resumo dos resultados
preserve
use pba, clear

summarize sii, detail
centile sii, centile(2.5 50 97.5)

histogram sii, normal ///
    xtitle("Corrected SII") ///
    ytitle("Frequency")

restore



*-------------------------------------------------------------------------------
* Original: 
siilogit SES_adulto CPI_cat if idade_cat==3 [w=wi_pesodel], nograph 

capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true sii using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=wi_pesodel] if idade_cat==3
scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

forvalues i = 1/1000 {

    preserve

    * Sorteia sensibilidade e especificidade
    scalar Se = runiform(0.717,0.917)
    scalar Sp = runiform(0.791,0.991)

    * Sorteia prevalência observada considerando a incerteza amostral
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)

    * Garante valores possíveis
    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    * Corrige prevalência (Rogan-Gladen)
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)

    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * Probabilidades de ser verdadeiramente positivo
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    * Imputa o verdadeiro status do desfecho
    generate CPI_true_sim = .

    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    * Reestima o SII
    quietly siilogit SES_adulto CPI_true_sim if idade_cat==3 [w=wi_pesodel], nograph

    post `resultados' ///
        (`i') ///
        (Se) ///
        (Sp) ///
        (p_cpi_obs) ///
        (p_true) ///
        (r(sii))

    restore
}

postclose `resultados'


* Resumo dos resultados
preserve
use pba, clear

summarize sii, detail
centile sii, centile(2.5 50 97.5)

histogram sii, normal ///
    xtitle("Corrected SII") ///
    ytitle("Frequency")

restore

*-------------------------------------------------------------------------------
* Original: 
siilogit SES_adulto CPI_cat if idade_cat==4 [w=wi_pesodel], nograph  

capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true sii using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=wi_pesodel] if idade_cat==4
scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

forvalues i = 1/1000 {

    preserve

    * Sorteia sensibilidade e especificidade
    scalar Se = runiform(0.717,0.917)
    scalar Sp = runiform(0.791,0.991)

    * Sorteia prevalência observada considerando a incerteza amostral
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)

    * Garante valores possíveis
    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    * Corrige prevalência (Rogan-Gladen)
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)

    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * Probabilidades de ser verdadeiramente positivo
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    * Imputa o verdadeiro status do desfecho
    generate CPI_true_sim = .

    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    * Reestima o SII
    quietly siilogit SES_adulto CPI_true_sim if idade_cat==4 [w=wi_pesodel], nograph

    post `resultados' ///
        (`i') ///
        (Se) ///
        (Sp) ///
        (p_cpi_obs) ///
        (p_true) ///
        (r(sii))

    restore
}

postclose `resultados'


* Resumo dos resultados
preserve
use pba, clear

summarize sii, detail
centile sii, centile(2.5 50 97.5)

histogram sii, normal ///
    xtitle("Corrected SII") ///
    ytitle("Frequency")

restore


*-------------------------------------------------------------------------------
* Nesse tive que ajustar pois estava só calculando uma probabilidade próxima de 0

* Resultado original
cixr SES_criança CPI_cat if idade_cat==2 [w=peso2], nograph
return list


capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true cix using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=peso2] if idade_cat==2
scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

forvalues i = 1/1000 {

    preserve

    * Sorteia sensibilidade e especificidade
    scalar Se = runiform(0.717,0.917)
    scalar Sp = runiform(0.791,0.991)

    * Sorteia a prevalência observada
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)

    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    * Corrige a prevalência (Rogan-Gladen)
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)

    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * Probabilidades de ser verdadeiramente positivo
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    * Reclassificação probabilística
    generate CPI_true_sim = .

    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    * Verifica se existem casos positivos e negativos
    quietly count if idade_cat==2 & CPI_true_sim==1
    local npos = r(N)

    quietly count if idade_cat==2 & CPI_true_sim==0
    local nneg = r(N)

    if (`npos' > 0 & `nneg' > 0) {

        capture noisily cixr SES_criança CPI_true_sim ///
            if idade_cat==2 [w=peso2], nograph

        if (_rc==0) {

            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(cix))
        }
    }

    restore
}

postclose `resultados'


* Resumo dos resultados
preserve
use pba, clear

summarize cix, detail
centile cix, centile(2.5 50 97.5)

histogram cix, normal ///
    xtitle("Corrected CIX") ///
    ytitle("Frequency")

restore



*************************************************************************************************************
*-------------------------------------------------------------------------------
* Resultado original
cixr SES_adulto CPI_cat if idade_cat==3 [w=peso2], nograph 
return list

* Nesse tive que ajustar pois estava só calculando uma probabilidade próxima de 0

* Resultado original
cixr SES_adulto CPI_cat if idade_cat==3 [w=peso2], nograph
return list


capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true cix using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=peso2] if idade_cat==3
scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

forvalues i = 1/1000 {

    preserve

    * Sorteia sensibilidade e especificidade
    scalar Se = runiform(0.717,0.917)
    scalar Sp = runiform(0.791,0.991)

    * Sorteia a prevalência observada
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)

    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    * Corrige a prevalência (Rogan-Gladen)
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)

    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * Probabilidades de ser verdadeiramente positivo
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    * Reclassificação probabilística
    generate CPI_true_sim = .

    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    * Verifica se existem casos positivos e negativos
    quietly count if idade_cat==3 & CPI_true_sim==1
    local npos = r(N)

    quietly count if idade_cat==3 & CPI_true_sim==0
    local nneg = r(N)

    if (`npos' > 0 & `nneg' > 0) {

        capture noisily cixr SES_adulto CPI_true_sim if idade_cat==3 [w=peso2], nograph

        if (_rc==0) {

            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(cix))
        }
    }

    restore
}

postclose `resultados'


* Resumo dos resultados
preserve
use pba, clear

summarize cix, detail
centile cix, centile(2.5 50 97.5)

histogram cix, normal ///
    xtitle("Corrected CIX") ///
    ytitle("Frequency")

restore



*-------------------------------------------------------------------------------
* Resultado original
cixr SES_adulto CPI_cat if idade_cat==4 [w=peso2], nograph 
return list

* Nesse tive que ajustar pois estava só calculando uma probabilidade próxima de 0

* Resultado original
cixr SES_adulto CPI_cat if idade_cat==4 [w=peso2], nograph
return list


capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true cix using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=peso2] if idade_cat==4
scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

forvalues i = 1/1000 {

    preserve

    * Sorteia sensibilidade e especificidade
    scalar Se = runiform(0.717,0.917)
    scalar Sp = runiform(0.791,0.991)

    * Sorteia a prevalência observada
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)

    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    * Corrige a prevalência (Rogan-Gladen)
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)

    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * Probabilidades de ser verdadeiramente positivo
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    * Reclassificação probabilística
    generate CPI_true_sim = .

    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    * Verifica se existem casos positivos e negativos
    quietly count if idade_cat==4 & CPI_true_sim==1
    local npos = r(N)

    quietly count if idade_cat==4 & CPI_true_sim==0
    local nneg = r(N)

    if (`npos' > 0 & `nneg' > 0) {

        capture noisily cixr SES_adulto CPI_true_sim if idade_cat==4 [w=peso2], nograph

        if (_rc==0) {

            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(cix))
        }
    }

    restore
}

postclose `resultados'


* Resumo dos resultados
preserve
use pba, clear

summarize cix, detail
centile cix, centile(2.5 50 97.5)

histogram cix, normal ///
    xtitle("Corrected CIX") ///
    ytitle("Frequency")

restore







**************************** Fiz Até Aqui ************************************** 
















********************************************************************************
* Probabilistic Bias Analysis
* Nondifferential outcome misclassification (CPI)
********************************************************************************


tempname resultados
postfile `resultados' sii using pba, replace

set seed 21

forvalues i=1/10 {

    preserve

    *************************************************
    * AJUSTE AQUI
    *************************************************

    * Sensibilidade
    scalar Se = runiform(0.80,0.90)

    * Especificidade
    scalar Sp = runiform(0.90,0.98)

    *************************************************

    gen CPI_sim = CPI_cat

    * Falsos negativos
    replace CPI_sim = 0 if CPI_cat==1 & runiform()>Se

    * Falsos positivos
    replace CPI_sim = 1 if CPI_cat==0 & runiform()>Sp

    quietly siilogit SES_adulto CPI_sim  if idade_cat==3 [w=wi_pesodel], nograph

    post `resultados' (r(sii))

    restore
}

postclose `resultados'

use pba, clear

summ sii, detail

centile sii, centile(2.5 50 97.5)

histogram sii, normal

*******************************************************************************
* Mais completo

*******************************************************************************
* Manter só um banco imputado
mi extract 1, clear


capture postclose resultados
capture erase pba.dta
tempname resultados
postfile `resultados' sim_id se sp p_true sii using pba, replace
set seed 21

* prevalência observada, ponto de partida
quietly proportion CPI_cat [pweight=wi_pesodel] if idade_cat==3
scalar p_cpi_obs = e(b)[1,2]

forvalues i = 1/1000 {

    preserve

    * Se/Sp sorteados (Britto 2021)
    scalar Se = runiform(0.717,0.917)
    scalar Sp = runiform(0.791,0.991)

    * prevalência verdadeira corrigida (Rogan-Gladen), usada como "prior"
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)
    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * P(verdadeiro=1 | observado), via Bayes
    scalar p1_pos = (Se*p_true) / (Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true) / ((1-Se)*p_true + Sp*(1-p_true))

    * imputar o status "verdadeiro" pessoa a pessoa
    generate CPI_true_sim = .
    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    quietly siilogit SES_adulto CPI_true_sim if idade_cat==3 [w=wi_pesodel], nograph

    post `resultados' (`i') (Se) (Sp) (p_true) (r(sii))

    restore
}
postclose `resultados'

preserve
use pba, clear
summarize sii, detail
centile sii, centile(2.5 50 97.5)
histogram sii, normal
restore

















********************************************************************************
* Esse deu certo

capture postclose resultados
capture erase pba.dta
tempname resultados
postfile `resultados' sim_id se sp p_true sii using pba, replace
set seed 21

* prevalência observada, ponto de partida
quietly proportion CPI_cat [pweight=wi_pesodel] if idade_cat==3
scalar p_cpi_obs = e(b)[1,2]

forvalues i = 1/200 {

    preserve

    * Se/Sp sorteados (CPITN parcial, Bassani et al. 2006, Cad Saude Publica)
    scalar Se = runiform(0.717,0.917)
    scalar Sp = runiform(0.791,0.991)

    * prevalência verdadeira corrigida (Rogan-Gladen), usada como "prior"
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)
    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * P(verdadeiro=1 | observado), via Bayes
    scalar p1_pos = (Se*p_true) / (Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true) / ((1-Se)*p_true + Sp*(1-p_true))

    * imputar o status "verdadeiro" pessoa a pessoa
    generate CPI_true_sim = .
    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    quietly siilogit SES_adulto CPI_true_sim if idade_cat==3 [w=wi_pesodel], nograph

    post `resultados' (`i') (Se) (Sp) (p_true) (r(sii))

    restore
}
postclose `resultados'

preserve
use pba, clear
summarize sii, detail
centile sii, centile(2.5 50 97.5)
histogram sii, normal
restore


****************** NOVOOOOOOOO *****************************************************
******************************************************
* Probabilistic Bias Analysis
* Nondifferential outcome misclassification (CPI)
******************************************************

capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true sii using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=wi_pesodel] if idade_cat==3
scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

forvalues i = 1/1000 {

    preserve

    * Sorteia sensibilidade e especificidade
    scalar Se = runiform(0.717,0.917)
    scalar Sp = runiform(0.791,0.991)

    * Sorteia prevalência observada considerando a incerteza amostral
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)

    * Garante valores possíveis
    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    * Corrige prevalência (Rogan-Gladen)
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)

    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    * Probabilidades de ser verdadeiramente positivo
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    * Imputa o verdadeiro status do desfecho
    generate CPI_true_sim = .

    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    * Reestima o SII
    quietly siilogit SES_adulto CPI_true_sim ///
        if idade_cat==3 [w=wi_pesodel], nograph

    post `resultados' ///
        (`i') ///
        (Se) ///
        (Sp) ///
        (p_cpi_obs) ///
        (p_true) ///
        (r(sii))

    restore
}

postclose `resultados'

******************************************************
* Resumo dos resultados
******************************************************

preserve
use pba, clear

summarize sii, detail
centile sii, centile(2.5 50 97.5)

histogram sii, normal ///
    xtitle("Corrected SII") ///
    ytitle("Frequency")

restore




























* 1) Prevalência observada (ponderada) do grupo de interesse
quietly proportion CPI_cat [pweight=peso] if idade_cat==3
matrix list e(b)                    // confira qual coluna é a categoria "doente"
scalar p_obs = e(b)[1,2]            // ajuste o índice da coluna conforme o resultado acima

* 2) Distribuições triangulares para Se e Sp (AJUSTAR conforme a validação escolhida)
scalar se_min  = 0.50
scalar se_mode = 0.55
scalar se_max  = 0.65

scalar sp_min  = 0.80
scalar sp_mode = 0.85
scalar sp_max  = 0.92

* 3) Simulação de Monte Carlo
set seed 21
local reps = 10000

tempname sim
postfile `sim' rep se sp p_corr using pba_results, replace

forvalues r = 1/`reps' {

    * sensibilidade (triangular via transformação inversa)
    local u = runiform()
    if `u' < (se_mode-se_min)/(se_max-se_min) {
        local se = se_min + sqrt(`u'*(se_max-se_min)*(se_mode-se_min))
    }
    else {
        local se = se_max - sqrt((1-`u')*(se_max-se_min)*(se_max-se_mode))
    }

    * especificidade (triangular via transformação inversa)
    local u2 = runiform()
    if `u2' < (sp_mode-sp_min)/(sp_max-sp_min) {
        local sp = sp_min + sqrt(`u2'*(sp_max-sp_min)*(sp_mode-sp_min))
    }
    else {
        local sp = sp_max - sqrt((1-`u2')*(sp_max-sp_min)*(sp_max-sp_mode))
    }

    * correção de Rogan-Gladen
    local p_corr = (p_obs + `sp' - 1) / (`se' + `sp' - 1)
    if `p_corr' < 0 local p_corr = 0
    if `p_corr' > 1 local p_corr = 1

    post `sim' (`r') (`se') (`sp') (`p_corr')
}
postclose `sim'



* Resumindo o resultado
use pba_results, clear
centile p_corr, centile(2.5 50 97.5)	













********************************************************************************
* Ridit (calculado dentro de cada m, usando o peso daquele m)
********************************************************************************
* Converter em flong: que armazena cada pessoa replicada de verdade em cada m, sem nenhuma compressão
mi convert flong

* Apagar ridit: 
capture mi unregister ridit
capture drop ridit

* Começar
capture drop ridit
generate ridit = .
mi register passive ridit
mi xeq 1/40: quietly proportion outcome3 [pweight=peso] if idade_cat==3 ; matrix p = e(b) ; replace ridit = p[1,1]/2 if outcome3==0 & idade_cat==3 ; replace ridit = p[1,1] + p[1,2]/2 if outcome3==1 & idade_cat==3 ; replace ridit = p[1,1] + p[1,2] + p[1,3]/2 if outcome3==2 & idade_cat==3

mi xeq 1: tabstat ridit if idade_cat==3, by(outcome3) stat(mean min max n)
mi xeq 2: tabstat ridit if idade_cat==3, by(outcome3) stat(mean min max n)

* Contar para conferir se deu certo
mi xeq 1: count if idade_cat==3 & missing(ridit)
mi xeq 2: count if idade_cat==3 & missing(ridit)





********************************************************************************
* PQBA – MISCLASSIFICATION OF THE OUTCOME
* Outcome: CPI_cat
* Age: 15–19 years
* 10,000 simulations
*
* Fixed parameters from validation study:
* Sensitivity = 0.817
* Specificity = 0.891
********************************************************************************

preserve

* Extrair uma imputação completa
mi extract 1, clear

* Parâmetros
local Se   = 0.817
local Sp   = 0.891
local nsim = 10000

set seed 20260712


********************************************************************************
* 1. CALCULAR PREVALÊNCIA OBSERVADA E CORRIGIDA EM CADA QUINTIL
********************************************************************************

forvalues q = 1/5 {

    quietly summarize CPI_cat [aw=wi_pesodel] ///
        if idade_cat==2 & SES_criança==`q'

    scalar pobs`q' = r(mean)

    * Rogan-Gladen
    scalar ptrue`q' = ///
        (pobs`q' + `Sp' - 1) / (`Se' + `Sp' - 1)

    * Restringir a 0–1
    scalar ptrue`q' = max(0, min(1, ptrue`q'))

    * P(D=1 | CPI=1)
    scalar ppv`q' = ///
        (`Se' * ptrue`q') / pobs`q'

    * P(D=1 | CPI=0)
    scalar pfalse_neg`q' = ///
        ((1-`Se') * ptrue`q') / (1-pobs`q')

    display "Q`q': observed = " %6.4f pobs`q' ///
        " true = " %6.4f ptrue`q' ///
        " P(D+|CPI+) = " %6.4f ppv`q' ///
        " P(D+|CPI-) = " %6.4f pfalse_neg`q'
}


********************************************************************************
* 2. ARQUIVO PARA GUARDAR RESULTADOS
********************************************************************************

tempfile resultados

postfile PQBA ///
    simulation ///
    SII ///
    CIX ///
    using `resultados', replace


********************************************************************************
* 3. 10.000 SIMULAÇÕES
********************************************************************************

forvalues i = 1/`nsim' {

    quietly {

        generate byte CPI_corrected = .

        * Reclassificação dentro de cada quintil
        forvalues q = 1/5 {

            * CPI positivo observado
            replace CPI_corrected = ///
                (runiform() < scalar(ppv`q')) ///
                if idade_cat==2 & ///
                   SES_criança==`q' & ///
                   CPI_cat==1

            * CPI negativo observado
            replace CPI_corrected = ///
                (runiform() < scalar(pfalse_neg`q')) ///
                if idade_cat==2 & ///
                   SES_criança==`q' & ///
                   CPI_cat==0
        }


        **********************************************************************
        * SII – MESMO COMANDO DA ANÁLISE PRINCIPAL
        **********************************************************************

        capture siilogit ///
            SES_criança CPI_corrected ///
            if idade_cat==2 ///
            [w=wi_pesodel], nograph

        if _rc==0 {
            scalar sii_sim = _b[SES_criança]
        }
        else {
            scalar sii_sim = .
        }


        **********************************************************************
        * CIX – MESMO COMANDO DA ANÁLISE PRINCIPAL
        **********************************************************************

        capture cixr ///
            SES_criança CPI_corrected ///
            if idade_cat==2 ///
            [w=wi_pesodel2], nograph

        if _rc==0 {
            scalar cix_sim = _b[SES_criança]
        }
        else {
            scalar cix_sim = .
        }


        **********************************************************************
        * SALVAR
        **********************************************************************

        post PQBA ///
            (`i') ///
            (sii_sim) ///
            (cix_sim)

        drop CPI_corrected
    }

    if mod(`i',1000)==0 {
        display "Simulação `i' de `nsim'"
    }
}


********************************************************************************
* 4. ABRIR RESULTADOS
********************************************************************************

postclose PQBA

use `resultados', clear


********************************************************************************
* 5. RESUMO DA PQBA
********************************************************************************

summarize SII CIX, detail

centile SII, centile(2.5 50 97.5)

centile CIX, centile(2.5 50 97.5)


********************************************************************************
* 6. PROBABILIDADE DE DESIGUALDADE PRÓ-POBRE
********************************************************************************

count if SII < 0 & SII < .
display "Proporção das simulações com SII < 0 = " ///
    %6.3f r(N)/_N

count if CIX < 0 & CIX < .
display "Proporção das simulações com CIX < 0 = " ///
    %6.3f r(N)/_N


********************************************************************************
* 7. SALVAR
********************************************************************************

save "PQBA_2023_PPD_15_19.dta", replace

restore


* Fiz Até aqui nesse banco

