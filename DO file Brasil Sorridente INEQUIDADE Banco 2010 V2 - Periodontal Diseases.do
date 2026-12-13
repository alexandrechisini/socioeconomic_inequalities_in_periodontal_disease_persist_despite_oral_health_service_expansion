********************************************************************************
* Do File - Análise Brasil Sorridente 2010 - Organização das Variáveis Inequidade Doença Periodontal

* Do file realizado em 04-07-2026
********************************************************************************


********************************************************************************
* Vamos trabalhar com todas as faixas etárias
drop if idade < 6

* Região			regiao
* Sexo é 			sexo
* Renda é 			quest_04
* Escolaridade		quest_05
* Raça				grp_etni
* CPOD				cpod

********************************************************************************
* Covariáveis

* Região
la val regiao regiao
la define regiao 1"Norte" 2"Nordeste" 3"Sudeste" 4"Sul" 5"Centro-Oeste"

* Sexo
la val sexo sexo
la define sexo 1"Masculino" 2"Feminino"

* Idade
generate idade_cat = idade
recode idade_cat 5=0 12=1 15/19=2 35/44=3 65/74=4
la val idade_cat idade_cat
la define idade_cat 0"5 years" 1"12 years" 2"15 to 19 years" 3"35 to 44 years" 4"65 to 74 years" 


********************************************************************************
* Estratificadores

* Renda - Nesse vai ficar categórica na mesma categoria coletada
generate renda = quest_04
recode renda 1/2=0 3=1 4=2 5=3 6/7=3
la val renda renda
la define renda 0"0 - 500" 1"5001 - 1.500" 2"1.501 a 2.500" 3"2.501 a max"

* Escolaridade vai ficar como coletado em anos de estudo
generate escolaridade = quest_05
generate escolaridade_cat = quest_05
recode escolaridade_cat 0/8=0 9/11=1 12/max=2
la val escolaridade_cat escolaridade_cat
la define escolaridade_cat 0"0 a 8 Anos" 1"9 a 11 Anos" 2"12 ou mais"

* Raça
generate raça = grp_etni
la val raça raça
la define raça 1"Branco" 2"Preta" 3"Amarela" 4"Parda" 5"Indigena"

* Número de bens (QUEST_03)
generate bens = quest_03
xtile bens_5 = bens, nq(5)

* Crowding
*Número de Dormitórios
generate dormitorio_dom = quest_02
* Número de pessoas_dom
generate pessoas_dom = quest_01
* Crowding - Densidade domiciliar
generate crowding =  pessoas_dom / dormitorio_dom 
xtile crowding_5 = crowding, nq(5)

* Cárie
* xtile cpod_ter = cpod, n(3)
* la val cpod_ter cpod_ter
* la define cpod_ter 1"1st tertile low" 2"2nd tertile" 3"3rd tertile High"


*egen carie=rsum (p_cariado p_rescar )
*recode carie 1/max=1
*la val carie cariado
*la define carie 0"Não" 1"Sim

* DOR DENTAL
*generate dor = quest_07
*recode dor 8=. 9=.
*la val dor dor
*la define dor 0"Não" 1"Sim"

* Cárie Radicular
*generate carie_radicular = r_cariada
*recode carie_radicular 1/32=1
*generate carie_radicular_restaurado = r_rescar
*recode carie_radicular_restaurado 1/32=1
*recode carie_radicular 0=1 if carie_radicular_restaurado==1
*la val carie_radicular carie_radicular
*la define carie_radicular 0"Sem Cárie" 1"Com Cárie"

********************************************************************************
* DESFECHO Doença Periodontal
********************************************************************************
* Doença Periodontal CPI
generate CPI_cat = maxcpi
recode CPI_cat 0/2=0 3/4=1
la val CPI_cat CPI_cat
la define CPI_cat 0"Saudável" 1"Periodontite CPI(3/4)"
ta CPI_cat

generate CPI_cat_adolescentes = maxcpi
recode CPI_cat_adolescentes 9=.
recode CPI_cat_adolescentes 0/9=. if idade_cat!=1

generate CPI_cat_adolescentes_Sang = CPI_cat_adolescentes
recode CPI_cat_adolescentes_Sang 2=0
la val CPI_cat_adolescentes_Sang CPI_cat_adolescentes_Sang
la define CPI_cat_adolescentes_Sang 0"Saudável" 1"Sangramento"
ta CPI_cat_adolescentes_Sang

generate CPI_cat_adolescentes_Calc = CPI_cat_adolescentes
recode CPI_cat_adolescentes_Calc 1=0 2=1
la val CPI_cat_adolescentes_Calc CPI_cat_adolescentes_Calc
la define CPI_cat_adolescentes_Calc 0"Saudável" 1"Cálculo"
ta CPI_cat_adolescentes_Calc


* Doença Periodontal PIP
generate PIP = maxpip 
recode PIP 1/4=1 9=.
la val PIP PIP
la define PIP 0"Sem perda de inserção" 1"Peerda de inserção >=4"
ta PIP



*******************************************************************************
* Frequência de missing
misstable summarize regiao sexo idade_cat raça escolaridade renda CPI_cat PIP  CPI_cat_adolescentes_Sang CPI_cat_adolescentes_Calc bens crowding  

local N = _N
misstable summarize regiao sexo idade_cat raça escolaridade renda CPI_cat PIP  CPI_cat_adolescentes_Sang CPI_cat_adolescentes_Calc bens crowding, generate(miss_)
foreach var of varlist miss_* {
    quietly summarize `var'
    display "`var': " r(mean)*100 "% missing"
}

* Aqui as de perio dependem da idade
ta PIP if idade_cat>2


* Calcular a porcentagem de missing
ta renda, missing

*Calcular os Standardized Mean Differences (SMDs) Diferenças padronizadas das médias para Attition Level Evaluation

* Geral a variável missing (presença / ausência)
generate renda_missing = renda
recode renda_missing 0=1 2/max=1
recode renda_missing .=0 if renda_missing==.
la val renda_missing renda_missing
la define renda_missing 0"missing" 1"Não Missing"

generate CPI_cat_missing = maxcpi
recode CPI_cat_missing 0/max=1
recode CPI_cat_missing .=0 if CPI_cat_missing==.
la val CPI_cat_missing CPI_cat_missing
la define CPI_cat_missing 0"missing" 1"Não Missing"
ta CPI_cat_missing

generate PIP_missing = PIP
recode PIP_missing 0/max=1
recode PIP_missing .=0 if PIP_missing==. & idade_cat>2
la val PIP_missing PIP_missing
la define PIP_missing 0"missing" 1"Não Missing"
ta PIP_missing


* Vou criar uma variável binária sim/nao considerando apenas quem tem ao menos um dentes
generate edentulismo = p_perd
recode edentulismo 1/31=0 32=1
la val edentulismo edentulismo
la define edentulismo 0"Não" 1"Sim"


* 1. Instalar o pacote stddiff
* ssc install stddiff

// 2. Calcular SMDs para todas as variáveis contínuas
* stddiff varlist, by(grupo)     // varlist são suas variáveis de interesse. grupo é a variável que indica se o participante foi seguido ou perdido (0 = seguido, 1 = perdido)

// 2. Calcular SMDs para todas as variáveis CATEGÓRICAS. Tem que adicionar o "i."
* stddiff i.varlist, by(grupo)   

stddiff i.regiao i.sexo i.idade_cat i.raça i.escolaridade_cat  i.CPI_cat i.PIP bens crowding , by(renda_missing)

stddiff i.regiao i.sexo i.idade_cat i.raça i.escolaridade_cat i.renda i.PIP bens crowding , by(CPI_cat_missing)

stddiff i.regiao i.sexo i.idade_cat i.raça i.escolaridade_cat i.renda i.CPI_cat bens crowding , by(PIP_missing)

*stddiff i.regiao i.sexo i.idade_cat i.raça bens crowding  if edentulismo==0, by(dor_missing)
*stddiff i.escolaridade_cat  if idade_cat>3, by(dor_missing)
*stddiff i.idade_cat if edentulismo==0, by(dor_missing)

* Interpretação:
* SMD < 0,1 → Diferença desprezível.
* 0,1 – 0,3 → Pequena diferença.
* 0,3 – 0,5 → Diferença moderada.
* > 0,5 → Grande diferença.


********************************************************************************
* ANÁLISE FATORIAL EXPLORATÓRIA E CONFIRMATÓRIA

********************************************************************************
* Exploratória
factor bens escolaridade renda if idade_cat>=3
factor  bens renda crowding if idade_cat<3



* Confirmatória
*sem (SES ->  bens escola rendafamiliar), method(mlmv)
gsem (bens <- SES) (renda <- SES) (escolaridade <- SES, ologit) if idade_cat >= 3, latent(SES) 

* Gerando o Fator
predict fator_ses if idade_cat >= 3, latent(SES)
xtile SES_adulto = fator_ses, nq(5)

* Cargas padronizadas
*sem, standardized

* Índices de Modificação
*estat mindices

* Ajuste global do modelo (fit)
*estat gof, stats(all)

* Confirmatória
gsem (bens <- SES) (crowding <- SES) (renda <- SES) if idade_cat < 3, latent(SES) 
predict fator_ses_2 if idade_cat < 3, latent(SES)
xtile SES_criança = fator_ses_2, nq(5)


* vou apagar para gerar dentro do MICE
drop SES_criança fator_ses_2 SES_adulto fator_ses

* Pontos de corte recomendados
* https://imaging.mrc-cbu.cam.ac.uk/statswiki/FAQ/thresholds




********************************************************************************
* Descritiva
********************************************************************************
svyset setor [pweight=bwgr_et],  vce(linearized) singleunit(certainty)

* Tabela 1
svy: prop i.regiao
svy: prop i.sexo

* Tabela 2
svy: prop dor if regiao==1

* Tabela Descritiva de prevalências
svy: prop CPI_cat if idade_cat==2


svy: prop CPI_cat if idade_cat==4 & renda==0


********************************************************************************
* MICE
********************************************************************************
* Limpar configuração (se precisar)
* mi stset, clear

* Definir para colocar as variáveis/bancos no formato long
mi set mlong 

* Variáveis que serão imputadas
mi register imputed bens escolaridade_cat renda crowding raça idade_cat 

* Variáveis preditoras
mi register regular regiao sexo 

mi impute chained ///
    (regress) crowding ///
    (ologit) renda escolaridade_cat bens ///
    = i.regiao i.sexo i.idade_cat i.raça, add(40) rseed(21) force

**** SELECIONAR MELHOR MODELO ****
* Se for ordinal                 Usar    (ologit)
* Se for multinomial (sem ordem) Usar    (mlogit)
* Se for contínua                Usar    (regress)
* Se for Binária                 Usar    (logit)



********************************************************************************
* Qualquer recategorização aqui vai precisar ser feita usando "mi xeq:"
* ----------------------------------------------------------------------
* Criando os desfechos como decil
*mi xeq: xtile posição_social_10 = pos_social, nq(10)

* ---------------------------------------------------------------------------

********************************************************************************
* IPTW - Inverse Probability of Treatment Weighting
********************************************************************************
* É importante criar o IPTW em dados sem missig (preditores) pois se nao ele nao consegue estimar
* os pesos das pessoas com missing ele só estima de quem tem os dados completos. detalhe importante

mi xeq: generate missing = CPI_cat_missing
mi xeq: recode missing 1=0 0=1
mi xeq: la val missing missing 
mi xeq: la define missing 0"Acompanhado" 1"missing"

mi xeq: logit missing  i.regiao i.sexo i.idade_cat i.raça i.renda i.escolaridade_cat bens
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


********************************************************************************
* ANÁLISE FATORIAL EXPLORATÓRIA E CONFIRMATÓRIA dentro do MICE
********************************************************************************

* Confirmatória
*sem (SES ->  bens escola rendafamiliar), method(mlmv)
mi xeq: gsem (bens <- SES) (renda <- SES) (escolaridade_cat <- SES, ologit) if idade_cat >= 3, latent(SES) 

* Gerando o Fator
mi xeq: predict fator_ses if idade_cat >= 3, latent(SES)
mi xeq: xtile SES_adulto = fator_ses, nq(5)

* Confirmatória
mi xeq: gsem (bens <- SES) (crowding <- SES) (renda <- SES) if idade_cat < 3, latent(SES) 
mi xeq: predict fator_ses_2 if idade_cat < 3, latent(SES)
mi xeq: xtile SES_criança = fator_ses_2, nq(5)


********************************************************************************
* Análise de Inequidade
********************************************************************************
* Ajustar pesos com IPTW
mi xeq: generate peso = bwgr_et * iptw_stab 
mi xeq: gen peso2 = round(peso)
mi xeq: gen bwgr_et2 = round(bwgr_et)

* SVY 
* A variável "bwgr_et" é a variável de peso. Porém, ela está com virgula. é necessário mudar para ponto
* svyset [pweight=peso], strata(estrato) psu(psu)
* svyset setor [pweight=peso], strata(estrato) vce(linearized) singleunit(certainty)

*--------------------- PPD ≥4 mm -----------------------------------------------
* Sensibilidade
mi estimate, cmdok: siilogit SES_criança CPI_cat if idade_cat==2 [w=peso], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==4 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_criança CPI_cat if idade_cat==2 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==3 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==4 [w=bwgr_et], nograph
*-----
* * Sensibilidade
mi estimate, cmdok: cixr SES_criança CPI_cat if idade_cat==2 [w=peso2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==3 [w=peso2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==4 [w=peso2], nograph
* 
mi estimate, cmdok: cixr SES_criança CPI_cat if idade_cat==2 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==3 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==4 [w=bwgr_et2], nograph

*--------------------- CAL ≥4 mm  -----------------------------------------------
* Sensibilidade
mi estimate, cmdok: siilogit SES_adulto PIP if idade_cat==3 [w=peso], nograph
mi estimate, cmdok: siilogit SES_adulto PIP if idade_cat==4 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_adulto PIP if idade_cat==3 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto PIP if idade_cat==4 [w=bwgr_et], nograph
*-----
* Sensibilidade
mi estimate, cmdok: cixr SES_adulto PIP if idade_cat==3 [w=peso2], nograph
mi estimate, cmdok: cixr SES_adulto PIP if idade_cat==4 [w=peso2], nograph
* 
mi estimate, cmdok: cixr SES_adulto PIP if idade_cat==3 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto PIP if idade_cat==4 [w=bwgr_et2], nograph

*--------------------- Gingival Bleedeing  --------------------------------------
* Sensibilidade
mi estimate, cmdok: siilogit SES_criança CPI_cat_adolescentes_Sang if idade_cat==1 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_criança CPI_cat_adolescentes_Sang if idade_cat==1 [w=bwgr_et], nograph
*-----
* Sensibilidade
mi estimate, cmdok: cixr SES_criança CPI_cat_adolescentes_Sang if idade_cat==1 [w=peso2], nograph
*
mi estimate, cmdok: cixr SES_criança CPI_cat_adolescentes_Sang if idade_cat==1 [w=bwgr_et2], nograph

*--------------------- Calculus  -----------------------------------------------
* Sensibilidade
mi estimate, cmdok: siilogit SES_criança CPI_cat_adolescentes_Calc if idade_cat==1 [w=peso], nograph
*
mi estimate, cmdok: siilogit SES_criança CPI_cat_adolescentes_Calc if idade_cat==1 [w=bwgr_et], nograph
*-----
* Sensibilidade
mi estimate, cmdok: cixr SES_criança CPI_cat_adolescentes_Calc if idade_cat==1 [w=peso2], nograph
*
mi estimate, cmdok: cixr SES_criança CPI_cat_adolescentes_Calc if idade_cat==1 [w=bwgr_et2], nograph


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
mi estimate, cmdok: siilogit SES_criança_maior CPI_cat if idade_cat==2 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto_maior CPI_cat if idade_cat==3 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto_maior CPI_cat if idade_cat==4 [w=bwgr_et], nograph
*-----
mi estimate, cmdok: cixr SES_criança_maior CPI_cat if idade_cat==2 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto_maior CPI_cat if idade_cat==3 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto_maior CPI_cat if idade_cat==4 [w=bwgr_et2], nograph

*--------------------- CAL ≥4 mm  -----------------------------------------------
*
mi estimate, cmdok: siilogit SES_adulto_maior PIP if idade_cat==3 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto_maior PIP if idade_cat==4 [w=bwgr_et], nograph
*-----
mi estimate, cmdok: cixr SES_adulto_maior PIP if idade_cat==3 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto_maior PIP if idade_cat==4 [w=bwgr_et2], nograph

*--------------------- Gingival Bleedeing  --------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_maior CPI_cat_adolescentes_Sang if idade_cat==1 [w=bwgr_et], nograph
*-----
mi estimate, cmdok: cixr SES_criança_maior CPI_cat_adolescentes_Sang if idade_cat==1 [w=bwgr_et2], nograph

*--------------------- Calculus  ------------------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_maior CPI_cat_adolescentes_Calc if idade_cat==1 [w=bwgr_et], nograph
*-----
mi estimate, cmdok: cixr SES_criança_maior CPI_cat_adolescentes_Calc if idade_cat==1 [w=bwgr_et2], nograph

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
mi estimate, cmdok: siilogit SES_criança_menor CPI_cat if idade_cat==2 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto_menor CPI_cat if idade_cat==3 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto_menor CPI_cat if idade_cat==4 [w=bwgr_et], nograph
*-----
mi estimate, cmdok: cixr SES_criança_menor CPI_cat if idade_cat==2 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto_menor CPI_cat if idade_cat==3 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto_menor CPI_cat if idade_cat==4 [w=bwgr_et2], nograph

*--------------------- CAL ≥4 mm  -----------------------------------------------
*
mi estimate, cmdok: siilogit SES_adulto_menor PIP if idade_cat==3 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto_menor PIP if idade_cat==4 [w=bwgr_et], nograph
*-----
mi estimate, cmdok: cixr SES_adulto_menor PIP if idade_cat==3 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto_menor PIP if idade_cat==4 [w=bwgr_et2], nograph

*--------------------- Gingival Bleedeing  --------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_menor CPI_cat_adolescentes_Sang if idade_cat==1 [w=bwgr_et], nograph
*-----
mi estimate, cmdok: cixr SES_criança_menor CPI_cat_adolescentes_Sang if idade_cat==1 [w=bwgr_et2], nograph

*--------------------- Calculus  ------------------------------------------------
*
mi estimate, cmdok: siilogit SES_criança_menor CPI_cat_adolescentes_Calc if idade_cat==1 [w=bwgr_et], nograph
*-----
mi estimate, cmdok: cixr SES_criança_menor CPI_cat_adolescentes_Calc if idade_cat==1 [w=bwgr_et2], nograph


********************************************************************************
* Resultados dos Gráficos
********************************************************************************

mi svyset setor [pweight=bwgr_et],  vce(linearized) singleunit(certainty)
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





********************************************************************************
* Análise de sensibilidade que o gustavo sugeriu
********************************************************************************
mi xeq: generate CPI_cat_2s = maxcpi
mi xeq: recode CPI_cat_2s 0/max=0

mi xeq: generate Acpi_b17 = cpi_b17
mi xeq: generate Acpi_b11 = cpi_b11
mi xeq: generate Acpi_b27 = cpi_b27
mi xeq: generate Acpi_b37 = cpi_b37
mi xeq: generate Acpi_b31 = cpi_b31
mi xeq: generate Acpi_b47 = cpi_b47

mi xeq: recode Acpi_b17 3/4=1
mi xeq: recode Acpi_b11 3/4=1
mi xeq: recode Acpi_b27 3/4=1
mi xeq: recode Acpi_b37 3/4=1
mi xeq: recode Acpi_b31 3/4=1
mi xeq: recode Acpi_b47 3/4=1

mi xeq: egen soma = rowtotal(Acpi_b17 Acpi_b11 Acpi_b27 Acpi_b37 Acpi_b31 Acpi_b47), missing
mi xeq: recode CPI_cat_2s 0=1 if soma >1


*
mi estimate, cmdok: siilogit SES_criança CPI_cat_2s if idade_cat==2 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat_2s if idade_cat==3 [w=bwgr_et], nograph
mi estimate, cmdok: siilogit SES_adulto CPI_cat_2s if idade_cat==4 [w=bwgr_et], nograph
*-----
* 
mi estimate, cmdok: cixr SES_criança CPI_cat_2s if idade_cat==2 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat_2s if idade_cat==3 [w=bwgr_et2], nograph
mi estimate, cmdok: cixr SES_adulto CPI_cat_2s if idade_cat==4 [w=bwgr_et2], nograph


********************************************************************************
* Probabilistic Bias Analysis - misclassificação do desfecho periodontal (CPI)
* devido a protocolo de registro parcial (sextantes) vs. exame boca-toda
********************************************************************************


mi estimate, cmdok: siilogit SES_criança_menor CPI_cat if idade_cat==2 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_menor CPI_cat if idade_cat==3 [w=wi_pesodel], nograph
mi estimate, cmdok: siilogit SES_adulto_menor CPI_cat if idade_cat==4 [w=wi_pesodel], nograph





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
* Probabilistic Bias Analysis
* Nondifferential outcome misclassification (CPI)
******************************************************
* Manter só um banco imputado
mi extract 1, clear


mi estimate, cmdok: siilogit SES_criança CPI_cat if idade_cat==2 [w=bwgr_et], nograph  // Ok
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==3 [w=bwgr_et], nograph   //  
mi estimate, cmdok: siilogit SES_adulto CPI_cat if idade_cat==4 [w=bwgr_et], nograph   // 

mi estimate, cmdok: cixr SES_criança CPI_cat if idade_cat==2 [w=bwgr_et2], nograph  // 
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==3 [w=bwgr_et2], nograph  //
mi estimate, cmdok: cixr SES_adulto CPI_cat if idade_cat==4 [w=bwgr_et2], nograph  //


*-------------------------------------------------------------------------------

******************************************************
* Probabilistic Bias Analysis - SII - M1
******************************************************

capture postclose resultados
capture erase pba.dta

tempname resultados

postfile `resultados' ///
    sim_id se sp p_obs p_true sii ///
    using pba, replace

set seed 21


* Prevalência observada e erro-padrão
quietly proportion CPI_cat [pweight=bwgr_et] if idade_cat==2

scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])


forvalues i = 1/1000 {

    preserve


    *------------------------------------------
    * Sensibilidade e especificidade
    * Triangular: estimativa pontual + limites
    *------------------------------------------

    * Sensibilidade 81,7% ±5 pontos percentuais
    quietly rtri 0.817 0.05
    scalar Se = r(x)

    * Especificidade 89,1% ±5 pontos percentuais
    quietly rtri 0.891 0.05
    scalar Sp = r(x)
    *------------------------------------------
    * Sorteia prevalência observada
    *------------------------------------------
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)

    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    *------------------------------------------
    * Rogan-Gladen
    *------------------------------------------

    scalar p_true = ///
        (p_cpi_obs + Sp - 1)/(Se + Sp - 1)

    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1


    *------------------------------------------
    * Probabilidade posterior (Bayes)
    *------------------------------------------
    scalar p1_pos = ///
        (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))

    scalar p1_neg = ///
        ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    *------------------------------------------
    * Reclassificação probabilística
    *------------------------------------------
    generate CPI_true_sim = .

    replace CPI_true_sim = ///
        (runiform() < p1_pos) if CPI_cat==1

    replace CPI_true_sim = ///
        (runiform() < p1_neg) if CPI_cat==0

    *------------------------------------------
    * Verifica se há variabilidade no desfecho
    *------------------------------------------
    quietly count if idade_cat==2 & CPI_true_sim==1
    local npos = r(N)

    quietly count if idade_cat==2 & CPI_true_sim==0
    local nneg = r(N)


    if (`npos'>0 & `nneg'>0) {


        capture quietly siilogit ///
            SES_criança CPI_true_sim ///
            if idade_cat==2 [w=bwgr_et], nograph


        if (_rc==0) {


            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(sii))

        }

    }


    restore

}


postclose `resultados'

* Resumo da PBA
preserve
use pba, clear
summarize sii, detail
centile sii, centile(2.5 50 97.5)
histogram sii, normal ///
    xtitle("Corrected SII") ///
    ytitle("Frequency")
restore



-------------------------------------------------------------------------------

******************************************************
* Probabilistic Bias Analysis - SII - M2
******************************************************
* Original 
siilogit SES_adulto CPI_cat if idade_cat==3 [w=bwgr_et], nograph

capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true sii using pba, replace
set seed 21

* Prevalência observada e erro-padrão
quietly proportion CPI_cat [pweight=bwgr_et] if idade_cat==3       //     Ajustar Aqui

scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])


forvalues i = 1/1000 {
    preserve
    *------------------------------------------
    * Sensibilidade e especificidade
    * Triangular: estimativa pontual + limites
    *------------------------------------------
    * Sensibilidade 81,7% ±5 pontos percentuais
    quietly rtri 0.817 0.05
    scalar Se = r(x)

    * Especificidade 89,1% ±5 pontos percentuais
    quietly rtri 0.891 0.05
    scalar Sp = r(x)
    *------------------------------------------
    * Sorteia prevalência observada
    *------------------------------------------
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)
    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    *------------------------------------------
    * Rogan-Gladen
    *------------------------------------------
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)
    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    *------------------------------------------
    * Probabilidade posterior (Bayes)
    *------------------------------------------
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    *------------------------------------------
    * Reclassificação probabilística
    *------------------------------------------
    generate CPI_true_sim = .
    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    *------------------------------------------
    * Verifica se há variabilidade no desfecho
    *------------------------------------------
    quietly count if idade_cat==3 & CPI_true_sim==1        //     Ajustar Aqui
    local npos = r(N)

    quietly count if idade_cat==3 & CPI_true_sim==0        //     Ajustar Aqui
    local nneg = r(N)

    if (`npos'>0 & `nneg'>0) {
        capture quietly siilogit SES_adulto CPI_true_sim if idade_cat==3 [w=bwgr_et], nograph    //     Ajustar Aqui
        if (_rc==0) {
            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(sii))
        }

    }

    restore
}


postclose `resultados'

* Resumo da PBA
preserve
use pba, clear
summarize sii, detail
centile sii, centile(2.5 50 97.5)
histogram sii, normal ///
    xtitle("Corrected SII") ///
    ytitle("Frequency")
restore



*-------------------------------------------------------------------------------
******************************************************
* Probabilistic Bias Analysis - SII - M3
******************************************************
* Original 
siilogit SES_adulto CPI_cat if idade_cat==4 [w=bwgr_et], nograph

capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true sii using pba, replace
set seed 21

* Prevalência observada e erro-padrão
quietly proportion CPI_cat [pweight=bwgr_et] if idade_cat==4       //     Ajustar Aqui

scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])


forvalues i = 1/1000 {
    preserve
    *------------------------------------------
    * Sensibilidade e especificidade
    * Triangular: estimativa pontual + limites
    *------------------------------------------
    * Sensibilidade 81,7% ±5 pontos percentuais
    quietly rtri 0.817 0.05
    scalar Se = r(x)

    * Especificidade 89,1% ±5 pontos percentuais
    quietly rtri 0.891 0.05
    scalar Sp = r(x)
    *------------------------------------------
    * Sorteia prevalência observada
    *------------------------------------------
    scalar p_cpi_obs = rnormal(p_obs_mean, p_obs_se)
    if p_cpi_obs < 0 scalar p_cpi_obs = 0
    if p_cpi_obs > 1 scalar p_cpi_obs = 1

    *------------------------------------------
    * Rogan-Gladen
    *------------------------------------------
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)
    if p_true < 0 scalar p_true = 0
    if p_true > 1 scalar p_true = 1

    *------------------------------------------
    * Probabilidade posterior (Bayes)
    *------------------------------------------
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    *------------------------------------------
    * Reclassificação probabilística
    *------------------------------------------
    generate CPI_true_sim = .
    replace CPI_true_sim = (runiform() < p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform() < p1_neg) if CPI_cat==0

    *------------------------------------------
    * Verifica se há variabilidade no desfecho
    *------------------------------------------
    quietly count if idade_cat==4 & CPI_true_sim==1        //     Ajustar Aqui
    local npos = r(N)

    quietly count if idade_cat==4 & CPI_true_sim==0        //     Ajustar Aqui
    local nneg = r(N)

    if (`npos'>0 & `nneg'>0) {
        capture quietly siilogit SES_adulto CPI_true_sim if idade_cat==4 [w=bwgr_et], nograph    //     Ajustar Aqui
        if (_rc==0) {
            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(sii))
        }

    }

    restore
}


postclose `resultados'

* Resumo da PBA
preserve
use pba, clear
summarize sii, detail
centile sii, centile(2.5 50 97.5)
histogram sii, normal ///
    xtitle("Corrected SII") ///
    ytitle("Frequency")
restore


*-------------------------------------------------------------------------------
******************************************************
* Probabilistic Bias Analysis - SII - M4
******************************************************
* Original 
cixr SES_criança CPI_cat if idade_cat==2 [w=bwgr_et2], nograph

capture postclose resultados
capture erase pba.dta

tempname resultados

postfile `resultados' ///
    sim_id se sp p_obs p_true cix ///
    using pba, replace

set seed 21

*---------------------------------------------------------
* Prevalência observada e erro-padrão
*---------------------------------------------------------

quietly proportion CPI_cat [pweight=bwgr_et2] if idade_cat==2

scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

local ok = 0

forvalues i = 1/1000 {

    preserve

    *-----------------------------------------------------
    * Sensibilidade e especificidade (triangular)
    *-----------------------------------------------------
    quietly rtri 0.817 0.05
    scalar Se = r(x)

    quietly rtri 0.891 0.05
    scalar Sp = r(x)

    *-----------------------------------------------------
    * Prevalência observada
    *-----------------------------------------------------
    scalar p_cpi_obs = rnormal(p_obs_mean,p_obs_se)

    if p_cpi_obs<0 scalar p_cpi_obs=0
    if p_cpi_obs>1 scalar p_cpi_obs=1

    *-----------------------------------------------------
    * Rogan-Gladen
    *-----------------------------------------------------
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)
    if p_true<0 scalar p_true=0
    if p_true>1 scalar p_true=1

    *-----------------------------------------------------
    * Bayes
    *-----------------------------------------------------
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    *-----------------------------------------------------
    * Reclassificação
    *-----------------------------------------------------
    generate CPI_true_sim = .
    replace CPI_true_sim = (runiform()<p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform()<p1_neg) if CPI_cat==0

    *-----------------------------------------------------
    * Verifica variabilidade
    *-----------------------------------------------------

    quietly count if idade_cat==2 & CPI_true_sim==1                                            // Ajustar Aqui
    local npos = r(N)

    quietly count if idade_cat==2 & CPI_true_sim==0                                             // Ajustar Aqui
    local nneg = r(N)

    if (`npos'>0 & `nneg'>0) {

        capture noisily cixr SES_criança CPI_true_sim if idade_cat==2 [w=bwgr_et2], nograph       // Ajustar Aqui

        if (_rc==0) {

            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(cix))

            local ++ok
        }
        else {

            display "Iteração `i' falhou. rc = " _rc
        }

    }
    else {
        display "Iteração `i': sem variabilidade (npos=`npos', nneg=`nneg')"
    }
    restore
}
postclose `resultados'
display "Simulações válidas: `ok'"


* Resultados
preserve
use pba, clear
describe
count
summarize cix, detail
centile cix, centile(2.5 50 97.5)
histogram cix, normal ///
    xtitle("Corrected CIX") ///
    ytitle("Frequency")
restore



*-------------------------------------------------------------------------------
******************************************************
* Probabilistic Bias Analysis - SII - M5
******************************************************
* Original 
cixr SES_adulto CPI_cat if idade_cat==3 [w=bwgr_et2], nograph

capture postclose resultados
capture erase pba.dta

tempname resultados

postfile `resultados' sim_id se sp p_obs p_true cix using pba, replace

set seed 21

*---------------------------------------------------------
* Prevalência observada e erro-padrão
*---------------------------------------------------------
quietly proportion CPI_cat [pweight=bwgr_et2] if idade_cat==3        // Ajustar aqui

scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

local ok = 0

forvalues i = 1/1000 {

    preserve

    *-----------------------------------------------------
    * Sensibilidade e especificidade (triangular)
    *-----------------------------------------------------
    quietly rtri 0.817 0.05
    scalar Se = r(x)

    quietly rtri 0.891 0.05
    scalar Sp = r(x)

    *-----------------------------------------------------
    * Prevalência observada
    *-----------------------------------------------------
    scalar p_cpi_obs = rnormal(p_obs_mean,p_obs_se)

    if p_cpi_obs<0 scalar p_cpi_obs=0
    if p_cpi_obs>1 scalar p_cpi_obs=1

    *-----------------------------------------------------
    * Rogan-Gladen
    *-----------------------------------------------------
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)
    if p_true<0 scalar p_true=0
    if p_true>1 scalar p_true=1

    *-----------------------------------------------------
    * Bayes
    *-----------------------------------------------------
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    *-----------------------------------------------------
    * Reclassificação
    *-----------------------------------------------------
    generate CPI_true_sim = .
    replace CPI_true_sim = (runiform()<p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform()<p1_neg) if CPI_cat==0

    *-----------------------------------------------------
    * Verifica variabilidade
    *-----------------------------------------------------

    quietly count if idade_cat==3 & CPI_true_sim==1                                            // Ajustar Aqui
    local npos = r(N)

    quietly count if idade_cat==3 & CPI_true_sim==0                                             // Ajustar Aqui
    local nneg = r(N)

    if (`npos'>0 & `nneg'>0) {

        capture noisily cixr SES_adulto CPI_true_sim if idade_cat==3 [w=bwgr_et2], nograph       // Ajustar Aqui

        if (_rc==0) {

            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(cix))

            local ++ok
        }
        else {

            display "Iteração `i' falhou. rc = " _rc
        }

    }
    else {
        display "Iteração `i': sem variabilidade (npos=`npos', nneg=`nneg')"
    }
    restore
}
postclose `resultados'
display "Simulações válidas: `ok'"


* Resultados
preserve
use pba, clear
describe
count
summarize cix, detail
centile cix, centile(2.5 50 97.5)
histogram cix, normal ///
    xtitle("Corrected CIX") ///
    ytitle("Frequency")
restore



*-------------------------------------------------------------------------------
******************************************************
* Probabilistic Bias Analysis - SII - M6
******************************************************
* Original 
cixr SES_adulto CPI_cat if idade_cat==4 [w=bwgr_et2], nograph

capture postclose resultados
capture erase pba.dta

tempname resultados

postfile `resultados' sim_id se sp p_obs p_true cix using pba, replace

set seed 21

*---------------------------------------------------------
* Prevalência observada e erro-padrão
*---------------------------------------------------------
quietly proportion CPI_cat [pweight=bwgr_et2] if idade_cat==4        // Ajustar aqui

scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

local ok = 0

forvalues i = 1/1000 {

    preserve

    *-----------------------------------------------------
    * Sensibilidade e especificidade (triangular)
    *-----------------------------------------------------
    quietly rtri 0.817 0.05
    scalar Se = r(x)

    quietly rtri 0.891 0.05
    scalar Sp = r(x)

    *-----------------------------------------------------
    * Prevalência observada
    *-----------------------------------------------------
    scalar p_cpi_obs = rnormal(p_obs_mean,p_obs_se)

    if p_cpi_obs<0 scalar p_cpi_obs=0
    if p_cpi_obs>1 scalar p_cpi_obs=1

    *-----------------------------------------------------
    * Rogan-Gladen
    *-----------------------------------------------------
    scalar p_true = (p_cpi_obs + Sp - 1)/(Se + Sp - 1)
    if p_true<0 scalar p_true=0
    if p_true>1 scalar p_true=1

    *-----------------------------------------------------
    * Bayes
    *-----------------------------------------------------
    scalar p1_pos = (Se*p_true)/(Se*p_true + (1-Sp)*(1-p_true))
    scalar p1_neg = ((1-Se)*p_true)/((1-Se)*p_true + Sp*(1-p_true))

    *-----------------------------------------------------
    * Reclassificação
    *-----------------------------------------------------
    generate CPI_true_sim = .
    replace CPI_true_sim = (runiform()<p1_pos) if CPI_cat==1
    replace CPI_true_sim = (runiform()<p1_neg) if CPI_cat==0

    *-----------------------------------------------------
    * Verifica variabilidade
    *-----------------------------------------------------

    quietly count if idade_cat==4 & CPI_true_sim==1                                            // Ajustar Aqui
    local npos = r(N)

    quietly count if idade_cat==4 & CPI_true_sim==0                                             // Ajustar Aqui
    local nneg = r(N)

    if (`npos'>0 & `nneg'>0) {

        capture noisily cixr SES_adulto CPI_true_sim if idade_cat==4 [w=bwgr_et2], nograph       // Ajustar Aqui

        if (_rc==0) {

            post `resultados' ///
                (`i') ///
                (Se) ///
                (Sp) ///
                (p_cpi_obs) ///
                (p_true) ///
                (r(cix))

            local ++ok
        }
        else {

            display "Iteração `i' falhou. rc = " _rc
        }

    }
    else {
        display "Iteração `i': sem variabilidade (npos=`npos', nneg=`nneg')"
    }
    restore
}
postclose `resultados'
display "Simulações válidas: `ok'"


* Resultados
preserve
use pba, clear
describe
count
summarize cix, detail
centile cix, centile(2.5 50 97.5)
histogram cix, normal ///
    xtitle("Corrected CIX") ///
    ytitle("Frequency")
restore







**************************** Fiz Até Aqui **************************************










* Original no M1:
siilogit SES_criança CPI_cat if idade_cat==2 [w=bwgr_et], nograph

capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true sii using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=bwgr_et] if idade_cat==2
scalar p_obs_mean = e(b)[1,2]
scalar p_obs_se   = sqrt(e(V)[2,2])

forvalues i = 1/1000 {

    preserve

    * Sorteia sensibilidade e especificidade usando distribuição trapezoidal
    scalar u = runiform()

    if u < ((0.817-0.717)/(0.917-0.717)) {
    scalar Se = 0.717 + sqrt(u*(0.917-0.717)*(0.817-0.717))
    }
    else {
    scalar Se = 0.917 - sqrt((1-u)*(0.917-0.717)*(0.917-0.817))
    }
    
	scalar u = runiform()

    if u < ((0.891-0.791)/(0.991-0.791)) {
    scalar Sp = 0.791 + sqrt(u*(0.991-0.791)*(0.891-0.791))
    }
    else {
    scalar Sp = 0.991 - sqrt((1-u)*(0.991-0.791)*(0.991-0.891))
    }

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
    quietly siilogit SES_criança CPI_true_sim if idade_cat==2 [w=bwgr_et], nograph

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
siilogit SES_adulto CPI_cat if idade_cat==3 [w=bwgr_et], nograph 

capture postclose resultados
capture erase pba.dta

tempname resultados
postfile `resultados' sim_id se sp p_obs p_true sii using pba, replace

set seed 21

* Estima prevalência observada e seu erro-padrão
quietly proportion CPI_cat [pweight=bwgr_et] if idade_cat==3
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
    quietly siilogit SES_adulto CPI_true_sim if idade_cat==3 [w=bwgr_et], nograph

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



* Fiz Até aqui nesse banco

