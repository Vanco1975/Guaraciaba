#Include "Protheus.ch"
#Include "TopConn.ch"

/*/{Protheus.doc} GUAIMPAT
Importa bens do ativo imobilizado, com os campos ANEEL, a partir de um CSV.

Fluxo:
  1. Lê o CSV (separador ;). As colunas são achadas pelo nome no cabeçalho.
  2. Valida todas as linhas e mostra o que cada uma tem de errado.
  3. No modo Gravar, pede confirmação e inclui só as linhas sem erro, pela
     rotina padrão do Ativo Fixo (MSExecAuto da ATFA012). Um bem por transação.
  4. Relê o bem gravado. Se valor, taxa, datas ou conta forem diferentes do
     previsto, desfaz a inclusão daquele bem e registra o erro.

Regras:
  - Só processa a filial logada. As linhas de outras filiais são ignoradas.
  - Só inclui. Bem que já existe nunca é alterado.
  - A taxa vem do arquivo ou do grupo de bens. Sem taxa, a linha é recusada.
  - O bem entra Em Uso (N1_STATUS = 1), sem contabilização on-line.

Substitui a STAA021, que dependia da procedure sp_criafng.

Tabelas: grava SN1, SN3, SN4 e SN5 pela ATFA012;
         lê SNG, FNG, CT1, CTT, SA2, SNL, SAH, ZZ3, ZZ4, ZZ5 e ZZD
Execução: Fórmulas, U_GUAIMPAT, na empresa 02, em cada filial

@author GUARACIABA - Eloy P Vanco
@since  28/12/2026
/*/

#Define CRLF_ Chr(13) + Chr(10)

// Posições de cada linha validada (aLinhas)
#Define L_NUM   1    // número da linha no arquivo
#Define L_REG   2    // valores, na ordem de aLay
#Define L_ERR   3    // erros
#Define L_AVI   4    // avisos
#Define L_TAXAS 5    // taxas das moedas 1 a 5
#Define L_CONTA 6    // conta do bem no grupo
#Define L_ENTID 7    // contas, custos, itens e classes do saldo: {{campo, valor}, ...}

// Posições dos bens que já existem na filial (aBens)
#Define B_BASE  1
#Define B_ITEM  2
#Define B_CHAPA 3
#Define B_SERIE 4
#Define B_DATA  5
#Define B_VALOR 6
#Define B_LOTE  7
#Define B_STAT  8

Static cTitRot := "Importação de bens - Ativo Imobilizado ANEEL"

//==============================================================================
User Function GUAIMPAT()
//==============================================================================
    Local aPar    := {}
    Local aRet    := {}
    Local cArq    := ""
    Local nMax    := 0
    Local nBons   := 0
    Local nFora   := 0
    Local lGravar := .F.

    Private oProcess := Nil
    Private aLogUpd  := {}
    Private nItem    := 0
    Private aLay     := Layout()
    Private aLinhas  := {}
    Private aBens    := {}
    Private aCads    := {}
    Private cLote    := ""
    Private dPosDep  := CToD("")
    Private dUltDep  := CToD("")
    Private dBloqMov := CToD("")
    Private cMoeAtf  := "1"
    Private cTipDep  := ""
    Private lZeraDep := .F.
    Private lErrGer  := .F.   // erro geral: impede a gravação, mas não a validação

    If Type("cEmpAnt") <> "C" .Or. Empty(cEmpAnt)
        MsgStop("Execute esta rotina de dentro do sistema, em Fórmulas.", "GUAIMPAT")
        Return Nil
    EndIf
    If !Ambiente()
        Return Nil
    EndIf

    aAdd(aPar, {6, "Arquivo CSV", Space(200), "", "", "", 90, .T., "Arquivo CSV (*.csv)|*.csv", "", GETF_LOCALHARD + GETF_NETWORKDRIVE})
    aAdd(aPar, {1, "Lote da importação", Space(TamSX3("N1_XLOTE")[1]), "@!", "", "", ".T.", 80, .T.})
    aAdd(aPar, {1, "Depreciação acumulada até", CToD(""), "", "", "", ".T.", 55, .F.})
    aAdd(aPar, {2, "Modo", "1=Simular", {"1=Simular", "2=Gravar"}, 60, "", .T.})
    aAdd(aPar, {1, "Máximo a gravar (0 = todos)", 0, "@E 99999", "", "", ".T.", 40, .F.})
    If !ParamBox(aPar, cTitRot, @aRet,,,,,,,, .F., .F.)
        Return Nil
    EndIf

    cArq    := AllTrim(aRet[1])
    cLote   := AllTrim(aRet[2])
    dPosDep := aRet[3]
    lGravar := Left(cValToChar(aRet[4]), 1) == "2"
    nMax    := aRet[5]

    GrvLog(IIf(lGravar, "*** GRAVAÇÃO ***", "*** SIMULAÇÃO - NADA FOI GRAVADO ***"))
    GrvLog("Empresa " + cEmpAnt + " / filial " + cFilAnt + " - " + DToC(Date()) + " " + Time())
    GrvLog("Arquivo: " + cArq)
    GrvLog("Lote: " + cLote)
    GrvLog("Último cálculo de depreciação (MV_ULTDEPR): " + DToC(dUltDep) + " | MV_TIPDEPR: " + cTipDep + " | Moeda do ativo (MV_ATFMOED): " + cMoeAtf)
    GrvLog("")

    oProcess := MsNewProcess():New({|lEnd| Validar(@lEnd, cArq, @nFora)}, cTitRot, "Preparando...", .T.)
    oProcess:Activate()

    aEval(aLinhas, {|x| nBons += IIf(Empty(x[L_ERR]), 1, 0)})
    GrvLog("")
    GrvLog("Validação: " + cValToChar(Len(aLinhas)) + " linhas da filial " + cFilAnt + ", " + cValToChar(nBons) + " sem erro, " + ;
           cValToChar(Len(aLinhas) - nBons) + " recusadas. " + cValToChar(nFora) + " de outras filiais, ignoradas.")

    If lGravar
        If lErrGer
            MsgStop("Há um erro geral que impede a gravação. Veja o log.", cTitRot)
        ElseIf nBons == 0
            MsgStop("Nenhuma linha pode ser gravada. Veja o log.", cTitRot)
        ElseIf MsgNoYes("Linhas sem erro: " + cValToChar(nBons) + CRLF_ + "Linhas recusadas, que não serão gravadas: " + ;
                        cValToChar(Len(aLinhas) - nBons) + CRLF_ + CRLF_ + "Incluir " + ;
                        cValToChar(IIf(nMax > 0, Min(nMax, nBons), nBons)) + " bem(ns) na filial " + cFilAnt + "?", cTitRot)
            oProcess := MsNewProcess():New({|lEnd| Gravar(@lEnd, nMax, nBons)}, cTitRot, "Preparando...", .T.)
            oProcess:Activate()
        Else
            GrvLog("Gravação cancelada pelo usuário. Nenhum bem foi incluído.")
        EndIf
    EndIf

    LogServ()
    MostraLog(cTitRot)
Return Nil

//==============================================================================
/*/ Colunas: {nome, tipo, obrigatória, campo que recebe o valor, só norma ANEEL?}.
    Campo vazio = o valor é tratado no programa. /*/
//==============================================================================
Static Function Layout()
    Local aRet := {}

    aAdd(aRet, {"FILIAL",              "C", .T., "",           .F.})
    aAdd(aRet, {"CODIGO",              "C", .T., "N1_CBASE",   .F.})
    aAdd(aRet, {"ITEM",                "C", .F., "N1_ITEM",    .F.})
    aAdd(aRet, {"PLAQUETA",            "C", .F., "N1_CHAPA",   .F.})
    aAdd(aRet, {"DESCRICAO",           "C", .T., "N1_DESCRIC", .F.})
    aAdd(aRet, {"DESC_COMPLETA",       "C", .F., "N1_XDESCP",  .F.})
    aAdd(aRet, {"QUANTIDADE",          "N", .T., "",           .F.})
    aAdd(aRet, {"UNIDADE",             "C", .F., "N1_XUNID",   .F.})
    aAdd(aRet, {"DT_AQUISICAO",        "D", .T., "",           .F.})
    aAdd(aRet, {"VALOR_ORIGINAL",      "N", .T., "",           .F.})
    aAdd(aRet, {"GRUPO",               "C", .F., "N1_GRUPO",   .F.})
    aAdd(aRet, {"CONTA",               "C", .F., "",           .F.})
    aAdd(aRet, {"CCUSTO",              "C", .F., "N3_CCUSTO",  .F.})
    aAdd(aRet, {"TAXA_DEPR",           "N", .F., "",           .F.})
    aAdd(aRet, {"DT_INI_DEPR",         "D", .F., "",           .F.})
    aAdd(aRet, {"DEPR_ACUMULADA",      "N", .T., "",           .F.})
    aAdd(aRet, {"DT_FIM_DEPR",         "D", .F., "",           .F.})
    aAdd(aRet, {"NORMA_ANEEL",         "C", .T., "N1_XR674",   .F.})
    aAdd(aRet, {"ODI",                 "C", .F., "N1_XODI",    .T.})
    aAdd(aRet, {"TI",                  "C", .F., "N1_XTI",     .T.})
    aAdd(aRet, {"CM",                  "C", .F., "N1_XCM",     .T.})
    aAdd(aRet, {"TUC",                 "C", .F., "N1_XTUC",    .T.})
    aAdd(aRet, {"A1",                  "C", .F., "N1_XA1",     .T.})
    aAdd(aRet, {"A2",                  "C", .F., "N1_XA2",     .T.})
    aAdd(aRet, {"A3",                  "C", .F., "N1_XA3",     .T.})
    aAdd(aRet, {"A4",                  "C", .F., "N1_XA4",     .T.})
    aAdd(aRet, {"A5",                  "C", .F., "N1_XA5",     .T.})
    aAdd(aRet, {"A6",                  "C", .F., "N1_XA6",     .T.})
    aAdd(aRet, {"IDUC",                "C", .F., "N1_XIDUC",   .T.})
    aAdd(aRet, {"UAR",                 "C", .F., "N1_XUAR",    .T.})
    aAdd(aRet, {"NUM_SERIE",           "C", .F., "N1_XSERIE",  .F.})
    aAdd(aRet, {"MODELO",              "C", .F., "N1_XMODELO", .F.})
    aAdd(aRet, {"ANO_FABR",            "C", .F., "N1_XANOFAB", .F.})
    aAdd(aRet, {"FORMA_IMOB",          "C", .F., "N1_XFIMOB",  .F.})
    aAdd(aRet, {"FORNECEDOR",          "C", .F., "N1_FORNEC",  .F.})
    aAdd(aRet, {"LOJA",                "C", .F., "N1_LOJA",    .F.})
    aAdd(aRet, {"NOTA",                "C", .F., "N1_NFISCAL", .F.})
    aAdd(aRet, {"SERIE_NF",            "C", .F., "N1_NSERIE",  .F.})
    aAdd(aRet, {"LOCAL",               "C", .F., "N1_LOCAL",   .F.})
    aAdd(aRet, {"PERMITE_DUPLICADO",   "C", .F., "",           .F.})
Return aRet

//==============================================================================
/*/ Confere a customização e lê os parâmetros do Ativo Fixo /*/
//==============================================================================
Static Function Ambiente()
    Local cFalta := ""
    Local nX     := 0

    dbSelectArea("SN1")
    For nX := 1 To Len(aLay)
        If Left(aLay[nX][4], 4) == "N1_X" .And. SN1->(FieldPos(aLay[nX][4])) == 0
            cFalta += aLay[nX][4] + " "
        EndIf
    Next nX
    If SN1->(FieldPos("N1_XCODTB")) == 0 .Or. SN1->(FieldPos("N1_XLOTE")) == 0
        cFalta += "N1_XCODTB/N1_XLOTE "
    EndIf
    For nX := 1 To 4
        If !AliasInDic({"ZZ3", "ZZ4", "ZZ5", "ZZD"}[nX])
            cFalta += {"ZZ3", "ZZ4", "ZZ5", "ZZD"}[nX] + " "
        EndIf
    Next nX
    If !Empty(cFalta)
        MsgStop("Faltam campos ou tabelas da customização ANEEL nesta empresa: " + cFalta + CRLF_ + "Rode antes o U_UPDGUATF.", cTitRot)
        Return .F.
    EndIf

    dUltDep  := SuperGetMv("MV_ULTDEPR", .F., CToD(""))
    dBloqMov := SuperGetMv("MV_ATFBLQM", .F., CToD(""))
    cMoeAtf  := AllTrim(SuperGetMv("MV_ATFMOED", .F., "1"))
    cTipDep  := AllTrim(cValToChar(SuperGetMv("MV_TIPDEPR", .F., "")))
    lZeraDep := SuperGetMv("MV_ZRADEPR", .F., .F.)
    If ValType(dUltDep) <> "D"
        dUltDep := CToD("")
    EndIf
    If ValType(dBloqMov) <> "D"
        dBloqMov := CToD("")
    EndIf
Return .T.

//==============================================================================
/*/ Lê o arquivo e valida todas as linhas /*/
//==============================================================================
Static Function Validar(lEnd, cArq, nFora)
    Local aTxt  := {}
    Local aCab  := {}
    Local aMapa := {}
    Local aVal  := {}
    Local aReg  := {}
    Local aLin  := {}
    Local aChv  := {}
    Local aPlq  := {}
    Local aSer  := {}
    Local cChv  := ""
    Local cFil  := ""
    Local nX    := 0
    Local nY    := 0

    oProcess:SetRegua1(3)
    Etapa("Lendo o arquivo...")
    oProcess:SetRegua2(1)
    Item("Copiando para o servidor...")
    aTxt := LeArq(cArq)
    If Len(aTxt) < 2
        GrvLog("ERRO  o arquivo não pôde ser lido ou não tem linhas de dados")
        lErrGer := .T.
        Return Nil
    EndIf

    // Cabeçalho: nome desconhecido ou faltando interrompe, para nada ser ignorado em silêncio
    aCab := SepLin(aTxt[1][2])
    If Len(aCab) < 2
        GrvLog("ERRO  o cabeçalho não está separado por ponto e vírgula. No Excel, salve como CSV (separado por ponto e vírgula)")
        lErrGer := .T.
        Return Nil
    EndIf
    For nX := 1 To Len(aCab)
        aCab[nX] := Upper(AllTrim(aCab[nX]))
        nY := aScan(aLay, {|x| x[1] == aCab[nX]})
        If !Empty(aCab[nX]) .And. nY == 0
            GrvLog("ERRO  coluna desconhecida no cabeçalho: " + aCab[nX])
            lErrGer := .T.
        ElseIf nY > 0 .And. aScan(aMapa, nY) > 0
            GrvLog("ERRO  coluna repetida no cabeçalho: " + aCab[nX])
            lErrGer := .T.
        EndIf
        aAdd(aMapa, nY)
    Next nX
    For nX := 1 To Len(aLay)
        If aLay[nX][3] .And. aScan(aMapa, nX) == 0
            GrvLog("ERRO  falta a coluna obrigatória " + aLay[nX][1])
            lErrGer := .T.
        EndIf
    Next nX
    If lErrGer
        Return Nil
    EndIf

    Etapa("Lendo cadastros e bens da filial " + cFilAnt + "...")
    If !LeCads()
        lErrGer := .T.
        Return Nil
    EndIf

    Etapa("Validando as linhas...")
    oProcess:SetRegua2(Len(aTxt) - 1)
    For nX := 2 To Len(aTxt)
        If lEnd
            GrvLog("ERRO  validação cancelada pelo usuário. Nada será gravado")
            lErrGer := .T.
            Exit
        EndIf
        Item("Linha " + cValToChar(aTxt[nX][1]) + " (" + cValToChar(nX - 1) + "/" + cValToChar(Len(aTxt) - 1) + ")")
        aVal := SepLin(aTxt[nX][2])
        aReg := Array(Len(aLay))
        aFill(aReg, "")
        aLin := {aTxt[nX][1], aReg, {}, {}, {0, 0, 0, 0, 0}, "", {}}
        For nY := 1 To Min(Len(aVal), Len(aMapa))
            If aMapa[nY] > 0
                aReg[aMapa[nY]] := AllTrim(aVal[nY])
            EndIf
        Next nY

        // O Excel tira os zeros à esquerda da filial
        cFil := Vlr(aReg, "FILIAL")
        If !Empty(cFil) .And. Len(cFil) < Len(cFilAnt)
            cFil := PadL(cFil, Len(cFilAnt), "0")
        EndIf
        If !Empty(cFil) .And. !(cFil == cFilAnt) .And. Len(aVal) == Len(aCab)
            nFora++
            Loop
        EndIf

        If Len(aVal) <> Len(aCab)
            aAdd(aLin[L_ERR], "a linha tem " + cValToChar(Len(aVal)) + " colunas e o cabeçalho tem " + cValToChar(Len(aCab)))
        ElseIf Empty(cFil)
            aAdd(aLin[L_ERR], "FILIAL não informada")
        Else
            Converte(aLin)
            ValLinha(aLin)
            cChv := Upper(Vlr(aReg, "CODIGO")) + "|" + ChvItem(Vlr(aReg, "ITEM"))
            If aScan(aChv, {|x| x == cChv}) > 0
                aAdd(aLin[L_ERR], "código e item repetidos no próprio arquivo")
            Else
                aAdd(aChv, cChv)
            EndIf
            Repetido(aLin, aPlq, "PLAQUETA")
            Repetido(aLin, aSer, "NUM_SERIE")
        EndIf
        aAdd(aLinhas, aLin)
        LogLinha(aLin)
    Next nX

    // O Protheus continua a depreciar a partir do último cálculo. Se o acumulado
    // do arquivo for de outra data, os meses entre as duas datas se perdem.
    If aScan(aLinhas, {|x| ValType(Vlr(x[L_REG], "DEPR_ACUMULADA")) == "N" .And. Vlr(x[L_REG], "DEPR_ACUMULADA") > 0}) > 0 .And. dPosDep <> dUltDep
        GrvLog("ERRO  a depreciação acumulada do arquivo está posicionada em " + IIf(Empty(dPosDep), "data não informada", DToC(dPosDep)) + ;
               " e o último cálculo do Protheus é " + DToC(dUltDep) + ". As duas datas precisam ser iguais para gravar")
        lErrGer := .T.
    EndIf
Return Nil

//==============================================================================
/*/ Avisa quando a plaqueta ou o número de série se repete dentro do arquivo /*/
//==============================================================================
Static Function Repetido(aLin, aVistos, cCol)
    Local cVal := Upper(cValToChar(Vlr(aLin[L_REG], cCol)))
    Local nPos := 0

    If Len(cVal) > 0
        nPos := aScan(aVistos, {|x| x[1] == cVal})
        If nPos > 0
            aAdd(aLin[L_AVI], cCol + " " + cVal + " já aparece na linha " + cValToChar(aVistos[nPos][2]) + " do arquivo")
        Else
            aAdd(aVistos, {cVal, aLin[L_NUM]})
        EndIf
    EndIf
Return Nil

//==============================================================================
/*/ Converte números e datas e confere obrigatórios e tamanhos /*/
//==============================================================================
Static Function Converte(aLin)
    Local aReg := aLin[L_REG]
    Local xVal := Nil
    Local cTxt := ""
    Local nX   := 0

    For nX := 1 To Len(aLay)
        cTxt := aReg[nX]
        If Empty(cTxt)
            If aLay[nX][3]
                aAdd(aLin[L_ERR], aLay[nX][1] + " não informado")
            EndIf
            If aLay[nX][2] == "D"
                aReg[nX] := CToD("")
            EndIf
            Loop       // número em branco continua "" para ser diferente de zero
        EndIf
        Do Case
            Case aLay[nX][2] == "N"
                xVal := TxtNum(cTxt)
                If xVal == Nil
                    aAdd(aLin[L_ERR], aLay[nX][1] + " com número inválido: " + cTxt)
                    aReg[nX] := ""
                Else
                    aReg[nX] := xVal
                EndIf
            Case aLay[nX][2] == "D"
                xVal := TxtData(cTxt)
                If Empty(xVal)
                    aAdd(aLin[L_ERR], aLay[nX][1] + " com data inválida, use dd/mm/aaaa: " + cTxt)
                EndIf
                aReg[nX] := xVal
            OtherWise
                If "E+" $ Upper(cTxt) .And. !(aLay[nX][1] $ "DESCRICAO|DESC_COMPLETA")
                    aAdd(aLin[L_ERR], aLay[nX][1] + " foi convertido em número pelo Excel: " + cTxt + ". Formate a coluna como texto")
                ElseIf !Empty(aLay[nX][4]) .And. aLay[nX][1] <> "DESCRICAO" .And. Len(cTxt) > TamSX3(aLay[nX][4])[1]
                    aAdd(aLin[L_ERR], aLay[nX][1] + " tem " + cValToChar(Len(cTxt)) + " posições e o campo aceita " + cValToChar(TamSX3(aLay[nX][4])[1]))
                EndIf
        EndCase
    Next nX
Return Nil

//==============================================================================
/*/ Regras da linha. Só acumula mensagens: nada é gravado aqui /*/
//==============================================================================
Static Function ValLinha(aLin)
    Local aReg  := aLin[L_REG]
    Local aErr  := aLin[L_ERR]
    Local aAvi  := aLin[L_AVI]
    Local cItem := Vlr(aReg, "ITEM")
    Local cDesc := Vlr(aReg, "DESCRICAO")
    Local cNorm := Upper(Vlr(aReg, "NORMA_ANEEL"))
    Local cSN   := Upper(Vlr(aReg, "PERMITE_DUPLICADO"))
    Local dAqui := Vlr(aReg, "DT_AQUISICAO")
    Local nQtd  := Vlr(aReg, "QUANTIDADE")
    Local nVlr  := Vlr(aReg, "VALOR_ORIGINAL")
    Local nTam  := TamSX3("N1_DESCRIC")[1]

    // ---- identificação
    If Empty(cItem)
        cItem := StrZero(1, TamSX3("N1_ITEM")[1])
    ElseIf SoDig(cItem) .And. Len(cItem) < TamSX3("N1_ITEM")[1]
        cItem := PadL(cItem, TamSX3("N1_ITEM")[1], "0")
    EndIf
    Poe(aReg, "ITEM", cItem)
    Poe(aReg, "CODIGO", Upper(Vlr(aReg, "CODIGO")))

    // ---- descrição: a planilha ANEEL imprime a descrição completa
    If Empty(Vlr(aReg, "DESC_COMPLETA"))
        Poe(aReg, "DESC_COMPLETA", Left(cDesc, TamSX3("N1_XDESCP")[1]))
    EndIf
    If Len(cDesc) > nTam
        aAdd(aAvi, "DESCRICAO cortada em " + cValToChar(nTam) + " posições. O texto inteiro fica na descrição completa")
        Poe(aReg, "DESCRICAO", Left(cDesc, nTam))
    EndIf

    // ---- unidade: impressa na planilha ANEEL
    If !Empty(Vlr(aReg, "UNIDADE"))
        Poe(aReg, "UNIDADE", Upper(Vlr(aReg, "UNIDADE")))
        dbSelectArea("SAH")
        SAH->(dbSetOrder(1))
        If !SAH->(dbSeek(xFilial("SAH") + PadR(Vlr(aReg, "UNIDADE"), TamSX3("AH_UNIMED")[1])))
            aAdd(aErr, "UNIDADE " + Vlr(aReg, "UNIDADE") + " não existe no cadastro de unidades de medida")
        EndIf
    EndIf

    // ---- valores
    If ValType(nQtd) == "N" .And. nQtd <= 0
        aAdd(aErr, "QUANTIDADE precisa ser maior que zero")
    EndIf
    If ValType(nVlr) == "N"
        nVlr := Round(nVlr, 2)
        Poe(aReg, "VALOR_ORIGINAL", nVlr)
        If nVlr <= 0
            aAdd(aErr, "VALOR_ORIGINAL precisa ser maior que zero")
        EndIf
    EndIf

    // ---- data de aquisição: mesmas travas da ATFA012
    If !Empty(dAqui)
        If dAqui > dDataBase
            aAdd(aErr, "DT_AQUISICAO maior que a data base do sistema")
        EndIf
        If !Empty(dBloqMov) .And. dAqui <= dBloqMov
            aAdd(aErr, "DT_AQUISICAO até a data de bloqueio de movimentação (MV_ATFBLQM = " + DToC(dBloqMov) + ")")
        EndIf
        If !CtbValiDt(, dAqui, .F.,,, {"ATF001"},)
            aAdd(aErr, "calendário contábil bloqueado ou inexistente em " + DToC(dAqui) + ". A rotina padrão recusaria o bem")
        EndIf
        If cMoeAtf <> "1" .And. RecMoeda(dAqui, Val(cMoeAtf)) == 0
            aAdd(aErr, "sem cotação da moeda " + cMoeAtf + " (MV_ATFMOED) em " + DToC(dAqui))
        EndIf
    EndIf

    ValGrupo(aLin)
    ValDepr(aLin)

    // ---- campos ANEEL
    If !Empty(cNorm) .And. !(cNorm $ "S|N")
        aAdd(aErr, "NORMA_ANEEL aceita S ou N")
    ElseIf cNorm == "S"
        ValAneel(aLin)
    ElseIf cNorm == "N" .And. (!Empty(Vlr(aReg, "ODI")) .Or. !Empty(Vlr(aReg, "TUC")))
        aAdd(aAvi, "NORMA_ANEEL = N: os códigos ANEEL da linha não serão gravados")
    EndIf
    Poe(aReg, "NORMA_ANEEL", cNorm)

    // ---- cadastros opcionais
    If !Empty(Vlr(aReg, "FORNECEDOR"))
        dbSelectArea("SA2")
        SA2->(dbSetOrder(1))
        If Empty(Vlr(aReg, "LOJA"))
            aAdd(aErr, "informe a LOJA do fornecedor")
        ElseIf !SA2->(dbSeek(xFilial("SA2") + PadR(Vlr(aReg, "FORNECEDOR"), TamSX3("A2_COD")[1]) + PadR(Vlr(aReg, "LOJA"), TamSX3("A2_LOJA")[1])))
            aAdd(aErr, "fornecedor " + Vlr(aReg, "FORNECEDOR") + "/" + Vlr(aReg, "LOJA") + " não cadastrado")
        EndIf
    EndIf
    If !Empty(Vlr(aReg, "LOCAL"))
        dbSelectArea("SNL")
        SNL->(dbSetOrder(1))
        If !SNL->(dbSeek(xFilial("SNL") + PadR(Vlr(aReg, "LOCAL"), TamSX3("N1_LOCAL")[1])))
            aAdd(aErr, "LOCAL " + Vlr(aReg, "LOCAL") + " não cadastrado")
        ElseIf SNL->NL_BLOQ == "1"
            aAdd(aErr, "LOCAL " + Vlr(aReg, "LOCAL") + " bloqueado: o bem entraria bloqueado e fora da planilha")
        EndIf
    EndIf

    If !Empty(cSN) .And. !(cSN $ "S|N")
        aAdd(aErr, "PERMITE_DUPLICADO aceita S ou N")
    EndIf
    ValExiste(aLin, cSN == "S")
Return Nil

//==============================================================================
/*/ Grupo de bens, conta contábil, centro de custo e taxas /*/
//==============================================================================
Static Function ValGrupo(aLin)
    Local aReg  := aLin[L_REG]
    Local aErr  := aLin[L_ERR]
    Local aAvi  := aLin[L_AVI]
    Local cGrp  := Vlr(aReg, "GRUPO")
    Local cCta  := StrTran(StrTran(Vlr(aReg, "CONTA"), ".", ""), "-", "")
    Local cCC   := Vlr(aReg, "CCUSTO")
    Local cTxt  := ""
    Local nTam  := TamSX3("NG_GRUPO")[1]
    Local nTxA  := Vlr(aReg, "TAXA_DEPR")
    Local nTxG  := 0
    Local nTx   := 0
    Local nX    := 0
    Local lFNG  := .F.

    dbSelectArea("SNG")
    SNG->(dbSetOrder(1))

    If Empty(cGrp)
        cGrp := GrpTipo(aReg, aErr)
        If Empty(cGrp)
            Return Nil
        EndIf
        aAdd(aAvi, "grupo " + cGrp + " achado pelo tipo de bem ANEEL")
    ElseIf SoDig(cGrp) .And. Len(cGrp) < nTam .And. !SNG->(dbSeek(xFilial("SNG") + PadR(cGrp, nTam)))
        cGrp := PadL(cGrp, nTam, "0")
    EndIf
    If !SNG->(dbSeek(xFilial("SNG") + PadR(cGrp, nTam)))
        aAdd(aErr, "GRUPO " + cGrp + " não cadastrado")
        Return Nil
    EndIf
    Poe(aReg, "GRUPO", cGrp)
    If SNG->(FieldPos("NG_DTBLOQ")) > 0 .And. !Empty(SNG->NG_DTBLOQ) .And. SNG->NG_DTBLOQ <= dDataBase
        aAdd(aErr, "GRUPO " + cGrp + " bloqueado")
    EndIf

    // ---- contas e entidades: vêm do grupo. A CONTA do arquivo serve só para conferir
    dbSelectArea("FNG")
    FNG->(dbSetOrder(1))
    lFNG := FNG->(dbSeek(xFilial("FNG") + PadR(cGrp, nTam) + "01"))
    aLin[L_ENTID] := EntGrupo(lFNG, cCC)
    aLin[L_CONTA] := CtaGrupo(lFNG, "FNG_CCONTA", "NG_CCONTAB")
    If Empty(aLin[L_CONTA])
        aAdd(aErr, "o GRUPO " + cGrp + " não tem conta contábil do bem")
    ElseIf !Empty(cCta) .And. Left(aLin[L_CONTA], Len(cCta)) <> cCta
        aAdd(aErr, "a CONTA " + cCta + " não corresponde à conta do grupo " + cGrp + ", que é " + aLin[L_CONTA])
    EndIf

    // ---- centro de custo: só completa o que o grupo deixa em branco
    If !Empty(cCC)
        dbSelectArea("CTT")
        CTT->(dbSetOrder(1))
        If !CTT->(dbSeek(xFilial("CTT") + PadR(cCC, TamSX3("CTT_CUSTO")[1])))
            aAdd(aErr, "CCUSTO " + cCC + " não cadastrado")
        ElseIf CTT->CTT_CLASSE == "1" .Or. CTT->CTT_BLOQ == "1"
            aAdd(aErr, "CCUSTO " + cCC + " sintético ou bloqueado")
        EndIf
        // Mesmo critério para os quatro centros de custo que o CCUSTO preenche
        For nX := 1 To Len(aLin[L_ENTID])
            If aLin[L_ENTID][nX][1] $ "N3_CUSTBEM|N3_CCUSTO|N3_CCDESP|N3_CCCDEP" .And. !(AllTrim(aLin[L_ENTID][nX][2]) == cCC)
                aAdd(aErr, "o grupo " + cGrp + " já tem o centro de custo " + AllTrim(aLin[L_ENTID][nX][2]) + " (" + aLin[L_ENTID][nX][1] + "), diferente do CCUSTO " + cCC)
            EndIf
        Next nX
    EndIf

    // ---- taxa: arquivo, depois item do grupo (FNG), depois grupo (SNG)
    For nX := 1 To 5
        nTx := 0
        If lFNG
            nTx := CpoNum("FNG", "FNG_TXDEP" + Str(nX, 1))
        EndIf
        If nTx == 0
            nTx := CpoNum("SNG", "NG_TXDEPR" + Str(nX, 1))
        EndIf
        If nX == 1
            nTxG := nTx
        EndIf
        aLin[L_TAXAS][nX] := IIf(ValType(nTxA) == "N", nTxA, IIf(nTx > 0, nTx, nTxG))
    Next nX
    If ValType(nTxA) == "N"
        If nTxA > 100
            aAdd(aErr, "TAXA_DEPR maior que 100% ao ano")
        ElseIf nTxG <> nTxA
            aAdd(aAvi, "TAXA_DEPR do arquivo (" + AllTrim(Str(nTxA, 9, 4)) + ") diferente da taxa do grupo (" + AllTrim(Str(nTxG, 9, 4)) + "). Vale a do arquivo")
        EndIf
    ElseIf nTxG == 0
        aAdd(aErr, "sem taxa de depreciação no arquivo e no grupo " + cGrp + ". Se o bem não deprecia, informe TAXA_DEPR = 0")
    EndIf
    If aLin[L_TAXAS][1] > 0 .And. (Empty(CtaGrupo(lFNG, "FNG_CDEPRE", "NG_CDEPREC")) .Or. Empty(CtaGrupo(lFNG, "FNG_CCDEPR", "NG_CCDEPR")))
        aAdd(aAvi, "o grupo " + cGrp + " não tem conta de despesa ou de depreciação acumulada")
    EndIf

    // ---- outros tipos de ativo do grupo não são gerados
    If lFNG
        While !FNG->(Eof()) .And. FNG->FNG_FILIAL == xFilial("FNG") .And. AllTrim(FNG->FNG_GRUPO) == cGrp
            If FNG->FNG_TIPO <> "01" .And. !(FNG->FNG_TIPO $ cTxt)
                cTxt += FNG->FNG_TIPO + " "
            EndIf
            FNG->(dbSkip())
        EndDo
    EndIf
    If !Empty(cTxt)
        aAdd(aAvi, "o grupo " + cGrp + " também tem o(s) tipo(s) " + AllTrim(cTxt) + ". A importação grava só o tipo 01")
    EndIf
Return Nil

//==============================================================================
/*/ Conta do grupo: a do item do grupo (FNG, tipo 01) vale antes da do grupo (SNG),
    como na ATFA012. As duas tabelas já estão posicionadas. /*/
//==============================================================================
Static Function CtaGrupo(lFNG, cCpoFNG, cCpoSNG)
    Local cRet := ""

    If lFNG
        cRet := CpoTxt("FNG", cCpoFNG)
    EndIf
    If Empty(cRet)
        cRet := CpoTxt("SNG", cCpoSNG)
    EndIf
Return cRet

//==============================================================================
/*/ Contas, centros de custo, itens e classes que o grupo define para o saldo do
    bem. A ATFA012 não os busca no grupo quando é chamada por ExecAuto, então vão
    explícitos. O CCUSTO do arquivo só completa o que o grupo deixa em branco. /*/
//==============================================================================
Static Function EntGrupo(lFNG, cCC)
    Local aRet := {}
    Local aCta := {{"CDEPREC", "FNG_CDEPRE"}, {"CCDEPR", "FNG_CCDEPR"}, {"CDESP", "FNG_CDESP"}, {"CCORREC", "FNG_CCORRE"}}
    Local aEnt := {"CUSTBEM", "CCUSTO", "CCDESP", "CCCDEP", "CCCDES", "CCCORR", ;
                   "SUBCTA", "SUBCCON", "SUBCDEP", "SUBCCDE", "SUBCDES", "SUBCCOR", ;
                   "CLVL", "CLVLCON", "CLVLDEP", "CLVLCDE", "CLVLDES", "CLVLCOR"}
    Local cVal := ""
    Local nX   := 0

    dbSelectArea("SN3")
    For nX := 1 To Len(aCta)
        cVal := CtaGrupo(lFNG, aCta[nX][2], "NG_" + aCta[nX][1])
        If !Empty(cVal) .And. SN3->(FieldPos("N3_" + aCta[nX][1])) > 0
            aAdd(aRet, {"N3_" + aCta[nX][1], cVal})
        EndIf
    Next nX
    For nX := 1 To Len(aEnt)
        cVal := CpoTxt("SNG", "NG_" + aEnt[nX])
        If Empty(cVal) .And. nX <= 4
            cVal := cCC
        EndIf
        If !Empty(cVal) .And. SN3->(FieldPos("N3_" + aEnt[nX])) > 0
            aAdd(aRet, {"N3_" + aEnt[nX], cVal})
        EndIf
    Next nX
Return aRet

//==============================================================================
/*/ Acha o grupo pelo tipo de bem ANEEL (TUC + A1). Precisa ser um só /*/
//==============================================================================
Static Function GrpTipo(aReg, aErr)
    Local cTuc := Upper(Vlr(aReg, "TUC"))
    Local cTB  := ""
    Local cRet := ""
    Local cTmp := ""
    Local cQry := ""
    Local nQtd := 0

    If Empty(Vlr(aReg, "TUC")) .Or. Empty(Vlr(aReg, "A1")) .Or. SNG->(FieldPos("NG_XCODTB")) == 0
        aAdd(aErr, "GRUPO não informado")
        Return ""
    EndIf
    // O TUC sem os zeros à esquerda não acharia o grupo
    If !Empty(AchaCod(aCads[4], cTuc))
        cTuc := AchaCod(aCads[4], cTuc)
    EndIf
    cTB := cTuc + PadL(Upper(Vlr(aReg, "A1")), 2, "0")
    If "'" $ cTB
        aAdd(aErr, "TUC ou A1 inválido")
        Return ""
    EndIf
    cQry := "SELECT NG_GRUPO GRUPO FROM " + RetSqlName("SNG")
    cQry += " WHERE NG_FILIAL = '" + xFilial("SNG") + "' AND NG_XCODTB = '" + cTB + "' AND D_E_L_E_T_ = ' '"
    cTmp := AbreQry(cQry)
    If !Empty(cTmp)
        While !(cTmp)->(Eof())
            nQtd++
            cRet := AllTrim((cTmp)->GRUPO)
            (cTmp)->(dbSkip())
        EndDo
        (cTmp)->(dbCloseArea())
    EndIf
    If nQtd <> 1
        aAdd(aErr, "GRUPO não informado e " + IIf(nQtd == 0, "nenhum grupo tem", "há mais de um grupo com") + " o tipo de bem ANEEL " + cTB)
        cRet := ""
    EndIf
    dbSelectArea("SNG")
    SNG->(dbSetOrder(1))
Return cRet

//==============================================================================
/*/ Início, fim e depreciação acumulada /*/
//==============================================================================
Static Function ValDepr(aLin)
    Local aReg := aLin[L_REG]
    Local aErr := aLin[L_ERR]
    Local aAvi := aLin[L_AVI]
    Local nTx  := aLin[L_TAXAS][1]
    Local nVlr := Vlr(aReg, "VALOR_ORIGINAL")
    Local nAcu := Vlr(aReg, "DEPR_ACUMULADA")
    Local dAqu := Vlr(aReg, "DT_AQUISICAO")
    Local dIni := Vlr(aReg, "DT_INI_DEPR")
    Local dFim := Vlr(aReg, "DT_FIM_DEPR")
    Local nCot := 0
    Local nMes := 0
    Local nEsp := 0

    If ValType(nVlr) <> "N" .Or. ValType(nAcu) <> "N" .Or. Empty(dAqu)
        Return Nil      // o campo já foi recusado
    EndIf
    nAcu := Round(nAcu, 2)
    Poe(aReg, "DEPR_ACUMULADA", nAcu)

    If nAcu > nVlr
        aAdd(aErr, "DEPR_ACUMULADA maior que o valor original")
    EndIf
    If Empty(dIni)
        If nTx > 0
            aAdd(aErr, "DT_INI_DEPR não informada para bem que deprecia")
            Return Nil
        EndIf
        dIni := dAqu
        Poe(aReg, "DT_INI_DEPR", dIni)
    EndIf
    If dIni < dAqu
        aAdd(aErr, "DT_INI_DEPR anterior à aquisição")
    EndIf
    If nTx == 0 .And. nAcu > 0
        aAdd(aErr, "bem com taxa zero e depreciação acumulada")
    EndIf

    // Mesmas travas da ATFA012 para bem anterior ao último cálculo
    If cTipDep == "2" .And. dIni < dUltDep
        aAdd(aErr, "com MV_TIPDEPR = 2, a rotina padrão não aceita início anterior ao último cálculo (" + DToC(dUltDep) + ")")
    EndIf
    If nTx > 0 .And. nAcu == 0 .And. dIni <= dUltDep .And. !lZeraDep
        aAdd(aErr, "início em " + DToC(dIni) + ", até o último cálculo (" + DToC(dUltDep) + "): informe a DEPR_ACUMULADA")
    EndIf
    If nAcu > 0 .And. dIni > dUltDep
        aAdd(aErr, "há DEPR_ACUMULADA, mas a depreciação só começa depois do último cálculo")
    EndIf

    If !Empty(dFim)
        If nAcu < nVlr
            aAdd(aErr, "DT_FIM_DEPR só pode ser informada para bem totalmente depreciado")
        ElseIf dFim < dIni .Or. dFim > dUltDep
            aAdd(aErr, "DT_FIM_DEPR fora do período entre o início e o último cálculo")
        EndIf
    ElseIf nTx > 0 .And. nAcu == nVlr
        aAdd(aAvi, "bem totalmente depreciado sem DT_FIM_DEPR")
    EndIf

    // Compara com o cálculo linear. É só um aviso: não altera o valor informado
    If nTx > 0 .And. nAcu > 0 .And. dIni <= dUltDep
        nCot := nVlr * nTx / 1200
        nMes := (Year(dUltDep) - Year(dIni)) * 12 + Month(dUltDep) - Month(dIni) + 1
        nEsp := Round(Min(nCot * nMes, nVlr), 2)
        If Abs(nEsp - nAcu) > (nCot * 2)
            aAdd(aAvi, "DEPR_ACUMULADA de " + AllTrim(Str(nAcu, 16, 2)) + ". Pela taxa, seriam cerca de " + AllTrim(Str(nEsp, 16, 2)) + " em " + cValToChar(nMes) + " meses")
        EndIf
    EndIf
Return Nil

//==============================================================================
/*/ Códigos ANEEL: ODI, TI, CM e TUC precisam existir nos cadastros /*/
//==============================================================================
Static Function ValAneel(aLin)
    Local aReg := aLin[L_REG]
    Local aErr := aLin[L_ERR]
    Local aAvi := aLin[L_AVI]
    Local aCpo := {"ODI", "TI", "CM", "TUC"}
    Local cCod := ""
    Local cAch := ""
    Local nX   := 0

    For nX := 1 To Len(aCpo)
        cCod := Upper(Vlr(aReg, aCpo[nX]))
        If Empty(cCod)
            aAdd(aErr, aCpo[nX] + " não informado para bem na norma ANEEL")
        Else
            cAch := AchaCod(aCads[nX], cCod)
            If Empty(cAch)
                aAdd(aErr, aCpo[nX] + " " + cCod + " não cadastrado")
            Else
                Poe(aReg, aCpo[nX], cAch)
            EndIf
        EndIf
    Next nX

    cCod := Vlr(aReg, "A1")
    If Empty(cCod)
        aAdd(aErr, "A1 não informado para bem na norma ANEEL")
    ElseIf Len(cCod) > 2
        aAdd(aErr, "A1 " + cCod + " com mais de 2 posições")
    ElseIf SoDig(cCod)
        Poe(aReg, "A1", PadL(cCod, 2, "0"))
    EndIf
    If Empty(Vlr(aReg, "UNIDADE"))
        aAdd(aErr, "UNIDADE não informada para bem na norma ANEEL: a coluna sairia em branco na planilha")
    EndIf

    // O grupo já está posicionado pela ValGrupo
    If !Empty(Vlr(aReg, "GRUPO")) .And. AllTrim(SNG->NG_GRUPO) == Vlr(aReg, "GRUPO") .And. SNG->(FieldPos("NG_XTUC")) > 0
        If !Empty(SNG->NG_XTUC) .And. !(AllTrim(SNG->NG_XTUC) == Vlr(aReg, "TUC"))
            aAdd(aAvi, "TUC " + Vlr(aReg, "TUC") + " diferente do TUC do grupo (" + AllTrim(SNG->NG_XTUC) + ")")
        EndIf
    EndIf
Return Nil

//==============================================================================
/*/ Bem que já existe: mesmo código e item recusa sempre. Mesma plaqueta, mesmo
    número de série ou mesma data e valor recusa, salvo PERMITE_DUPLICADO = S.
    Bens do mesmo lote não contam como duplicidade provável. /*/
//==============================================================================
Static Function ValExiste(aLin, lPermite)
    Local aReg := aLin[L_REG]
    Local cCod := Vlr(aReg, "CODIGO")
    Local cItm := ChvItem(Vlr(aReg, "ITEM"))
    Local cPla := Upper(Vlr(aReg, "PLAQUETA"))
    Local cSer := Upper(Vlr(aReg, "NUM_SERIE"))
    Local dAqu := Vlr(aReg, "DT_AQUISICAO")
    Local nVlr := Vlr(aReg, "VALOR_ORIGINAL")
    Local cMot := ""
    Local nPos := 0

    nPos := aScan(aBens, {|x| x[B_BASE] == cCod .And. ChvItem(x[B_ITEM]) == cItm})
    If nPos > 0
        aAdd(aLin[L_ERR], "o bem " + cCod + "/" + aBens[nPos][B_ITEM] + " já existe" + aBens[nPos][B_STAT])
        Return Nil
    EndIf

    If !Empty(cPla)
        nPos := aScan(aBens, {|x| x[B_CHAPA] == cPla .And. !(x[B_LOTE] == cLote)})
        cMot := "mesma plaqueta"
    EndIf
    If nPos == 0 .And. Len(cSer) > 3
        nPos := aScan(aBens, {|x| x[B_SERIE] == cSer .And. !(x[B_LOTE] == cLote)})
        cMot := "mesmo número de série"
    EndIf
    If nPos == 0 .And. ValType(nVlr) == "N" .And. !Empty(dAqu)
        nPos := aScan(aBens, {|x| x[B_DATA] == DToS(dAqu) .And. x[B_VALOR] == nVlr .And. !(x[B_LOTE] == cLote)})
        cMot := "mesma data e valor"
    EndIf
    If nPos > 0
        cMot := "possível duplicidade com o bem " + aBens[nPos][B_BASE] + "/" + aBens[nPos][B_ITEM] + aBens[nPos][B_STAT] + ": " + cMot
        If lPermite
            aAdd(aLin[L_AVI], cMot + ". Aceito por PERMITE_DUPLICADO = S")
        Else
            aAdd(aLin[L_ERR], cMot + ". Se for outro bem, informe PERMITE_DUPLICADO = S")
        EndIf
    EndIf
Return Nil

//==============================================================================
/*/ Carrega os cadastros ANEEL e os bens da filial /*/
//==============================================================================
Static Function LeCads()
    Local aAls := {"ZZD", "ZZ3", "ZZ4", "ZZ5"}      // mesma ordem da ValAneel: ODI, TI, CM, TUC
    Local aCod := {}
    Local cQry := ""
    Local cTmp := ""
    Local cSta := ""
    Local nX   := 0

    oProcess:SetRegua2(5)
    For nX := 1 To Len(aAls)
        Item("Cadastro " + aAls[nX] + "...")
        aCod := {}
        cQry := "SELECT " + aAls[nX] + "_COD CODIGO FROM " + RetSqlName(aAls[nX])
        cQry += " WHERE " + aAls[nX] + "_FILIAL = '" + xFilial(aAls[nX]) + "' AND D_E_L_E_T_ = ' '"
        cTmp := AbreQry(cQry)
        If Empty(cTmp)
            Return .F.
        EndIf
        While !(cTmp)->(Eof())
            aAdd(aCod, Upper(AllTrim((cTmp)->CODIGO)))
            (cTmp)->(dbSkip())
        EndDo
        (cTmp)->(dbCloseArea())
        aAdd(aCads, aCod)
    Next nX

    Item("Bens da filial " + cFilAnt + "...")
    cQry := "SELECT N1_CBASE, N1_ITEM, N1_CHAPA, N1_XSERIE, N1_AQUISIC, N1_XLOTE, N1_STATUS, N1_VLAQUIS, N3_VORIG1"
    cQry += " FROM " + RetSqlName("SN1") + " SN1 LEFT JOIN " + RetSqlName("SN3") + " SN3"
    cQry += " ON N3_FILIAL = N1_FILIAL AND N3_CBASE = N1_CBASE AND N3_ITEM = N1_ITEM AND SN3.D_E_L_E_T_ = ' '"
    cQry += " WHERE N1_FILIAL = '" + xFilial("SN1") + "' AND SN1.D_E_L_E_T_ = ' '"
    cTmp := AbreQry(cQry)
    If Empty(cTmp)
        Return .F.
    EndIf
    While !(cTmp)->(Eof())
        cSta := IIf((cTmp)->N1_STATUS == "0", " (a classificar)", "")
        aAdd(aBens, {Upper(AllTrim((cTmp)->N1_CBASE)), AllTrim((cTmp)->N1_ITEM), Upper(AllTrim((cTmp)->N1_CHAPA)), ;
                     Upper(AllTrim((cTmp)->N1_XSERIE)), (cTmp)->N1_AQUISIC, ;
                     Round(IIf((cTmp)->N3_VORIG1 > 0, (cTmp)->N3_VORIG1, (cTmp)->N1_VLAQUIS), 2), AllTrim((cTmp)->N1_XLOTE), cSta})
        (cTmp)->(dbSkip())
    EndDo
    (cTmp)->(dbCloseArea())
    GrvLog("Bens que já existem na filial: " + cValToChar(Len(aBens)) + " (contados por saldo)")
    GrvLog("")
Return .T.

//==============================================================================
/*/ Inclui os bens sem erro, um por transação /*/
//==============================================================================
Static Function Gravar(lEnd, nMax, nBons)
    Local nX   := 0
    Local nOk  := 0
    Local nErr := 0
    Local cErr := ""
    Local aReg := {}
    Local cBem := ""

    GrvLog("")
    GrvLog(Replicate("=", 90))
    GrvLog("GRAVAÇÃO")
    oProcess:SetRegua1(1)
    Etapa("Incluindo os bens pela rotina padrão...")
    oProcess:SetRegua2(nBons)

    For nX := 1 To Len(aLinhas)
        If lEnd
            GrvLog("Gravação interrompida pelo usuário. Os bens já incluídos ficam gravados")
            Exit
        EndIf
        If nMax > 0 .And. (nOk + nErr) >= nMax
            GrvLog("Parou no máximo pedido: " + cValToChar(nMax))
            Exit
        EndIf
        If !Empty(aLinhas[nX][L_ERR])
            Loop
        EndIf
        aReg := aLinhas[nX][L_REG]
        cBem := Vlr(aReg, "CODIGO") + "/" + Vlr(aReg, "ITEM")
        Item("Bem " + cBem + " (" + cValToChar(nOk + nErr + 1) + "/" + cValToChar(nBons) + ")")
        cErr := GravaBem(aLinhas[nX])
        If Empty(cErr)
            nOk++
            GrvLog("NEW   linha " + StrZero(aLinhas[nX][L_NUM], 5) + "  bem " + cBem + " incluído")
        Else
            nErr++
            GrvLog("ERRO  linha " + StrZero(aLinhas[nX][L_NUM], 5) + "  bem " + cBem + " não foi incluído: " + cErr)
        EndIf
    Next nX
    GrvLog("")
    GrvLog("Resultado: " + cValToChar(nOk) + " bem(ns) incluído(s), " + cValToChar(nErr) + " recusado(s) pela rotina padrão ou pela conferência.")
Return Nil

//==============================================================================
/*/ Inclui um bem pela ATFA012. Retorna "" ou a mensagem de erro /*/
//==============================================================================
Static Function GravaBem(aLin)
    Local aReg   := aLin[L_REG]
    Local aCab   := {}
    Local aIt    := {}
    Local aPrm   := {}
    Local aX     := {}
    Local cErr   := ""
    Local lAneel := Vlr(aReg, "NORMA_ANEEL") == "S"
    Local nX     := 0

    Private lMsErroAuto    := .F.
    Private lMsHelpAuto    := .T.
    Private lAutoErrNoFile := .T.

    // Campos ANEEL, na ordem do layout. N1_XR674 vem antes porque libera os demais
    aAdd(aX, {"N1_XR674", Vlr(aReg, "NORMA_ANEEL")})
    If lAneel
        aAdd(aX, {"N1_XCODTB", Vlr(aReg, "TUC") + Vlr(aReg, "A1")})
    EndIf
    For nX := 1 To Len(aLay)
        If Left(aLay[nX][4], 4) == "N1_X" .And. aLay[nX][4] <> "N1_XR674" .And. !Empty(aReg[nX])
            If lAneel .Or. !aLay[nX][5]
                aAdd(aX, {aLay[nX][4], aReg[nX]})
            EndIf
        EndIf
    Next nX
    aAdd(aX, {"N1_XLOTE", cLote})

    // ---- cabeçalho (SN1)
    aAdd(aCab, {"N1_CBASE"  , PadR(Vlr(aReg, "CODIGO"), TamSX3("N1_CBASE")[1]), Nil})
    aAdd(aCab, {"N1_ITEM"   , PadR(Vlr(aReg, "ITEM"), TamSX3("N1_ITEM")[1]), Nil})
    aAdd(aCab, {"N1_GRUPO"  , PadR(Vlr(aReg, "GRUPO"), TamSX3("N1_GRUPO")[1]), Nil})
    aAdd(aCab, {"N1_PATRIM" , "N", Nil})
    aAdd(aCab, {"N1_AQUISIC", Vlr(aReg, "DT_AQUISICAO"), Nil})
    aAdd(aCab, {"N1_DESCRIC", Vlr(aReg, "DESCRICAO"), Nil})
    aAdd(aCab, {"N1_QUANTD" , Vlr(aReg, "QUANTIDADE"), Nil})
    aAdd(aCab, {"N1_STATUS" , "1", Nil})
    For nX := 1 To Len(aLay)
        If aLay[nX][4] $ "N1_CHAPA|N1_FORNEC|N1_LOJA|N1_NFISCAL|N1_NSERIE|N1_LOCAL" .And. !Empty(aLay[nX][4]) .And. !Empty(aReg[nX])
            aAdd(aCab, {aLay[nX][4], PadR(aReg[nX], TamSX3(aLay[nX][4])[1]), Nil})
        EndIf
    Next nX
    For nX := 1 To Len(aX)
        aAdd(aCab, {aX[nX][1], PadR(aX[nX][2], TamSX3(aX[nX][1])[1]), Nil})
    Next nX

    // ---- saldo (SN3), com as contas, custos, itens e classes do grupo
    aAdd(aIt, {"N3_TIPO"   , "01", Nil})
    aAdd(aIt, {"N3_HISTOR" , PadR(Vlr(aReg, "DESCRICAO"), TamSX3("N3_HISTOR")[1]), Nil})
    aAdd(aIt, {"N3_TPSALDO", "1", Nil})
    aAdd(aIt, {"N3_TPDEPR" , "1", Nil})
    aAdd(aIt, {"N3_CCONTAB", PadR(aLin[L_CONTA], TamSX3("N3_CCONTAB")[1]), Nil})
    For nX := 1 To Len(aLin[L_ENTID])
        aAdd(aIt, {aLin[L_ENTID][nX][1], PadR(aLin[L_ENTID][nX][2], TamSX3(aLin[L_ENTID][nX][1])[1]), Nil})
    Next nX
    aAdd(aIt, {"N3_AQUISIC", Vlr(aReg, "DT_AQUISICAO"), Nil})
    aAdd(aIt, {"N3_DINDEPR", Vlr(aReg, "DT_INI_DEPR"), Nil})
    aAdd(aIt, {"N3_VORIG1" , Vlr(aReg, "VALOR_ORIGINAL"), Nil})      // as outras moedas são convertidas pela ATFA012
    For nX := 1 To 5
        aAdd(aIt, {"N3_TXDEPR" + Str(nX, 1), aLin[L_TAXAS][nX], Nil})
    Next nX
    aAdd(aIt, {"N3_VRDACM1", Vlr(aReg, "DEPR_ACUMULADA"), Nil})

    // Perguntas AFA012: não mostra lançamento, permite repetir chapa, não contabiliza on-line
    aAdd(aPrm, {"MV_PAR01", 2})
    aAdd(aPrm, {"MV_PAR02", 1})
    aAdd(aPrm, {"MV_PAR03", 2})
    aAdd(aPrm, {"MV_PAR04", 2})
    aAdd(aPrm, {"MV_PAR05", 2})
    aAdd(aPrm, {"MV_PAR06", 2})

    dbSelectArea("SNG")
    SNG->(dbSetOrder(1))
    dbSelectArea("SN3")
    SN3->(dbSetOrder(1))
    dbSelectArea("SN1")
    SN1->(dbSetOrder(1))

    // O arquivo foi validado minutos atrás: outra pessoa pode ter criado o bem
    If SN1->(dbSeek(xFilial("SN1") + aCab[1][2] + aCab[2][2]))
        Return "o bem foi criado por outra pessoa durante o processamento"
    EndIf

    Begin Transaction
        MSExecAuto({|a, b, c, d| ATFA012(a, b, c, d)}, aCab, {aIt}, 3, aPrm)
        If lMsErroAuto
            cErr := ErroAuto()
        Else
            cErr := Confere(aLin, aX, aCab, aIt)
        EndIf
        If !Empty(cErr)
            DisarmTransaction()
        EndIf
    End Transaction
    MsUnlockAll()
Return cErr

//==============================================================================
/*/ Relê o bem. Diferença em valor, taxa, data, conta, custo, item ou classe
    devolve erro (e a inclusão é desfeita). Nos demais campos enviados, a diferença
    vira aviso. Campo ANEEL que a rotina padrão não aceitou por estar fechado é
    completado aqui: são campos da customização, sem outro efeito. /*/
//==============================================================================
Static Function Confere(aLin, aX, aCab, aIt)
    Local aReg  := aLin[L_REG]
    Local cBase := aCab[1][2]
    Local cItem := aCab[2][2]
    Local cAvi  := ""
    Local cErr := ""
    Local cVal := ""
    Local nPos := 0
    Local nX   := 0

    dbSelectArea("SN1")
    SN1->(dbSetOrder(1))
    If !SN1->(dbSeek(xFilial("SN1") + cBase + cItem))
        Return "a rotina padrão terminou sem erro, mas o bem não foi encontrado"
    EndIf
    dbSelectArea("SN3")
    SN3->(dbSetOrder(1))
    If !SN3->(dbSeek(xFilial("SN3") + cBase + cItem + "01"))
        Return "a rotina padrão não gerou o saldo do bem (SN3)"
    EndIf

    cErr += Difere("quantidade", SN1->N1_QUANTD, Round(Vlr(aReg, "QUANTIDADE"), TamSX3("N1_QUANTD")[2]))
    cErr += Difere("grupo", AllTrim(SN1->N1_GRUPO), Vlr(aReg, "GRUPO"))
    cErr += Difere("aquisição", SN1->N1_AQUISIC, Vlr(aReg, "DT_AQUISICAO"))
    cErr += Difere("status", SN1->N1_STATUS, "1")
    cErr += Difere("valor original", SN3->N3_VORIG1, Vlr(aReg, "VALOR_ORIGINAL"))
    cErr += Difere("depreciação acumulada", SN3->N3_VRDACM1, Vlr(aReg, "DEPR_ACUMULADA"))
    cErr += Difere("taxa", SN3->N3_TXDEPR1, Round(aLin[L_TAXAS][1], TamSX3("N3_TXDEPR1")[2]))
    cErr += Difere("início da depreciação", SN3->N3_DINDEPR, Vlr(aReg, "DT_INI_DEPR"))
    cErr += Difere("data do saldo", SN3->N3_AQUISIC, Vlr(aReg, "DT_AQUISICAO"))
    cErr += Difere("conta", AllTrim(SN3->N3_CCONTAB), aLin[L_CONTA])
    For nX := 1 To Len(aLin[L_ENTID])
        cErr += Difere(aLin[L_ENTID][nX][1], AllTrim(SN3->(FieldGet(FieldPos(aLin[L_ENTID][nX][1])))), aLin[L_ENTID][nX][2])
    Next nX
    If !Empty(cErr)
        Return "a rotina padrão gravou dados diferentes do arquivo e a inclusão foi desfeita: " + cErr
    EndIf

    // Campos sem efeito em valor: só avisa. Os N1_X* são completados logo abaixo
    For nX := 1 To Len(aCab)
        nPos := SN1->(FieldPos(aCab[nX][1]))
        If nPos > 0 .And. Left(aCab[nX][1], 4) <> "N1_X" .And. ValType(aCab[nX][2]) == "C"
            cAvi += Difere(aCab[nX][1], AllTrim(SN1->(FieldGet(nPos))), AllTrim(aCab[nX][2]))
        EndIf
    Next nX
    For nX := 1 To Len(aIt)
        If aIt[nX][1] $ "N3_HISTOR|N3_TPSALDO|N3_TPDEPR"
            cAvi += Difere(aIt[nX][1], AllTrim(SN3->(FieldGet(FieldPos(aIt[nX][1])))), AllTrim(aIt[nX][2]))
        EndIf
    Next nX
    If !Empty(cAvi)
        GrvLog("AVISO linha " + StrZero(aLin[L_NUM], 5) + "  o bem foi gravado com diferença em campo sem efeito em valor: " + cAvi)
    EndIf

    If !RecLock("SN1", .F.)
        Return "não foi possível gravar os campos ANEEL"
    EndIf
    For nX := 1 To Len(aX)
        nPos := SN1->(FieldPos(aX[nX][1]))
        cVal := PadR(aX[nX][2], TamSX3(aX[nX][1])[1])
        If nPos > 0 .And. !(SN1->(FieldGet(nPos)) == cVal)
            SN1->(FieldPut(nPos, cVal))
        EndIf
    Next nX
    SN1->(MsUnlock())

    If !Empty(Vlr(aReg, "DT_FIM_DEPR"))
        If !RecLock("SN3", .F.)
            Return "não foi possível gravar o fim da depreciação"
        EndIf
        SN3->N3_FIMDEPR := Vlr(aReg, "DT_FIM_DEPR")
        SN3->(MsUnlock())
    EndIf
Return ""

//==============================================================================
/*/ Texto da diferença entre o gravado e o esperado ("" = iguais) /*/
//==============================================================================
Static Function Difere(cNome, xGrav, xEsp)
    Local lIgual := .F.

    If ValType(xEsp) == "N"
        lIgual := Abs(xGrav - xEsp) < 0.00006
    Else
        lIgual := xGrav == xEsp
    EndIf
Return IIf(lIgual, "", cNome + " gravou " + Txt(xGrav) + ", esperado " + Txt(xEsp) + "; ")

//==============================================================================
Static Function Txt(xValor)
//==============================================================================
Return IIf(ValType(xValor) == "D", IIf(Empty(xValor), "vazio", DToC(xValor)), AllTrim(cValToChar(xValor)))

//==============================================================================
/*/ Mensagem de erro do ExecAuto numa linha só /*/
//==============================================================================
Static Function ErroAuto()
    Local aErr := GetAutoGRLog()
    Local cRet := ""
    Local nX   := 0

    If ValType(aErr) == "A"
        For nX := 1 To Len(aErr)
            cRet += AllTrim(StrTran(StrTran(cValToChar(aErr[nX]), Chr(13), " "), Chr(10), " ")) + " "
        Next nX
    EndIf
    If Empty(cRet)
        cRet := "recusado pela rotina padrão, sem mensagem"
    EndIf
Return Left(AllTrim(cRet), 600)

//==============================================================================
/*/ Uma linha de log por mensagem /*/
//==============================================================================
Static Function LogLinha(aLin)
    Local cPre := "linha " + StrZero(aLin[L_NUM], 5) + "  " + PadR(cValToChar(Vlr(aLin[L_REG], "CODIGO")), 11)

    aEval(aLin[L_ERR], {|x| GrvLog("ERRO  " + cPre + x)})
    aEval(aLin[L_AVI], {|x| GrvLog("AVISO " + cPre + x)})
    If Empty(aLin[L_ERR])
        GrvLog("ok    " + cPre + "pode ser incluído")
    EndIf
Return Nil

//==============================================================================
/*/ Lê o arquivo: {{número da linha, texto}, ...}, sem as linhas vazias. A cópia
    vai para uma pasta própria no servidor e é apagada no fim. /*/
//==============================================================================
Static Function LeArq(cArq)
    Local aRet  := {}
    Local cDir  := "\guaimpat\"
    Local cSrv  := cArq
    Local cLin  := ""
    Local cDec  := Nil
    Local nLin  := 0
    Local oFile := Nil
    Local lCopia := .F.

    If ":" $ cArq .Or. Left(cArq, 2) == "\\"
        MakeDir(cDir)
        If !CpyT2S(cArq, cDir, .F.)
            GrvLog("ERRO  não foi possível copiar o arquivo para o servidor")
            Return aRet
        EndIf
        cSrv   := cDir + SubStr(cArq, RAt("\", StrTran(cArq, "/", "\")) + 1)
        lCopia := .T.
    EndIf

    oFile := FWFileReader():New(cSrv)
    If oFile:Open()
        While oFile:HasLine()
            nLin++
            cLin := StrTran(StrTran(oFile:GetLine(), Chr(13), ""), Chr(10), "")
            If nLin == 1 .And. Left(cLin, 3) == Chr(239) + Chr(187) + Chr(191)
                cLin := SubStr(cLin, 4)
            EndIf
            cDec := DecodeUTF8(cLin)        // Nil quando o texto não é UTF-8
            If ValType(cDec) == "C" .And. !Empty(cDec)
                cLin := cDec
            EndIf
            If !Empty(StrTran(cLin, ";", ""))
                aAdd(aRet, {nLin, cLin})
            EndIf
        EndDo
        oFile:Close()
    Else
        GrvLog("ERRO  não foi possível abrir " + cSrv)
    EndIf
    If lCopia
        FErase(cSrv)
    EndIf
Return aRet

//==============================================================================
/*/ Separa a linha pelo separador, respeitando os textos entre aspas do Excel /*/
//==============================================================================
Static Function SepLin(cLin, cSep)
    Local aRet := {}
    Local cCpo := ""
    Local cChr := ""
    Local lAsp := .F.
    Local nX   := 1

    Default cSep := ";"

    While nX <= Len(cLin)
        cChr := SubStr(cLin, nX, 1)
        If cChr == '"'
            If lAsp .And. SubStr(cLin, nX + 1, 1) == '"'
                cCpo += '"'
                nX++
            Else
                lAsp := !lAsp
            EndIf
        ElseIf cChr == cSep .And. !lAsp
            aAdd(aRet, cCpo)
            cCpo := ""
        Else
            cCpo += cChr
        EndIf
        nX++
    EndDo
    aAdd(aRet, cCpo)
Return aRet

//==============================================================================
/*/ Número no formato 1.234,56 ou 1234,56. Nil = inválido. "1.234" sem vírgula é
    recusado, porque pode ser mil duzentos e trinta e quatro ou 1,234. /*/
//==============================================================================
Static Function TxtNum(cTxt)
    Local cNum := StrTran(AllTrim(cTxt), " ", "")
    Local nPto := 0

    If "," $ cNum
        cNum := StrTran(cNum, ".", "")
        cNum := StrTran(cNum, ",", ".")
    ElseIf "." $ cNum
        If Len(cNum) - At(".", cNum) == 3
            Return Nil
        EndIf
    EndIf
    nPto := Len(cNum) - Len(StrTran(cNum, ".", ""))
    If nPto > 1 .Or. !SoDig(StrTran(cNum, ".", ""))
        Return Nil
    EndIf
Return Val(cNum)

//==============================================================================
/*/ Data dd/mm/aaaa. Vazia = inválida /*/
//==============================================================================
Static Function TxtData(cTxt)
    Local aPar := SepLin(AllTrim(cTxt), "/")
    Local cDat := ""
    Local dRet := CToD("")

    If Len(aPar) == 3 .And. Len(aPar[3]) == 4 .And. SoDig(aPar[1] + aPar[2] + aPar[3]) .And. Len(aPar[1]) <= 2 .And. Len(aPar[2]) <= 2
        cDat := aPar[3] + PadL(aPar[2], 2, "0") + PadL(aPar[1], 2, "0")
        dRet := SToD(cDat)
        If DToS(dRet) <> cDat
            dRet := CToD("")
        EndIf
    EndIf
Return dRet

//==============================================================================
/*/ O texto tem só dígitos? /*/
//==============================================================================
Static Function SoDig(cTxt)
    Local nX := 0

    For nX := 1 To Len(cTxt)
        If !(SubStr(cTxt, nX, 1) $ "0123456789")
            Return .F.
        EndIf
    Next nX
Return !Empty(cTxt)

//==============================================================================
/*/ Item para comparação: 1, 01 e 0001 são o mesmo item /*/
//==============================================================================
Static Function ChvItem(cItem)
    Local cTxt := Upper(AllTrim(cItem))
Return IIf(Empty(cTxt), "1", IIf(SoDig(cTxt), cValToChar(Val(cTxt)), cTxt))

//==============================================================================
/*/ Acha o código no cadastro, repondo os zeros à esquerda que o Excel tira /*/
//==============================================================================
Static Function AchaCod(aCod, cCod)
    Local cTxt := cCod
    Local nX   := 0

    If aScan(aCod, {|x| x == cCod}) > 0
        Return cCod
    EndIf
    If SoDig(cCod)
        For nX := Len(cCod) + 1 To 4
            cTxt := PadL(cCod, nX, "0")
            If aScan(aCod, {|x| x == cTxt}) > 0
                Return cTxt
            EndIf
        Next nX
    EndIf
Return ""

//==============================================================================
/*/ Lê e grava um valor da linha pelo nome da coluna /*/
//==============================================================================
Static Function Vlr(aReg, cNome)
Return aReg[aScan(aLay, {|x| x[1] == cNome})]

Static Function Poe(aReg, cNome, xValor)
    aReg[aScan(aLay, {|x| x[1] == cNome})] := xValor
Return Nil

//==============================================================================
/*/ Campo numérico que pode não existir no dicionário /*/
//==============================================================================
Static Function CpoNum(cAlias, cCampo)
    Local nPos := (cAlias)->(FieldPos(cCampo))
Return IIf(nPos > 0, (cAlias)->(FieldGet(nPos)), 0)

//==============================================================================
/*/ Campo texto que pode não existir no dicionário /*/
//==============================================================================
Static Function CpoTxt(cAlias, cCampo)
    Local nPos := (cAlias)->(FieldPos(cCampo))
Return IIf(nPos > 0, AllTrim((cAlias)->(FieldGet(nPos))), "")


//==============================================================================
/*/ Régua 1 - etapa (texto + console) /*/
//==============================================================================
Static Function Etapa(cTexto)
    oProcess:IncRegua1(cTexto)
    ProcessMessages()
    ConOut("[GUAIMPAT] " + Time() + " " + cTexto)
Return Nil

//==============================================================================
/*/ Régua 2 - item da etapa. O console recebe um aviso a cada 50 itens /*/
//==============================================================================
Static Function Item(cTexto)
    oProcess:IncRegua2(cTexto)
    ProcessMessages()
    nItem++
    If nItem % 50 == 1
        ConOut("[GUAIMPAT] " + Time() + " " + cTexto)
    EndIf
Return Nil

//==============================================================================
/*/ Executa a consulta e devolve o alias temporário ("" = falhou) /*/
//==============================================================================
Static Function AbreQry(cQry)
    Local cTmp := GetNextAlias()

    dbUseArea(.T., "TOPCONN", TcGenQry(,, ChangeQuery(cQry)), cTmp, .F., .T.)
    If Select(cTmp) == 0
        GrvLog("ERRO  a consulta falhou: " + cQry)
        cTmp := ""
    EndIf
Return cTmp

//==============================================================================
Static Function GrvLog(cTexto)
//==============================================================================
    aAdd(aLogUpd, cTexto)
Return Nil

//==============================================================================
/*/ Grava o log também no servidor (pasta raiz do ambiente - RootPath) /*/
//==============================================================================
Static Function LogServ()
    Local cArq   := "\guaimpat_" + DToS(Date()) + "_" + StrTran(Time(), ":", "") + ".log"

    If EscLog(cArq)
        aAdd(aLogUpd, "")
        aAdd(aLogUpd, "Log gravado no servidor: " + cArq)
    EndIf
Return Nil

//==============================================================================
/*/ Exibe o log final (com opção de salvar em arquivo) /*/
//==============================================================================
Static Function MostraLog(cTitulo)
    Local cTexto := ""
    Local oDlg   := Nil
    Local oMemo  := Nil
    Local oFont  := TFont():New("Courier New", , -12)
    Local nX     := 0

    // Um log muito grande estoura o tamanho máximo de texto: a tela mostra só o início
    For nX := 1 To Len(aLogUpd)
        If Len(cTexto) > 800000
            cTexto += CRLF_ + "... A tela mostra só o início. O log completo está no arquivo do servidor e em Salvar log."
            Exit
        EndIf
        cTexto += aLogUpd[nX] + CRLF_
    Next nX

    DEFINE MSDIALOG oDlg TITLE cTitulo + " - Log" FROM 0, 0 TO 520, 820 PIXEL
    @ 005, 005 GET oMemo VAR cTexto MEMO SIZE 400, 230 OF oDlg PIXEL READONLY
    oMemo:oFont := oFont
    @ 240, 305 BUTTON "Salvar log" SIZE 45, 12 OF oDlg PIXEL ACTION SalvaLog()
    @ 240, 360 BUTTON "Fechar"     SIZE 45, 12 OF oDlg PIXEL ACTION oDlg:End()
    ACTIVATE MSDIALOG oDlg CENTERED
Return Nil

//==============================================================================
Static Function SalvaLog()
//==============================================================================
    Local cArq := cGetFile("Arquivo texto (*.txt)|*.txt", "Salvar log", 0, "C:\", .T., 16, .F.)

    If !Empty(cArq)
        If !(".TXT" $ Upper(cArq))
            cArq += ".txt"
        EndIf
        If EscLog(cArq)
            MsgInfo("Log salvo em " + cArq, cTitRot)
        Else
            MsgAlert("Não foi possível salvar em " + cArq, cTitRot)
        EndIf
    EndIf
Return Nil

//==============================================================================
/*/ Escreve o log linha a linha no arquivo /*/
//==============================================================================
Static Function EscLog(cArq)
    Local nArq := FCreate(cArq)
    Local nX   := 0

    If nArq < 0
        Return .F.
    EndIf
    For nX := 1 To Len(aLogUpd)
        FWrite(nArq, aLogUpd[nX] + CRLF_)
    Next nX
    FClose(nArq)
Return .T.
