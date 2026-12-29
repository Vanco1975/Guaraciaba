#Include "Protheus.ch"

/*/{Protheus.doc} MTA103MNU
Ponto de entrada para adição de rotinas no menu do documento de entrada
@type  User Function
@author Rafael Fernandes
@since  04/01/2016
@history 28/12/2026, GUARACIABA - Eloy P Vanco, correção do Formulário ODI (GRVSN1)
/*/
User Function MTA103MNU()

    aAdd(aRotina, {"Formulario ODI", "U_GRVSN1()", 0, 4})
//  aAdd(aRotina, {"Relatorio ODI" , "U_RELODI()", 0, 4})

Return

/*/{Protheus.doc} GRVSN1
Formulário ODI: grava a classificação ANEEL nos bens (SN1) gerados pela nota de
entrada posicionada no browse do MATA103.

Fluxo:
  1. Confere se os campos ANEEL existem no SN1. Se faltar algum, avisa quais.
  2. Localiza os bens da nota pelo documento, série, fornecedor e loja.
  3. Abre o formulário uma vez para cada bem, já com o conteúdo gravado nele.
     Confirmar grava, marca Norma ANEEL = Sim (N1_XR674) e passa ao próximo bem; Cancelar encerra.

Tabelas: SF1 (posicionada), SN1, SX3 (consulta padrão dos campos)
@type  User Function
@author GUARACIABA - Eloy P Vanco
@since  28/12/2026
/*/
User Function GRVSN1()
    Local aArea    := GetArea()
    Local aAreaSN1 := {}
    // {campo do SN1, título no formulário}
    Local aCampos  := { {"N1_XODI" , "ODI"} , {"N1_XTI" , "TI"} , {"N1_XCM", "CM"}, {"N1_XTUC", "TUC"}, ;
                        {"N1_XUAR" , "UAR"} , {"N1_XA1" , "A1"} , {"N1_XA2", "A2"}, {"N1_XA3" , "A3"} , ;
                        {"N1_XA4"  , "A4"}  , {"N1_XA5" , "A5"} , {"N1_XA6", "A6"}, {"N1_XIDUC", "IDUC"} }
    Local aBens    := {}
    Local aPergs   := {}
    Local aRet     := {}
    Local cFalta   := ""
    Local cTitulo  := ""
    Local nX       := 0
    Local nB       := 0
    Local nGrav    := 0

    dbSelectArea("SN1")
    aAreaSN1 := SN1->(GetArea())

    // Campo ausente derrubava a rotina em TamSX3(...)[1]: array out of bounds [1] of [0]
    For nX := 1 To Len(aCampos)
        If SN1->(FieldPos(aCampos[nX][1])) == 0
            cFalta += IIf(Empty(cFalta), "", ", ") + aCampos[nX][1]
        EndIf
    Next nX

    If SN1->(FieldPos("N1_XR674")) == 0
        cFalta += IIf(Empty(cFalta), "", ", ") + "N1_XR674"
    EndIf

    If !Empty(cFalta)
        MsgStop("O Formulário ODI não pode ser aberto: faltam campos no cadastro de bens (SN1)." + CRLF + CRLF + ;
                cFalta + CRLF + CRLF + "Execute o compatibilizador U_UPDGUATF nesta empresa.", "Formulário ODI")
    Else
        aBens := BensNota()
        If Empty(aBens)
            MsgAlert("Nenhum bem do Ativo Fixo foi encontrado para a nota " + AllTrim(SF1->F1_DOC) + "." + CRLF + ;
                     "Confira se a TES atualiza o ativo e se o bem já foi gerado.", "Formulário ODI")
        EndIf
    EndIf

    For nB := 1 To Len(aBens)
        SN1->(dbGoTo(aBens[nB]))

        aPergs := {}
        aRet   := {}
        // A lupa usa a mesma consulta padrão (X3_F3) do campo no cadastro de bens
        For nX := 1 To Len(aCampos)
            aAdd(aPergs, {1, aCampos[nX][2], SN1->(FieldGet(FieldPos(aCampos[nX][1]))), "", ".T.", ;
                          AllTrim(GetSx3Cache(aCampos[nX][1], "X3_F3")), ".T.", 80, .F.})
        Next nX

        cTitulo := "Formulario ODI - Bem " + cValToChar(nB) + "/" + cValToChar(Len(aBens)) + ": " + ;
                   AllTrim(SN1->N1_CBASE) + "/" + AllTrim(SN1->N1_ITEM) + " " + AllTrim(SN1->N1_DESCRIC)

        // Nome próprio (GRVODI) e lCanSave/lUserSave = .F.: não salva nem traz o preenchimento de outro bem
        If !ParamBox(aPergs, cTitulo, @aRet, , , , , , , "GRVODI", .F., .F.)
            Exit
        EndIf

        SN1->(dbGoTo(aBens[nB]))
        If RecLock("SN1", .F.)
            For nX := 1 To Len(aCampos)
                SN1->(FieldPut(FieldPos(aCampos[nX][1]), aRet[nX]))
            Next nX
            SN1->N1_XR674 := "S"   // Norma ANEEL = Sim: a Planilha ANEEL (STAR007) só lista bens com "S"
            SN1->(MsUnlock())
            nGrav++
        EndIf
    Next nB

    If nGrav > 0
        MsgInfo(cValToChar(nGrav) + " de " + cValToChar(Len(aBens)) + " bem(ns) da nota atualizado(s).", "Formulário ODI")
    EndIf

    RestArea(aAreaSN1)
    RestArea(aArea)
Return

//==============================================================================
/*/ Recnos dos bens (SN1) gerados pela nota posicionada no SF1 /*/
//==============================================================================
Static Function BensNota()
    Local aRet    := {}
    Local cTmp    := GetNextAlias()
    Local cFilSN1 := xFilial("SN1", SF1->F1_FILIAL)
    Local cForn   := SF1->F1_FORNECE
    Local cLoja   := SF1->F1_LOJA
    Local cDoc    := SF1->F1_DOC
    Local cSerie  := SF1->F1_SERIE

    BeginSql Alias cTmp
        SELECT SN1.R_E_C_N_O_ RECSN1
          FROM %table:SN1% SN1
         WHERE SN1.N1_FILIAL  = %exp:cFilSN1%
           AND SN1.N1_FORNEC  = %exp:cForn%
           AND SN1.N1_LOJA    = %exp:cLoja%
           AND SN1.N1_NFISCAL = %exp:cDoc%
           AND SN1.N1_NSERIE  = %exp:cSerie%
           AND SN1.%notDel%
         ORDER BY SN1.N1_NFITEM, SN1.N1_CBASE, SN1.N1_ITEM
    EndSql

    While !(cTmp)->(Eof())
        aAdd(aRet, (cTmp)->RECSN1)
        (cTmp)->(dbSkip())
    EndDo
    (cTmp)->(dbCloseArea())
Return aRet
