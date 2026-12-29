*****************************************************************************
*+-------------------------------------------------------------------------+*
*|Funcao      | STAR007  | Autor | Tecnosum - Marcos Furtado               |*
*+------------+------------------------------------------------------------+*
*|Data        |  23/01/2018                                                |*
*+------------+------------------------------------------------------------+*
*|Descricao   | Relatorio de Ativos - Relatorio RCP                        +*                         
*|            |                                                            +*   
*+------------+------------------------------------------------------------+*
*|Solicitante |                  ! Consultores   ! Alexandre               |*
*+------------+------------------------------------------------------------+*
*|Arquivos    |                                                            |*
*+------------+------------------------------------------------------------+*
*|             ATUALIZACOES SOFRIDAS DESDE A CONSTRUCAO INICIAL            |*
*+-------------------------------------------------------------------------+*
*| Programador       |   Data   | Motivo da alteracao                      |*
*+-------------------+----------+------------------------------------------+*
*|GUARACIABA-Eloy P Vanco|28/12/2026|Descricao vazia, filial do saldo e & < >  |*
*|                   |          |                                          |*
*+-------------------+----------+------------------------------------------+*
***************************************************************************** 

#INCLUDE   'RWMAKE.CH'
#INCLUDE  'TBICONN.CH'
#INCLUDE  'TOPCONN.CH'
#INCLUDE  'SIGAWIN.CH'
#INCLUDE   'FILEIO.CH'
#INCLUDE 'PROTHEUS.CH'

#DEFINE ENTER CHR(13) + CHR(10)

User Function STAR007()
	Private cPerg := Padr("STAR007",10,"")

	Private nTotLin     := 0 
	Private _aTotConta := {"","",0,0,0,0,0,0,0,0,0,0,0,0,0}
	Private _aTotGeral := {"","",0,0,0,0,0,0,0,0,0,0,0,0,0}
	Private _aTotVisao := {}       
	Private _aVetTxt   := {}

	/*PutSx1(cPerg , "01" , "Filial de"                , "Filial de"                , "Filial de?"               , "mv_ch1"  , "G" , 04 , 0 , 0 , "G" , "" , "XM0" , "" , "" , "MV_PAR01", ""          , ""          , ""          , "" , ""        , ""        , ""      , ""      , ""   , ""     , "" , "" , "" , "" , "" , "" , { "Informe a filial inicial"    , ""      , "" }  , { "" , "" , "" } , { "" , "" , "" }, "" )
	PutSx1(cPerg , "02" , "Filial ate?"              , "Filial ate?"              , "Filial ate?"              , "mv_ch2"  , "G" , 04 , 0 , 0 , "C" , "" , "XM0" , "" , "" , "MV_PAR02", ""          , ""          , ""          , "" , ""        , ""        , ""      , ""      , ""   , ""     , "" , "" , "" , "" , "" , "" , { "Informe a filial final"      , ""      , "" }  , { "" , "" , "" } , { "" , "" , "" }, "" )     
	PutSx1(cPerg , "03" , "SolicitaÁ„o/CotaÁ„o De ?" , "SolicitaÁ„o/CotaÁ„o De ?" , "SolicitaÁ„o/CotaÁ„o De ?" , "mv_ch3"  , "C" , 06 , 0 , 0 , "C" , "" , ""    , "" , "" , "MV_PAR03", ""          , ""          , ""          , "" , ""        , ""        , ""      , ""      , ""   , ""     , "" , "" , "" , "" , "" , "" , { "Informe a SolicitaÁ„o/CotaÁ„o inicial" , "" , "" }  , { "" , "" , "" } , { "" , "" , "" }, "" )
	PutSx1(cPerg , "04" , "SolicitaÁ„o/CotaÁ„o Ate?" , "SolicitaÁ„o/CotaÁ„o Ate?" , "SolicitaÁ„o/CotaÁ„o Ate?" , "mv_ch4"  , "C" , 06 , 0 , 0 , "C" , "" , ""    , "" , "" , "MV_PAR04", ""          , ""          , ""          , "" , ""        , ""        , ""      , ""      , ""   , ""     , "" , "" , "" , "" , "" , "" , { "Informe a SolicitaÁ„o/CotaÁ„o final"   , "" , "" }  , { "" , "" , "" } , { "" , "" , "" }, "" )     
	PutSx1(cPerg , "05" , "Data inicial?"            , "Data inicial?"            , "Data inicial?"            , "mv_ch5"  , "D" , 08 , 0 , 0 , "G" , "" , ""    , "" , "" , "MV_PAR05", ""          , ""          , ""          , "" , ""        , ""        , ""      , ""      , ""   , ""     , "" , "" , "" , "" , "" , "" , { "Informe a data inicial"                , "" , "" }  , { "" , "" , "" } , { "" , "" , "" }, "" )
	PutSx1(cPerg , "06" , "Data final?"              , "Data final?"              , "Data final?"              , "mv_ch6"  , "D" , 08 , 0 , 0 , "G" , "" , ""    , "" , "" , "MV_PAR06", ""          , ""          , ""          , "" , ""        , ""        , ""      , ""      , ""   , ""     , "" , "" , "" , "" , "" , "" , { "Informe a data final"                  , "" , "" }  , { "" , "" , "" } , { "" , "" , "" }, "" )
	PutSx1(cPerg , "07" , "Tipo de planilha?"        , "Tipo de planilha?"        , "Tipo de planilha?"        , "mv_ch7"  , "C" , 01 , 0 , 0 , "C" , "" , ""    , "" , "" , "MV_PAR07", "Saving"    , "Saving"    , "Saving"    , "" , "Cost Avoice"  , "Cost Avoice"  , "Cost Avoice"  , "Time" , "Time" , "Time" , "" , "" , "" , "" , "" , "" , { "Informe o tipo de Planilha"       , "Saving / Cost Avoice / Time" , "" }  , { "" , "" , "" } , { "" , "" , "" }, "" )
	PutSx1(cPerg , "08" , "Planilha Destino?"        , "Planilha Destino?"        , "Planilha de Destino?"     , "mv_ch8"  , "C" , 99 , 0 , 0 , "C" , "" , "DIR" , "" , "" , "MV_PAR08", ""          , ""          , ""          , "" , ""        , ""        , ""      , ""       , ""       , ""       , "" , "" , "" , "" , "" , "" , { "Local de gravaÁ„o da planilha gerada"   , "" }                  , { "" , "" , "" } , { "" , "" , "" }, "" )*/

	ValidPerg(cPerg)

	If !Pergunte(cPerg,.T.)
		Return
	Endif       

	Processa({ || FEXCEL()}, "Gerando Planilha","Aguarde o tÈrmino do processamento...", .T.)     // Regua de progresso 

Return

Static Function FEXCEL()

	Local cSql1      	:= ""  
	Local cTipoPla   	:= ""

	Local cTipo      	:= ""                 
	Local cTipoPR    	:= ""
	Local lGera      	:= .F. 
	Local nSaldo     	:= 0

	local nValorCompra := 0
	private _cPath   	:= GetTempPath( .T. )
	private cArquivo	:= _cPath+"STAR007_" + DToS( Date() )+StrTran( time(),':','')+".xml"                  


	If Empty(MV_PAR01)   // Filial de
		MV_PAR01 := "0000"	
	Endif

	If Empty(MV_PAR02)   // Filial Ate
		MV_PAR02 := "9999"	
	Endif

	If Empty(MV_PAR03)  // SolicitaÁao/CotaÁ„o de
		MV_PAR03 := "000000"
	Endif                   

	If Empty(MV_PAR04) // SolicitaÁao/CotaÁ„o Ate
		MV_PAR04 := "999999"
	Endif                  

	If Empty(MV_PAR05) // Data Inicial
		MV_PAR05 := CTOD("01/01/2000")
	Endif 

	If Empty(MV_PAR06) // Data Final
		MV_PAR06 := CTOD("31/12/2999")
	Endif 

	If Empty(MV_PAR07)
		MV_PAR07 := 1
	Endif

	cTipoPla  := "RCP" 

	cSql1  := "SELECT CTS_CONTAG, CTS_CTASUP,  CTS_DESCCG, CTS_CT1INI, CTS_CT1FIM , CT1_CTASUP , CTS_CLASSE, RCP.* "
	cSql1  += "FROM "+RetSqlName("CTS")+" CTS  LEFT JOIN "  

	cSql1  += " (SELECT N1_FILIAL ,"  + ENTER 
	cSql1  += "        N3_FILIAL, "   + ENTER 
	cSql1  += "        CT1_FILIAL, "  + ENTER 
	cSql1  += "        N1_AQUISIC, "  + ENTER 
	cSql1  += "        N3_CCONTAB,"   + ENTER 
	cSql1  += "        CT1_CTASUP,"   + ENTER
	cSql1  += "        N1_XODI,"      + ENTER
	cSql1  += "        N1_XTI ,"      + ENTER
	cSql1  += "        N1_XCM ,"      + ENTER
	cSql1  += "        N1_XTUC,"      + ENTER
	cSql1  += "        N1_XA1 ,"      + ENTER
	cSql1  += "        N1_XA2 ,"      + ENTER
	cSql1  += "        N1_XA3,"       + ENTER
	cSql1  += "        N1_XA4,"       + ENTER
	cSql1  += "        N1_XA5,"       + ENTER
	cSql1  += "        N1_XA6,"       + ENTER
	// GUARACIABA 28/12/2026: sem descriÁ„o completa, usa a descriÁ„o do bem
	cSql1  += "        CASE WHEN N1_XDESCP = ' ' THEN N1_DESCRIC ELSE N1_XDESCP END AS N1_XDESCP,"    + ENTER
	cSql1  += "        N1_QUANTD,"    + ENTER
	cSql1  += "        N1_XUNID,"     + ENTER
	cSql1  += "        N3_VORIG1, "   + ENTER

	cSql1  += "   (SELECT SUM(N4_VLROC1) FROM "+RetSqlName( 'SN4' )+" SN4 "+ ENTER
	cSql1  += "    WHERE N4_FILIAL = N1_FILIAL AND N4_CBASE  = N1_CBASE AND N4_ITEM = N1_ITEM "+ ENTER
	cSql1  += "    AND N4_DATA <= '"+DTOS(MV_PAR01)+"' AND N4_TIPOCNT = '4' " + ENTER
	cSql1  += "    and SN3.D_E_L_E_T_  = ' ' and SN4.D_E_L_E_T_  = ' ' ) DEPREC "+ ENTER

	cSql1  += "   FROM " + RetSqlName( 'SN1' )  + " AS SN1, " + RetSqlName( 'SN3' ) + " AS SN3," + ENTER
	cSql1  += "        " + RetSqlName( 'CT1' )  + " AS CT1" + ENTER			
	cSql1  += "   WHERE N1_FILIAL  between '"   + Alltrim(MV_PAR03) + "' and '" + Alltrim(MV_PAR04) + "99'" + ENTER
	cSql1  += "     AND N3_FILIAL  between '"   + Alltrim(MV_PAR03) + "' and '" + Alltrim(MV_PAR04) + "99'" + ENTER
	cSql1  += "     AND CT1_FILIAL = '"+ xFilial("CT1")+ "' " + ENTER			
	cSql1  += "     and N1_FILIAL = N3_FILIAL "  + ENTER   // GUARACIABA 28/12/2026: n„o mistura filiais com o mesmo cÛdigo de bem
	cSql1  += "     and N1_CBASE = N3_CBASE "  + ENTER
	cSql1  += "     and CT1_CONTA = N3_CCONTAB "  + ENTER            
	cSql1  += "     and N1_ITEM  = N3_ITEM "  + ENTER
	cSql1  += "     AND N1_XR674 = 'S' " + ENTER            
	cSql1  += "     AND N1_STATUS = '1' " + ENTER            			
	cSql1  += "     AND N3_BAIXA = '0' " + ENTER
	cSql1  += "     AND N1_BAIXA = ' ' " + ENTER            
	cSql1  += "     AND N1_AQUISIC <= '"+DTOS(MV_PAR01)+"' " + ENTER						
	cSql1  += "     and SN1.D_E_L_E_T_  = ' ' "  + ENTER
	cSql1  += "     and SN3.D_E_L_E_T_  = ' ' "  + ENTER                   
	cSql1  += "     and CT1.D_E_L_E_T_  = ' ' "  + ENTER            
	If MV_PAR05 = 1
		cSql1  += "     and N1_DTBLOQ = ' '"  + ENTER                   
	EndIf

	cSql1  += "    )AS RCP ON "

	cSql1  += " CT1_CTASUP BETWEEN CTS_CT1INI AND CTS_CT1FIM "
	cSql1  += " AND CT1_FILIAL = '"+xFilial("CT1")+"' "

	cSql1  += " WHERE CTS_FILIAL = '"+xFilial("CT1")+"' "
	cSql1  += " AND CTS_CODPLA = '"+mv_par06+"' 
	cSql1  += " AND CTS.D_E_L_E_T_ = ' ' "                               
	cSql1  += "   ORDER BY CTS_CONTAG, N3_FILIAL, N3_CCONTAB, N1_AQUISIC "
	/*    
	Memowrite("c:\TEMP\" + cTipoPla + ".sql",cSql1)    

	If Empty(MV_PAR08)
	MV_PAR08 := "c:\TEMP\" + cTipopla + ".Xml"
	Endif
	*/	
	If ( Select("QRY1") > 0 )
		QRY1->( dbCloseArea() )
	EndIf

	TcQuery cSql1 Alias "QRY1" New

	IF !QRY1->(EOF())   

		lGera := .T.
		cPlanilha := "Analise de Compras"	    


		//	oExcel := FWMSExcelEX():New()
		oExcel := FWMSExcel():New()		

		oExcel:AddworkSheet(cPlanilha)
		oExcel:AddTable(cPlanilha,cTipoPla)       


		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//1	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//2	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//3	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//4	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//5	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//6	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//7	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//8	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//9	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//10	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//11	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//12	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//13	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//14
		oExcel:AddColumn(cPlanilha,cTipoPla," ",1,1)//15	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//16	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//17	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//18	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//19	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//20	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//21	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//22	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//23	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//24	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//25	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//26	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//27	
		oExcel:AddColumn(cPlanilha,cTipoPla," ",3,3)//28	

		_arrayL := {" ",;
		" ",;	
		" ",;
		"RELAT”RIO DE CONTROLE PATRIMONIAL - RCP",;
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;
		" ",;		                		                	                	                	                	                	                	                
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" "}

		oExcel:AddRow(cPlanilha,cTipoPla,_arrayL)

		_arrayL := {"CONCESSION¡RIA:"+SM0->M0_NOMECOM,;
		" ",;	
		" ",;
		" ",;
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;
		" ",;		                		                	                	                	                	                	                	                
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" "}

		oExcel:AddRow(cPlanilha,cTipoPla,_arrayL)

		_arrayL := {"DATA BASE:"+DTOS(MV_PAR01)   ,;
		" ",;	
		" ",;
		" ",;
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;
		" ",;		                		                	                	                	                	                	                	                
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" "}

		oExcel:AddRow(cPlanilha,cTipoPla,_arrayL)

		_arrayL := {"CONTRATO DE CONCESS√O:"     +ALLTRIM(MV_PAR02)  ,;
		" ",;	
		" ",;
		" ",;
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;
		" ",;		                		                	                	                	                	                	                	                
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" "}

		oExcel:AddRow(cPlanilha,cTipoPla,_arrayL)


		_arrayL := {" ",;
		" ",;	
		" ",;
		" ",;
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;
		" ",;		                		                	                	                	                	                	                	                
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" ",;
		" "}

		oExcel:AddRow(cPlanilha,cTipoPla,_arrayL)

		_arrayL := {"Conta Cont·bil ",;
		" ",;	
		"ODI",;
		"CÛdigo de Controle Patrimonial",;
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;	
		" ",;
		" ",;		                		                	                	                	                	                	                	                
		"DescriÁ„o do Bem",;
		"Quantidade",;
		"Unidade de Medida",;
		"Valor Original Cont·bil - VOC (Valor de aquisiÁ„o)",;
		"ReavaliaÁ„o RegulatÛria CompulsÛria (DiferenÁa) ",;
		"VALOR TOTAL DO BEM REGULAT”RIO",;
		"DepreciaÁ„o / AmortizaÁ„o do Valor Original Cont·bil - VOC ",;
		"DepreciaÁ„o/ AmortizaÁ„o da ReavaliaÁ„o RegulatÛria CompulsÛria (DiferenÁa) ",;
		"VALOR TOTAL DA DEPRECIA«√O ACUMULADA REGULAT”RIA",;
		"DepreciaÁ„o / AmortizaÁ„o Acumulada     (%)",;
		"Vlr. LÌquido Valor Original Cont·bil - VOC",;	
		"Vlr. LÌquido ReavaliaÁ„o RegulatÛria CompulsÛria, CME e outras reavaliaÁıes   (DiferenÁa)",;	
		"VALOR TOTAL LÕQUIDO REGULAT”RIO DO BEM",;
		"Bens 100% Depreciados VNR ",;
		"Base de C·lculo da depreciaÁ„o ",;
		"Base LÌquida "}

		oExcel:AddRow(cPlanilha,cTipoPla,_arrayL)

		_arrayL := {"(a)",;
		" ",;	
		"(b)",;	
		"TI",;	
		"CM",;	
		"TUC",;	
		"A1",;	
		"A2",;	
		"A3",;	
		"A4",;	
		"A5",;	
		"A6",;	
		"(d)",;	
		"(e)",;
		"(f)",;
		"(g)",;	
		"(h)",;	
		"(i)=(g+h)",;	
		"(j)",;	
		"(k)",;	
		"(l)=(j+k)",;	
		"(m)=l/i",;	
		"(n)=(g)-(j)",;	
		"(o)=(h)-(k)",;	
		"(p) = (n+o)",;	
		"(q)",;	
		"(r)",;	
		"(s)"}	
		oExcel:AddRow(cPlanilha,cTipoPla,_arrayL)



		nMaiorProp := 0
		nMenorProp := 99999999999999
		nTotalProp := 0
		cNumProp   := "00"
		cFornece   := ""              

		nQuant     := QRY1->( Reccount())

		ProcRegua(nQuant)  

		DbSelectArea("QRY1")
		DbGotop()

		_cTxtL := "" 

		_cCONTAG := ""                  

		_cCONTASUP := QRY1->CT1_CTASUP          

		_aTotConta[01] := QRY1->CTS_CONTAG+QRY1->CTS_CTASUP
		_aTotConta[02] := QRY1->CT1_CTASUP
		_aTotConta[03] := 0//(g) 
		_aTotConta[04] := 0//(h)	
		_aTotConta[05] := 0//(i)=(g+h)
		_aTotConta[06] := 0//(j)	
		_aTotConta[07] := 0//(k)
		_aTotConta[08] := 0//(l)=(j+k)	
		_aTotConta[09] := 0//(m)=l/i
		_aTotConta[10] := 0//(n)=(g)-(j)
		_aTotConta[11] := 0//(o)=(h)-(k)	
		_aTotConta[12] := 0//(p) = (n+o)
		_aTotConta[13] := 0//(q)	

		Do While !QRY1->(EOF())

			IncProc()

			IF lEnd
				MsgStop("Cancelado pelo usu·rio", "AtenÁ„o")
				Return
			ENDIF     	

			_arrayL := {" ",;
			transform(QRY1->N3_CCONTAB,"@R 9999.9.99.99.999"),;	
			QRY1->N1_XODI,;
			QRY1->N1_XTI,;
			QRY1->N1_XCM,;	
			QRY1->N1_XTUC,;	
			QRY1->N1_XA1,;	
			QRY1->N1_XA2,;	
			QRY1->N1_XA3,;	
			QRY1->N1_XA4,;	
			QRY1->N1_XA5,;
			QRY1->N1_XA6,;		 
			QRY1->N1_XDESCP,;
			TRANSFORM(QRY1->N1_QUANTD, "@E 999,999,999"),;
			QRY1->N1_XUNID,;
			TRANSFORM(QRY1->N3_VORIG1, "@E 999,999,999.99"),;//(g) 
			TRANSFORM(0, "@E 999,999,999.99"),;               //(h)	
			TRANSFORM(QRY1->N3_VORIG1, "@E 999,999,999.99"),;//(i)=(g+h)
			TRANSFORM(QRY1->DEPREC, "@E 999,999,999.99"),;	//(j)	
			TRANSFORM(0, "@E 999,999,999.99"),;//(k)
			TRANSFORM(QRY1->DEPREC, "@E 999,999,999.99"),;	//(l)=(j+k)	
			IIF(QRY1->N3_VORIG1>0,TRANSFORM((QRY1->DEPREC/QRY1->N3_VORIG1)*100, "@E 999,999,999.99"),0),;//(m)=l/i
			TRANSFORM(QRY1->N3_VORIG1-QRY1->DEPREC, "@E 999,999,999.99"),;	//(n)=(g)-(j)
			TRANSFORM(0, "@E 999,999,999.99"),; 	//(o)=(h)-(k)	
			TRANSFORM(QRY1->N3_VORIG1-QRY1->DEPREC, "@E 999,999,999.99"),; //(p) = (n+o)
			IIf(QRY1->DEPREC=QRY1->N3_VORIG1,TRANSFORM(QRY1->DEPREC, "@E 999,999,999.99"),0),; 	//(q)	
			" ",; //(r)	
			" "}  //(s)

			oExcel:AddRow(cPlanilha,cTipoPla,_arrayL)                                        

			If QRY1->CTS_CONTAG <> _cCONTAG .And. QRY1->CT1_CTASUP <> _cCONTASUP .And. _aTotConta[03] <> 0 
				fAtuTot(_aTotConta[01])

				_cCONTASUP := QRY1->CT1_CTASUP
				//_cCONTAG   := QRY1->CTS_CONTAG              

				_aTotConta[01] := QRY1->CTS_CONTAG+QRY1->CTS_CTASUP
				_aTotConta[02] := QRY1->CT1_CTASUP
				_aTotConta[03] := 0//(g) 
				_aTotConta[04] := 0//(h)	
				_aTotConta[05] := 0//(i)=(g+h)
				_aTotConta[06] := 0//(j)	
				_aTotConta[07] := 0//(k)
				_aTotConta[08] := 0//(l)=(j+k)	
				_aTotConta[09] := 0//(m)=l/i
				_aTotConta[10] := 0//(n)=(g)-(j)
				_aTotConta[11] := 0//(o)=(h)-(k)	
				_aTotConta[12] := 0//(p) = (n+o)
				_aTotConta[13] := 0//(q)	

			EndIF

			If QRY1->CTS_CONTAG <> _cCONTAG 
				_cCONTAG := QRY1->CTS_CONTAG
				AADD(_aTotVisao,{QRY1->CTS_CONTAG,;
				QRY1->CTS_CTASUP,;
				0,;//(g) 
				0,;//(h)	
				0,;//(i)=(g+h)
				0,;//(j)	
				0,;//(k)
				0,;	//(l)=(j+k)	
				0,;//(m)=l/i
				0,;	//(n)=(g)-(j)
				0,; 	//(o)=(h)-(k)	
				0,; //(p) = (n+o)
				0; 	//(q)	
				})                               

				If 	Empty(QRY1->CTS_CTASUP)          
					nTotLin ++
					_cTxtL += '   <Row ss:StyleID="s162">' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s23"><Data ss:Type="String">'+AllTrim(QRY1->CTS_CONTAG)+'</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s37"><Data ss:Type="String">'+fTxtXml(QRY1->CTS_DESCCG)+'</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[03]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[04]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[05]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[06]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[07]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[08]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[09]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[10]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[11]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[12]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[13]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER

					_cTxtL += '    <Cell ss:StyleID="s24"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s24"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '   </Row>' +ENTER
				Else	
					nTotLin ++
					_cTxtL += '   <Row ss:Height="25.5" ss:StyleID="s162">' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s25"><Data ss:Type="String">'+AllTrim(QRY1->CTS_CONTAG)+'</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s38"><Data ss:Type="String">'+fTxtXml(QRY1->CTS_DESCCG)+'</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[03]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[04]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[05]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[06]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[07]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[08]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[09]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[10]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[11]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[12]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><Data ss:Type="Number">#'+QRY1->CTS_CONTAG+'[13]#</Data><NamedCell' +ENTER
					_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '    <Cell ss:StyleID="s26"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
					_cTxtL += '   </Row>' +ENTER
				EndIf
			EndIF

			If !Empty(QRY1->N1_FILIAL) 	
				nTotLin ++


				_cTxtL += '   <Row ss:StyleID="s163">' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s27"><Data ss:Type="String"></Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s39"><Data ss:Type="String">'+AllTrim(transform(QRY1->CT1_CTASUP,"@R 9999.9.99.99"))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER

				_cTxtL += '    <Cell ss:StyleID="s52"><Data ss:Type="String">'+AllTrim(QRY1->N1_XODI)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s53"><Data ss:Type="Number">'+AllTrim(QRY1->N1_XTI)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s54"><Data ss:Type="Number">'+AllTrim(QRY1->N1_XCM)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s54"><Data ss:Type="Number">'+AllTrim(QRY1->N1_XTUC)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s55"><Data ss:Type="String">'+AllTrim(QRY1->N1_XA1)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s55"><Data ss:Type="String">'+AllTrim(QRY1->N1_XA2)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s55"><Data ss:Type="String">'+AllTrim(QRY1->N1_XA3)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s55"><Data ss:Type="String">'+AllTrim(QRY1->N1_XA4)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s55"><Data ss:Type="String">'+AllTrim(QRY1->N1_XA5)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s55"><Data ss:Type="String">'+AllTrim(QRY1->N1_XA6)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s27"><Data ss:Type="String">'+fTxtXml(QRY1->N1_XDESCP)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s27"><Data ss:Type="Number">'+AllTrim(STR(QRY1->N1_QUANTD))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s27"><Data ss:Type="String">'+fTxtXml(QRY1->N1_XUNID)+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">'+AllTrim(STR(QRY1->N3_VORIG1))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-2]+RC[-1])"><Data ss:Type="Number">'+AllTrim(STR(QRY1->N3_VORIG1))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">'+AllTrim(STR(QRY1->DEPREC))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-2]+RC[-1])"><Data ss:Type="Number">'+AllTrim(STR(QRY1->DEPREC))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s29" ss:Formula="=((RC[-1]/RC[-4])*100)"><Data ss:Type="Number">'+AllTrim(STR(IIF(QRY1->N3_VORIG1>0,QRY1->DEPREC/QRY1->N3_VORIG1,0)))+'</Data><NamedCell ' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-7]-RC[-4])"><Data ss:Type="Number">'+AllTrim(STR(QRY1->N3_VORIG1-QRY1->DEPREC))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-7]-RC[-4])"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-2]+RC[-1])"><Data ss:Type="Number">'+AllTrim(STR(QRY1->N3_VORIG1-QRY1->DEPREC))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">'+AllTrim(STR(IIf(QRY1->DEPREC=QRY1->N3_VORIG1,QRY1->DEPREC,0)))+'</Data><NamedCell' +ENTER
				_cTxtL += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s28"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '    <Cell ss:StyleID="s28"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
				_cTxtL += '   </Row>' +ENTER            

				AADD(_aVetTxt, _cTxtL)
				_cTxtL := ""

				_aTotConta[01] := QRY1->CTS_CONTAG+QRY1->CTS_CTASUP
				_aTotConta[02] := QRY1->CT1_CTASUP
				_aTotConta[03] += QRY1->N3_VORIG1										//(g) 
				_aTotConta[04] += 0														//(h)	
				_aTotConta[05] += QRY1->N3_VORIG1										//(i)=(g+h)
				_aTotConta[06] += QRY1->DEPREC											//(j)	
				_aTotConta[07] += 0														//(k)
				_aTotConta[08] += QRY1->DEPREC											//(l)=(j+k)	
				//_aTotConta[09] += IIF(QRY1->N3_VORIG1>0,QRY1->DEPREC/QRY1->N3_VORIG1,0)	//(m)=l/i
				_aTotConta[10] += QRY1->N3_VORIG1-QRY1->DEPREC							//(n)=(g)-(j)
				_aTotConta[11] += 0														//(o)=(h)-(k)	
				_aTotConta[12] += QRY1->N3_VORIG1-QRY1->DEPREC							//(p) = (n+o)
				_aTotConta[13] += IIf(QRY1->DEPREC=QRY1->N3_VORIG1,QRY1->DEPREC,0)		//(q)	

				_aTotGeral[03] += QRY1->N3_VORIG1										//(g) 
				_aTotGeral[04] += 0														//(h)	
				_aTotGeral[05] += QRY1->N3_VORIG1										//(i)=(g+h)
				_aTotGeral[06] += QRY1->DEPREC											//(j)	
				_aTotGeral[07] += 0														//(k)
				_aTotGeral[08] += QRY1->DEPREC											//(l)=(j+k)	
				//_aTotGeral[09] += IIF(QRY1->N3_VORIG1>0,QRY1->DEPREC/QRY1->N3_VORIG1,0)	//(m)=l/i
				_aTotGeral[10] += QRY1->N3_VORIG1-QRY1->DEPREC							//(n)=(g)-(j)
				_aTotGeral[11] += 0														//(o)=(h)-(k)	
				_aTotGeral[12] += QRY1->N3_VORIG1-QRY1->DEPREC							//(p) = (n+o)
				_aTotGeral[13] += IIf(QRY1->DEPREC=QRY1->N3_VORIG1,QRY1->DEPREC,0)		//(q)	

				_cCONTASUP := QRY1->CT1_CTASUP
				_cCONTAG   := QRY1->CTS_CONTAG              


			EndIf  



			/*	    If MV_PAR07 <> 3
			cNumProp := QRY1->PROPOSTA
			Endif
			cCodProd := QRY1->PRODUTO
			cFornece := QRY1->FORNECEDOR

			Do Case       

			Case MV_PAR07 = 1  // Saving

			oExcel:AddRow(cPlanilha,cTipoPla,;
			{ QRY1->FILIAL,;
			QRY1->NUMERO,;                       
			IIF(!EMPTY(QRY1->COMPRADOR),USRRETNAME(QRY1->COMPRADOR),""),;
			QRY1->METODO,;
			QRY1->COMPLEX,;
			QRY1->PRODUTO,;  
			Posicione("SB1",1,XFILIAL("SB1") + QRY1->PRODUTO, "B1_DESC"),;
			QRY1->FORNECEDOR,;
			QRY1->LOJA,;   
			Posicione("SA2",1,XFILIAL("SA2") + QRY1->FORNECEDOR, "A2_NOME"),;  				  
			QRY1->PROPOSTA,;
			QRY1->CONDICAO,; 
			Posicione("SE4",1,XFILIAL("SE4") + QRY1->CONDICAO, "E4_DESCRI"),;	  
			QRY1->PRAZO,;
			TRANSFORM(QRY1->VALOR, "@E 999,999,999.99"),; 				  
			STOD(QRY1->EMISSAO) + QRY1->PRAZO,;       
			STOD(QRY1->NECESSIDADE)})    

			Case MV_PAR07 = 2  // Cost        
			_aArrayC := { QRY1->FILIAL,;
			QRY1->COTACAO,;  
			IIF(!EMPTY(QRY1->COMPRADOR),USRRETNAME(QRY1->COMPRADOR),""),;
			QRY1->METODO,;
			QRY1->COMPLEX,;
			QRY1->PEDIDO,;
			STOD(QRY1->DTPEDIDO),;
			QRY1->PRODUTO,;       
			Posicione("SB1",1,XFILIAL("SB1") + QRY1->PRODUTO, "B1_DESC"),;
			QRY1->FORNECEDOR,;  
			QRY1->LOJA,;
			Posicione("SA2",1,XFILIAL("SA2") + QRY1->FORNECEDOR, "A2_NOME"),;  				  
			QRY1->PROPOSTA,;
			QRY1->CONDICAO,; 
			Posicione("SE4",1,XFILIAL("SE4") + QRY1->CONDICAO, "E4_DESCRI"),;	  
			QRY1->PRAZO,;   	  
			TRANSFORM(QRY1->VALOR, "@E 999,999,999.99"),; 				  
			STOD(QRY1->EMISSAO) + QRY1->PRAZO,;
			STOD(QRY1->NECESSIDADE),;
			TRANSFORM(IIF(QRY1->PEDIDO<>'XXXXXX'.AND. !EMPTY(QRY1->PEDIDO),QRY1->VALORPED,0), "@E 999,999,999.99"),;
			TRANSFORM(IIF(QRY1->PEDIDO<>'XXXXXX'.AND. !EMPTY(QRY1->PEDIDO),QRY1->VALMIN01 - QRY1->VALORPED,0), "@E 999,999,999.99")}

			oExcel:AddRow(cPlanilha,cTipoPla,_aArrayC)

			Case MV_PAR07 = 3 // Time        

			nDiasSol := 0
			nDiasCot := 0
			nDiasPed := 0

			If !Empty(QRY1->DTJUSTIS) .And. !Empty(QRY1->DTINJUSS)
			nDiasSol := STOD(QRY1->DTJUSTIS) - STOD(QRY1->DTINJUSS)
			EndIf


			If !Empty(QRY1->DTJUSTIC) .And. !Empty(QRY1->DTINJUSC)
			nDiasCot := STOD(QRY1->DTJUSTIC) - STOD(QRY1->DTINJUSC)
			EndIF

			If !Empty(QRY1->DTJUSTIP) .And. !Empty(QRY1->DTINJUSP)
			nDiasPed := STOD(QRY1->DTJUSTIP) - STOD(QRY1->DTINJUSP)
			EndIF

			nTempoT  := nDiasSol + nDiasCot + nDiasPed  // Tempo Total
			dUltApr  := STOD(QRY1->DTULTAPR)            // Ultima AprovaÁ„o  
			nTempoC := 0
			If !Empty(QRY1->DTULTAPR)
			nTempoC  := dUltApr - STOD(QRY1->DTINCSOL)  // Tempo Corrido

			EndIf


			dUltAprov := fUltAprov()
			//oExcel:AddRow(cPlanilha,cTipoPla,{11,12,13,stod("20121212")})        			 

			_aArrayT := { QRY1->FILIAL,;
			QRY1->SOLICITA,;
			QRY1->ITEMSOL,;
			Posicione("SB1",1,XFILIAL("SB1") + QRY1->PRODUTO, "B1_DESC"),;
			IIF(!Empty(QRY1->DTINCSOL),STOD(QRY1->DTINCSOL),""),;
			IIF(!Empty(QRY1->DTINJUSS),STOD(QRY1->DTINJUSS),""),; 
			IIF(!Empty(QRY1->DTJUSTIS),STOD(QRY1->DTJUSTIS),""),;
			nDiasSol,;
			QRY1->COTACAO,;
			QRY1->ITEMCOT,;
			IIF(!Empty(QRY1->DTINCCOT),STOD(QRY1->DTINCCOT),""),;
			IIF(!Empty(QRY1->DTINJUSC),STOD(QRY1->DTINJUSC),""),; 
			IIF(!Empty(QRY1->DTJUSTIC),STOD(QRY1->DTJUSTIC),""),;                  
			nDiasCot,;             
			QRY1->PEDIDO,;
			UsrRetName( QRY1->COMPRADOR ),;
			QRY1->METODO,;
			QRY1->COMPLEX,;
			QRY1->ITEMPED,;
			IIF(!Empty(QRY1->DTINCPED),STOD(QRY1->DTINCPED),""),;
			IIF(!Empty(QRY1->DTINJUSP),STOD(QRY1->DTINJUSP),""),;
			IIF(!Empty(QRY1->DTJUSTIP),STOD(QRY1->DTJUSTIP),""),;
			IIF(!Empty(dUltAprov),dUltAprov,""),;
			nDiasPed,; 
			nTempoT,;
			nTempoC}

			//oExcel:SetCelBgColor("#8FBC8F")
			//oExcel:AddRow(cPlanilha,cTipoPla,_aArrayT,_aArrayBg)  
			oExcel:AddRow(cPlanilha,cTipoPla,_aArrayT)

			Endcase              



			If MV_PAR07 = 1
			nTotalProp := nTotalProp + QRY1->VALOR 
			ElseIf MV_PAR07 = 2 .and. !EMPTY(QRY1->PEDIDO) .and. QRY1->PEDIDO != "XXXXXX"

			nValorCompra := QRY1->VALOR                   

			If nValorCompra < nMenorProp  .and. nMenorProp = 99999999999999 
			nMenorProp := nValorCompra
			Endif		           

			Endif		   	    
			*/
			DbSelectArea("QRY1")
			DbSkip()        




		Enddo  
		fAtuTxt()
		QRY1->( dbCloseArea() )

		oExcel:Activate()


		//oExcel:GetXMLFile( Alltrim(MV_PAR08) )	 
		oExcel:GetXMLFile(cArquivo)	
		//		oExcel:GetXMLFile( "c:\tecnosum\compras\" + cPlanilha + "_" + cTipoPla + ".xml" )

		_cArq := fAlfXml(cArquivo) 
		//_cArq := cArquivo 

		oExcelApp := MsExcel():New()
		//    	oExcelApp:WorkBooks:Open( "c:\tecnosum\compras\" + cPlanilha + "_" + cTipoPla + ".xml" ) // Abre a planilha
		//oExcelApp:WorkBooks:Open( Alltrim(MV_PAR08)) // Abre a planilha  
		oExcelApp:WorkBooks:Open(_cArq)
		oExcelApp:SetVisible(.T.)    
		oExcelApp:Destroy()

	EndIf

	Return

	*-------------------------*
Static Function fUltAprov()
	*-------------------------*
	Local cSql2    := ''
	Local dDatalib := CTOD(space(10))

	cSql2   = " SELECT MAX(CR_DATALIB) AS DATALIB"             + ENTER
	cSql2  += "   FROM " + RetSqlName( 'SCR' )                 + ENTER
	cSql2  += "   WHERE CR_FILIAL = " + XFILIAL("SCR")         + ENTER
	cSql2  += "     and CR_TIPO   = 'PC'"                      + ENTER
	cSql2  += "     and CR_NUM    = '" + ALLTRIM(QRY1->PEDIDO) + "'" + ENTER 		
	cSql2  += "     and D_E_L_E_T_  = ' ' "                    + ENTER
	//   cSql2  += "   ORDER BY CR_FILIAL, CR_DATALIB"

	If ( Select("QRY2") > 0 )
		QRY2->( dbCloseArea() )
	EndIf

	TcQuery cSql2 Alias "QRY2" New

	If !QRY2->(EOF())   
		dDataLib := STOD(QRY2->DATALIB)               
	Else
		dDataLib := CTOD(space(10))
	Endif

Return ( dDataLib )

/*/
‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹‹
±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±
±±…ÕÕÕÕÕÕÕÕÕÕ—ÕÕÕÕÕÕÕÕÕÕÀÕÕÕÕÕÕÕ—ÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÀÕÕÕÕÕÕ—ÕÕÕÕÕÕÕÕÕÕÕÕÕª±±
±±∫Programa  ≥ValidPerg ∫ Autor ≥ Marcos Furtado     ∫ Data ≥ 15/12/2017  ∫±±
±±ÃÕÕÕÕÕÕÕÕÕÕÿÕÕÕÕÕÕÕÕÕÕ ÕÕÕÕÕÕÕœÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕ ÕÕÕÕÕÕœÕÕÕÕÕÕÕÕÕÕÕÕÕπ±±
±±∫Descricao ≥ CriaÁ„o de par‚metro.                                      ∫±±
±±∫          ≥                                                            ∫±±
±±ÃÕÕÕÕÕÕÕÕÕÕÿÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕπ±±
±±∫Uso       ≥                                                            ∫±±
±±»ÕÕÕÕÕÕÕÕÕÕœÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕÕº±±
±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±
ﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂﬂ
/*/
Static Function ValidPerg(cPerg)

	Local aAreaAtu := GetArea()
	Local aRegs    := {}
	Local i,j

	DbSelectArea("SX1")
	dbSetOrder(1)
	cPerg := PADR(cPerg,10)

	Aadd(aRegs,{cPerg,"01","Data Base :            ","","","mv_ch1","D",8,0,0,"G","","mv_par01","","","","","","","","","","","","","","","","","","","","","","","","","",""})
	Aadd(aRegs,{cPerg,"02","Contrato de Concessao: ","","","mv_ch2","C",15,0,0,"G","","mv_par02","","","","","","","","","","","","","","","","","","","","","","","","","",""})
	Aadd(aRegs,{cPerg,"03","Filial de:             ","","","mv_ch3","C",4,0,0,"G","","mv_par03","","","","","","","","","","","","","","","","","","","","","","","","","SM0",""})
	Aadd(aRegs,{cPerg,"04","Filial Ate:            ","","","mv_ch4","C",4,0,0,"G","","mv_par04","","","","","","","","","","","","","","","","","","","","","","","","","SM0",""})	
	Aadd(aRegs,{cPerg,"05","Considerar bloqueados: ","","","mv_ch5","N",1,0,1,"C","","mv_par05","Nao","Nao","Nao","","Sim","Sim","Sim","","","","","","","","","","","","","","","","","","",""})
	Aadd(aRegs,{cPerg,"06","Vis„o Gerencial: 	   ","","","mv_ch6","C",3,0,0,"G","","mv_par06","","","","","","","","","","","","","","","","","","","","","","","","","",""})

	For i:=1 to Len(aRegs)
		If !dbSeek(cPerg+aRegs[i,2])
			RecLock("SX1",.T.)
			For j:=1 to FCount()
				If j <= Len(aRegs[i])
					FieldPut(j,aRegs[i,j])
				Endif
			Next
			MsUnlock()
		Endif
	Next

	RestArea( aAreaAtu )

Return(.T.)



// GUARACIABA 28/12/2026: & < > no texto impediam o Excel de abrir a planilha
Static Function fTxtXml(_cTexto)
	Local _cRet := AllTrim(_cTexto)

	_cRet := StrTran(_cRet, "&", "&amp;")
	_cRet := StrTran(_cRet, "<", "&lt;")
	_cRet := StrTran(_cRet, ">", "&gt;")
Return _cRet

//N4_FILIAL = N1_FILIAL e N4_CBASE  = N1_CBASE e N4_ITEM = N1_ITEM
Static Function fAlfXml(_cArqRead)

	_carquivo := cArquivo

	nHandlog := FCreate( _carquivo , FC_NORMAL )
	If nHandlog == -1
		MsgBox( _carquivo + ENTER + 'Arquivo Log n„o pode ser criado!' + ENTER + 'Erro #' + alltrim( str( FError() )) )
		Return   
	EndIF

	nTotLin += 13 

	_cTxt := '<?xml version="1.0"?>' + ENTER
	_cTxt += '<?mso-application progid="Excel.Sheet"?>' + ENTER
	_cTxt += '<Workbook xmlns="urn:schemas-microsoft-com:office:spreadsheet"' + ENTER
	_cTxt += ' xmlns:o="urn:schemas-microsoft-com:office:office"' +ENTER
	_cTxt += ' xmlns:x="urn:schemas-microsoft-com:office:excel"' +ENTER
	_cTxt += ' xmlns:ss="urn:schemas-microsoft-com:office:spreadsheet"' +ENTER
	_cTxt += ' xmlns:html="http://www.w3.org/TR/REC-html40">' +ENTER
	_cTxt += ' <DocumentProperties xmlns="urn:schemas-microsoft-com:office:office">' +ENTER
	_cTxt += '  <Author>Marcelo Pereira</Author>' +ENTER
	_cTxt += '  <LastAuthor>Sabrina</LastAuthor>' +ENTER
	_cTxt += '  <LastPrinted>2015-03-27T14:21:31Z</LastPrinted>' +ENTER
	_cTxt += '  <Created>2014-02-04T12:53:54Z</Created>' +ENTER
	_cTxt += '  <LastSaved>2018-02-28T21:13:03Z</LastSaved>' +ENTER
	_cTxt += '  <Version>16.00</Version>' +ENTER
	_cTxt += ' </DocumentProperties>' +ENTER
	_cTxt += ' <OfficeDocumentSettings xmlns="urn:schemas-microsoft-com:office:office">' +ENTER
	_cTxt += '  <AllowPNG/>' +ENTER
	_cTxt += '  <Colors>' +ENTER
	_cTxt += '   <Color>' +ENTER
	_cTxt += '    <Index>8</Index>' +ENTER
	_cTxt += '    <RGB>#FFFFFF</RGB>' +ENTER
	_cTxt += '   </Color>' +ENTER
	_cTxt += '   <Color>' +ENTER
	_cTxt += '    <Index>9</Index>' +ENTER
	_cTxt += '    <RGB>#D3D3D3</RGB>' +ENTER
	_cTxt += '   </Color>' +ENTER
	_cTxt += '   <Color>' +ENTER
	_cTxt += '    <Index>10</Index>' +ENTER
	_cTxt += '    <RGB>#000000</RGB>' +ENTER
	_cTxt += '   </Color>' +ENTER
	_cTxt += '   <Color>' +ENTER
	_cTxt += '    <Index>11</Index>' +ENTER
	_cTxt += '    <RGB>#FFFF00</RGB>' +ENTER
	_cTxt += '   </Color>' +ENTER
	_cTxt += '   <Color>' +ENTER
	_cTxt += '    <Index>12</Index>' +ENTER
	_cTxt += '    <RGB>#D2B48C</RGB>' +ENTER
	_cTxt += '   </Color>' +ENTER
	_cTxt += '  </Colors>' +ENTER
	_cTxt += ' </OfficeDocumentSettings>' +ENTER
	_cTxt += ' <ExcelWorkbook xmlns="urn:schemas-microsoft-com:office:excel">' +ENTER
	_cTxt += '  <WindowHeight>6930</WindowHeight>' +ENTER
	_cTxt += '  <WindowWidth>16410</WindowWidth>' +ENTER
	_cTxt += '  <WindowTopX>0</WindowTopX>' +ENTER
	_cTxt += '  <WindowTopY>0</WindowTopY>' +ENTER
	_cTxt += '  <ProtectStructure>False</ProtectStructure>' +ENTER
	_cTxt += '  <ProtectWindows>False</ProtectWindows>' +ENTER
	_cTxt += ' </ExcelWorkbook>' +ENTER
	_cTxt += ' <Styles>' +ENTER
	_cTxt += '  <Style ss:ID="Default" ss:Name="Normal">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="m413642440">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#000000" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="m413642460">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="m413642520">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="m413642540">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s16">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s17">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s18">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s19">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s20">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#FFFF00" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s21">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#000000" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s22">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#000000" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s23">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s24">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s25">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D2B48C" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s26">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D2B48C" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s27">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s28">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s29">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#FFFF00" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s30">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#000000" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s31">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#000000" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s36">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Right" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="0"/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s37">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Right" ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="0"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s38">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Right" ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D2B48C" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="0"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s39">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Right" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="0"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s43">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Right" ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#000000" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="0"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s46">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s47">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Size="15" ss:Color="#000000"' +ENTER
	_cTxt += '    ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s48">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#000000" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s49">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D3D3D3" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s50">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D2B48C" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s51">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#D2B48C" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s52">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s53">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s54">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s55">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s56">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s57">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s63">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior ss:Color="#000000" ss:Pattern="Solid"/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s127">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders>' +ENTER
	_cTxt += '    <Border ss:Position="Bottom" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Left" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Right" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '    <Border ss:Position="Top" ss:LineStyle="Continuous" ss:Weight="1"' +ENTER
	_cTxt += '     ss:Color="#000000"/>' +ENTER
	_cTxt += '   </Borders>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat ss:Format="Standard"/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s139">' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s160">' +ENTER
	_cTxt += '   <Alignment ss:Horizontal="Center" ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s161">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Center" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s162">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s163">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#000000"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += '  <Style ss:ID="s164">' +ENTER
	_cTxt += '   <Alignment ss:Vertical="Bottom" ss:WrapText="1"/>' +ENTER
	_cTxt += '   <Borders/>' +ENTER
	_cTxt += '   <Font ss:FontName="Arial" x:Family="Swiss" ss:Color="#FFFFFF" ss:Bold="1"/>' +ENTER
	_cTxt += '   <Interior/>' +ENTER
	_cTxt += '   <NumberFormat/>' +ENTER
	_cTxt += '   <Protection/>' +ENTER
	_cTxt += '  </Style>' +ENTER
	_cTxt += ' </Styles>' +ENTER
	_cTxt += ' <Worksheet ss:Name="Plan1">' +ENTER
	_cTxt += '  <Names>' +ENTER
	_cTxt += '   <NamedRange ss:Name="_FilterDatabase" ss:RefersTo="=Plan1!R9C1:R'+AllTrim(Str(nTotLin))+'C28"' +ENTER
	_cTxt += '    ss:Hidden="1"/>' +ENTER
	_cTxt += '  </Names>' +ENTER
	_cTxt += '  <Table ss:ExpandedColumnCount="28" ss:ExpandedRowCount="'+AllTrim(Str(nTotLin))+'" x:FullColumns="1"' +ENTER
	_cTxt += '   x:FullRows="1">' +ENTER
	_cTxt += '   <Column ss:AutoFitWidth="0" ss:Width="27"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s36" ss:AutoFitWidth="0" ss:Width="89.25"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s46" ss:AutoFitWidth="0"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s46" ss:AutoFitWidth="0" ss:Width="18.75"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s46" ss:Width="23.25"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s46" ss:AutoFitWidth="0" ss:Width="33"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s46" ss:AutoFitWidth="0" ss:Width="18.75"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s46" ss:AutoFitWidth="0" ss:Width="19.5"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s46" ss:AutoFitWidth="0" ss:Width="18.75" ss:Span="3"/>' +ENTER
	_cTxt += '   <Column ss:Index="13" ss:AutoFitWidth="0" ss:Width="455.25"/>' +ENTER
	_cTxt += '   <Column ss:AutoFitWidth="0" ss:Width="61.5"/>' +ENTER
	_cTxt += '   <Column ss:AutoFitWidth="0" ss:Width="47.25"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="112.5"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="80.25"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:Width="78"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="86.25"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="106.5"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="102.75"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="106.5"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="96.75"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="106.5" ss:Span="1"/>' +ENTER
	_cTxt += '   <Column ss:Index="26" ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="98.25"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="106.5"/>' +ENTER
	_cTxt += '   <Column ss:StyleID="s16" ss:AutoFitWidth="0" ss:Width="87"/>' +ENTER
	_cTxt += '   <Row ss:Height="19.5" ss:StyleID="s139">' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s36"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s47"><Data ss:Type="String">RELAT”RIO DE CONTROLE PATRIMONIAL - RCP</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:AutoFitHeight="0" ss:StyleID="s139">' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s36"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:StyleID="s139">' +ENTER
	_cTxt += '    <Cell ss:MergeAcross="16" ss:StyleID="s17"><Data ss:Type="String">CONCESSION¡RIA:     '+SM0->M0_NOMECOM+'</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:StyleID="s139">' +ENTER
	_cTxt += '    <Cell ss:MergeAcross="16" ss:StyleID="s17"><Data ss:Type="String">DATA BASE:    '+DTOC(MV_PAR01)+'</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:StyleID="s139">' +ENTER
	_cTxt += '    <Cell ss:StyleID="s17"><Data ss:Type="String">CONTRATO DE CONCESS√O:     '+ALLTRIM(MV_PAR02)+'</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s36"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:AutoFitHeight="0" ss:StyleID="s139">' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s36"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s46"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="Default"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s16"/>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:AutoFitHeight="0" ss:Height="114.9375" ss:StyleID="s160">' +ENTER
	_cTxt += '    <Cell ss:MergeAcross="1" ss:StyleID="m413642540"><ss:Data ss:Type="String"' +ENTER
	_cTxt += '      xmlns="http://www.w3.org/TR/REC-html40"><B><Font html:Color="#000000">Conta Cont·bil </Font></B></ss:Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">ODI</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:MergeAcross="8" ss:StyleID="m413642460"><Data ss:Type="String">CÛdigo de Controle Patrimonial&#13;&#10;(Completo)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">DescriÁ„o do Bem</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">Quantidade</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">Unidade de Medida</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><ss:Data ss:Type="String"' +ENTER
	_cTxt += '      xmlns="http://www.w3.org/TR/REC-html40"><B><Font html:Color="#000000">Valor Original Cont·bil - VOC </Font></B></ss:Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><ss:Data ss:Type="String"' +ENTER
	_cTxt += '      xmlns="http://www.w3.org/TR/REC-html40"><B><Font html:Color="#000000">ReavaliaÁ„o RegulatÛria CompulsÛria (DiferenÁa) </Font></B></ss:Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">VALOR TOTAL DO BEM REGULAT”RIO</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><ss:Data ss:Type="String"' +ENTER
	_cTxt += '      xmlns="http://www.w3.org/TR/REC-html40"><B><Font html:Color="#000000">DepreciaÁ„o / AmortizaÁ„o do Valor Original Cont·bil - VOC </Font></B></ss:Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><ss:Data ss:Type="String"' +ENTER
	_cTxt += '      xmlns="http://www.w3.org/TR/REC-html40"><B><Font html:Color="#000000">DepreciaÁ„o/ AmortizaÁ„o da ReavaliaÁ„o RegulatÛria CompulsÛria (DiferenÁa) </Font></B></ss:Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">VALOR TOTAL DA DEPRECIA«√O ACUMULADA REGULAT”RIA</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">DepreciaÁ„o / AmortizaÁ„o Acumulada     (%)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">Vlr. LÌquido &#13;&#10;&#13;&#10;Valor Original Cont·bil - VOC</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">Vlr. LÌquido &#13;&#10;&#13;&#10;ReavaliaÁ„o RegulatÛria CompulsÛria, CME e outras reavaliaÁıes   (DiferenÁa)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">VALOR TOTAL LÕQUIDO REGULAT”RIO DO BEM </Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><ss:Data ss:Type="String"' +ENTER
	_cTxt += '      xmlns="http://www.w3.org/TR/REC-html40"><B><Font html:Color="#000000">Bens 100% Depreciados VNR </Font></B></ss:Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><ss:Data ss:Type="String"' +ENTER
	_cTxt += '      xmlns="http://www.w3.org/TR/REC-html40"><B><Font html:Color="#000000">Base de C·lculo da depreciaÁ„o </Font></B></ss:Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><ss:Data ss:Type="String"' +ENTER
	_cTxt += '      xmlns="http://www.w3.org/TR/REC-html40"><B><Font html:Color="#000000">Base LÌquida</Font></B></ss:Data></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:AutoFitHeight="0" ss:Height="22.5" ss:StyleID="s160">' +ENTER
	_cTxt += '    <Cell ss:MergeAcross="1" ss:StyleID="m413642520"><Data ss:Type="String">(a)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">(b)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">TI</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">CM</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">TUC</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">A1</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">A2</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">A3</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">A4</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">A5</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">A6</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">(d)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">(e)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s18"><Data ss:Type="String">(f)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><Data ss:Type="String">(g)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><Data ss:Type="String">(h)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">(i)=(g+h)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><Data ss:Type="String">(j)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><Data ss:Type="String">(k)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">(l)=(j+k)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">(m)=l/i</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">(n)=(g)-(j)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">(o)=(h)-(k)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s20"><Data ss:Type="String">(p) = (n+o)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><Data ss:Type="String">(q)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><Data ss:Type="String">(r)</Data></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s19"><Data ss:Type="String">(s)</Data></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:AutoFitHeight="0" ss:Height="22.5" ss:StyleID="s161">' +ENTER
	_cTxt += '    <Cell ss:MergeAcross="1" ss:StyleID="m413642440"><Data ss:Type="String">TOTAL GERAL</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s48"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s22"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s22"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s22"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER

	If _aTotGeral[05] > 0                                                                                    
		_aTotGeral[09] := (_aTotGeral[08]/_aTotGeral[05])*100           		//(m)=l/i
	EndIf

	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[03]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[04]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[05]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[06]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[07]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[08]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[09]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[10]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[11]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[12]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21"><Data ss:Type="Number">'+AllTrim(STR(_aTotGeral[13]))+'</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER

	/*_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=((RC[-1]/RC[-4])*100)"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=R[1]C+#REF!+#REF!+#REF!+#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=RC[-9]-R[1]C[-9]-#REF!-#REF!-#REF!"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s21" ss:Formula="=#REF!+#REF!-R[23]C[-2]"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER*/

	/*_cTxt += '   <Row ss:StyleID="s162">' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><Data ss:Type="String">1</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s37"><Data ss:Type="String">IntangÌveis</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=((RC[-1]/RC[-4])*100)"><Data' +ENTER
	_cTxt += '      ss:Type="Error">#REF!</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24" ss:Formula="=R[1]C+#REF!+#REF!"><Data ss:Type="Error">#REF!</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s127"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:Height="25.5" ss:StyleID="s162">' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><Data ss:Type="String">1.1</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s38"><Data ss:Type="String">Servidıes permanentes</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">24930</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">24930</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">24930</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">24930</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=R[1]C"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:StyleID="s162">' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><Data ss:Type="String">1.1.2</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s38"><Data ss:Type="String">Transmiss„o</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s51"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s50"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s25"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">24930</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">24930</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">24930</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">24930</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26" ss:Formula="=SUM(R[1]C:R[17]C)"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s26"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER*/

	FWrite( nHandlog , EncodeUTF8(_cTxt) )

	For _ny := 1 to Len(_aVetTxt)
		FWrite( nHandlog , EncodeUTF8(_aVetTxt[_ny]) )
		//	_cTxt +=_aVetTxt[_ny]
	Next _ny
	/*_cTxt += '   <Row ss:StyleID="s163">' +ENTER
	_cTxt += '    <Cell ss:StyleID="s27"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s39"><Data ss:Type="String">1233.2.01.01</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s56"><Data ss:Type="Number">58</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s57"><Data ss:Type="Number">28</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s55"><Data ss:Type="Number">999</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s55"><Data ss:Type="Number">205</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s55"><Data ss:Type="String">05</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s55"><Data ss:Type="String">00</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s55"><Data ss:Type="String">00</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s55"><Data ss:Type="String">00</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s55"><Data ss:Type="String">00</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s55"><Data ss:Type="String">00</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s27"><Data ss:Type="String">CONJUNTO DE SERVID’ES PERMANENTES DA ODI 04001 - LT 500KV SAMAMBAIA/ITUMBIARA</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s27"><Data ss:Type="Number">1</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s27"><Data ss:Type="String">UN</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">540</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-2]+RC[-1])"><Data ss:Type="Number">540</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-2]+RC[-1])"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s29" ss:Formula="=((RC[-1]/RC[-4])*100)"><Data' +ENTER
	_cTxt += '      ss:Type="Number">0</Data><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-7]-RC[-4])"><Data ss:Type="Number">540</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-7]-RC[-4])"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s29" ss:Formula="=(RC[-2]+RC[-1])"><Data ss:Type="Number">540</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s28"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s28"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s28"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER*/

	_cTxt := '   <Row ss:Height="25.5" ss:StyleID="s164">' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><Data ss:Type="String">8</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s43"><Data ss:Type="String">ObrigaÁıes Especiais Bruta</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s31"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s31"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s31"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:StyleID="s162">' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><Data ss:Type="String"></Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s37"><Data ss:Type="String">AmortizaÁ„o</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s49"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s23"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s24"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '   <Row ss:Height="25.5" ss:StyleID="s164">' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><Data ss:Type="String"></Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s43"><Data ss:Type="String">ObrigaÁıes Especiais</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s63"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s30"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s31"><Data ss:Type="Number">0</Data><NamedCell' +ENTER
	_cTxt += '      ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s31"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '    <Cell ss:StyleID="s31"><NamedCell ss:Name="_FilterDatabase"/></Cell>' +ENTER
	_cTxt += '   </Row>' +ENTER
	_cTxt += '  </Table>' +ENTER
	_cTxt += '  <WorksheetOptions xmlns="urn:schemas-microsoft-com:office:excel">' +ENTER
	_cTxt += '   <PageSetup>' +ENTER
	_cTxt += '    <Layout x:Orientation="Landscape"/>' +ENTER
	_cTxt += '    <Header x:Margin="0.31496062992125984"/>' +ENTER
	_cTxt += '    <Footer x:Margin="0.31496062992125984"/>' +ENTER
	_cTxt += '    <PageMargins x:Bottom="0.74803149606299213" x:Left="0.70866141732283472"' +ENTER
	_cTxt += '     x:Right="0.70866141732283472" x:Top="0.74803149606299213"/>' +ENTER
	_cTxt += '   </PageSetup>' +ENTER
	_cTxt += '   <Unsynced/>' +ENTER
	_cTxt += '   <Print>' +ENTER
	_cTxt += '    <FitWidth>0</FitWidth>' +ENTER
	_cTxt += '    <ValidPrinterInfo/>' +ENTER
	_cTxt += '    <PaperSizeIndex>8</PaperSizeIndex>' +ENTER
	_cTxt += '    <Scale>50</Scale>' +ENTER
	_cTxt += '    <HorizontalResolution>600</HorizontalResolution>' +ENTER
	_cTxt += '    <VerticalResolution>600</VerticalResolution>' +ENTER
	_cTxt += '   </Print>' +ENTER
	_cTxt += '   <Zoom>85</Zoom>' +ENTER
	_cTxt += '   <Selected/>' +ENTER
	_cTxt += '   <DoNotDisplayGridlines/>' +ENTER
	_cTxt += '   <TopRowVisible>10</TopRowVisible>' +ENTER
	_cTxt += '   <Panes>' +ENTER
	_cTxt += '    <Pane>' +ENTER
	_cTxt += '     <Number>3</Number>' +ENTER
	_cTxt += '     <ActiveRow>17</ActiveRow>' +ENTER
	_cTxt += '     <ActiveCol>1</ActiveCol>' +ENTER
	_cTxt += '    </Pane>' +ENTER
	_cTxt += '   </Panes>' +ENTER
	_cTxt += '   <ProtectObjects>False</ProtectObjects>' +ENTER
	_cTxt += '   <ProtectScenarios>False</ProtectScenarios>' +ENTER
	_cTxt += '  </WorksheetOptions>' +ENTER
	_cTxt += '  <AutoFilter x:Range="R9C1:R32C28"' +ENTER
	_cTxt += '   xmlns="urn:schemas-microsoft-com:office:excel">' +ENTER
	_cTxt += '  </AutoFilter>' +ENTER
	_cTxt += ' </Worksheet>' +ENTER
	_cTxt += '</Workbook>' +ENTER


	FWrite( nHandlog , EncodeUTF8(_cTxt) )

	nHandle := Ft_Fuse(_cArqRead , FC_NORMAL)
	If nHandle == -1
		MsgBox( _carquivo + ENTER + ;
		'Arquivo XML n„o pode ser aberto!' + ENTER + ;
		'Erro #' + alltrim( str( FError() )) )
		Return("") 
	EndIf        

	Ft_FGoTop()                                                         

	// Pega tÌtulos do CabeÁalho
	cLinha  := Ft_FReadLn()
	Ft_FSkip()

	_lPula := .T.

	/*Do While !Ft_FEof()       
	cLinha := Ft_FReadLn()  
	If AllTrim(cLinha) == '<Cell ss:StyleID="LINEARightMonetario"><Data ss:Type="String">(s)</Data></Cell>'
	cLinha := '    <Cell ss:StyleID="s73"><Data ss:Type="String">(s)</Data></Cell>' 
	_lPula := .F.
	EndIF           
	If !_lPula                        
	FWrite( nHandlog , cLinha + ENTER )	
	EndIf
	Ft_FSkip()

	// Gerar planilha exec = carga
	End*/

	FClose( nHandlog )  
	Ft_FUse( _cArqRead )
Return(_carquivo)      

Static Function fAtuTot(_cChave)
	Local _nPos := 0


	//nPos := Ascan( aViagem,{ |x| x[1]+x[2] = cCodMot+cCarga} )
	_nPos := aScan(_aTotVisao,{|x| x[1]+x[2] = _cChave})    //_cCONTAG+_cCTASUP
	If _nPos > 0
		_aTotVisao[_nPos][03] += _aTotConta[03]//(g) 
		_aTotVisao[_nPos][04] += _aTotConta[04]//(h)	
		_aTotVisao[_nPos][05] += _aTotConta[05]//(i)=(g+h)
		_aTotVisao[_nPos][06] += _aTotConta[06]//(j)	
		_aTotVisao[_nPos][07] += _aTotConta[07]//(k)
		_aTotVisao[_nPos][08] += _aTotConta[08]//(l)=(j+k)	
		_aTotVisao[_nPos][09] += _aTotConta[09]//(m)=l/i
		_aTotVisao[_nPos][10] += _aTotConta[10]//(n)=(g)-(j)
		_aTotVisao[_nPos][11] += _aTotConta[11]//(o)=(h)-(k)	
		_aTotVisao[_nPos][12] += _aTotConta[12]//(p) = (n+o)
		_aTotVisao[_nPos][13] += _aTotConta[13]//(q)	

	EndIF

	If !Empty(_aTotVisao[_nPos][02]) 
		_nPos := aScan(_aTotVisao,{|x| x[1] = _aTotVisao[_nPos][02]})
		If _nPos > 0
			fAtuTot(_aTotVisao[_nPos][1]+_aTotVisao[_nPos][2])
		EndIf
	EndIF

	Return()

	***********************************************
	* Funcao * fAtuTxt                            *
	***********************************************
Static Function fAtuTxt()


	For _nx:=1 to Len(_aTotVisao)                                                             
		if _aTotVisao[_nx][05] <> 0
			_aTotVisao[_nx][09] := (_aTotVisao[_nx][08]/_aTotVisao[_nx][05])*100
		EndIf
		For _ny := 1 to Len(_aVetTxt)
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[03]#",AllTrim(Str(_aTotVisao[_nx][03])))
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[04]#",AllTrim(Str(_aTotVisao[_nx][04])))
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[05]#",AllTrim(Str(_aTotVisao[_nx][05])))		
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[06]#",AllTrim(Str(_aTotVisao[_nx][06])))
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[07]#",AllTrim(Str(_aTotVisao[_nx][07])))
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[08]#",AllTrim(Str(_aTotVisao[_nx][08])))
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[09]#",AllTrim(Str(_aTotVisao[_nx][09])))	
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[10]#",AllTrim(Str(_aTotVisao[_nx][10])))
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[11]#",AllTrim(Str(_aTotVisao[_nx][11])))
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[12]#",AllTrim(Str(_aTotVisao[_nx][12])))						
			_aVetTxt[_ny] := Replace(_aVetTxt[_ny],"#"+_aTotVisao[_nx][1]+"[13]#",AllTrim(Str(_aTotVisao[_nx][13])))						
		Next _ny 
	Next _nx 

	/*	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[03]#",AllTrim(Str(_aTotVisao[_nx][03])))
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[04]#",AllTrim(Str(_aTotVisao[_nx][04])))
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[05]#",AllTrim(Str(_aTotVisao[_nx][05])))		
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[06]#",AllTrim(Str(_aTotVisao[_nx][06])))
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[07]#",AllTrim(Str(_aTotVisao[_nx][07])))
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[08]#",AllTrim(Str(_aTotVisao[_nx][08])))
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[09]#",AllTrim(Str(_aTotVisao[_nx][09])))	
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[10]#",AllTrim(Str(_aTotVisao[_nx][10])))
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[11]#",AllTrim(Str(_aTotVisao[_nx][11])))
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[12]#",AllTrim(Str(_aTotVisao[_nx][12])))						
	_cTxtL := Replace(_cTxtL,"#"+_aTotVisao[_nx][1]+"[13]#",AllTrim(Str(_aTotVisao[_nx][13])))						
	*/
Return()
