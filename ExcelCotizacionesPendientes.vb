Imports System.Data
Imports System.IO
Imports System.IO.Compression
Imports System.Xml.Linq
Imports <xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">

Friend Module ExcelCotizacionesPendientes
    Public Const TipoExcel As String = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"

    Public Function CrearExcelPendientes(partidas As DataTable, tipoNotificacion As String, historial As SeguimientosCotizacion) As Byte()
        Dim diversos As Boolean = String.Equals(tipoNotificacion, "Diversos", StringComparison.OrdinalIgnoreCase)
        Dim referencia = If(diversos, "folio_cotizacion", "oportunidad_flowserve")
        Dim grupos = partidas.Rows.Cast(Of DataRow)().GroupBy(Function(r) Convert.ToInt64(r("venta_id"))).
            OrderBy(Function(g) g.First()("proyecto_id").ToString()).ThenBy(Function(g) g.Key).ToList()
        Dim datos = <sheetData/>
        Dim combinadas = <mergeCells/>
        Dim fechaCorte As Date = historial.Corte
        Dim camposCliente = {"Tipo de cliente", "Clasificación del cliente", "Entidad"}
        Dim anchosCliente = {26, 24, 35}
        Dim titulos = {"Proyecto", "Solicitud", "Fecha", "Días hábiles sin cotizar", "Partida", "Núm. de parte", "Cantidad", "Unidad",
                       "Descripción", "Descripción adicional", "Proveedor", If(diversos, "Folio de cotización", "Oportunidad Flowserve"), "Código proveedor", "Material", "Clasificación del proyecto",
                       "Seguimientos", "Último seguimiento", "Usuario", "Última observación", "Próximo seguimiento", "Estatus seguimiento"}
        Dim anchos = {20, 19, 15, 17, 13, 24, 14, 12, 64, 46, 35, 25, 23, 20, 26, 17, 23, 30, 60, 20, 21}
        titulos = titulos.Concat(camposCliente).ToArray()
        anchos = anchos.Concat(anchosCliente).ToArray()
        Dim columnas = <cols/>
        Dim cabecera = <row r="2" ht="32" customHeight="1"/>
        For i As Integer = 0 To titulos.Length - 1
            columnas.Add(<col min=<%= i + 1 %> max=<%= i + 1 %> width=<%= anchos(i) %> customWidth="1"/>)
            cabecera.Add(Texto(titulos(i), 2))
        Next

        Dim titulo = String.Format("{0}   |   Partidas pendientes de cotizar     •     {1:dd/MM/yyyy}     •     {2} proyectos     •     {3} partidas",
                                   tipoNotificacion.ToUpperInvariant(), fechaCorte, grupos.Count, partidas.Rows.Count)
        datos.Add(<row r="1" ht="34" customHeight="1"><%= Texto(titulo, 1) %></row>, cabecera)
        Dim datosFiltrables As New XElement(datos)
        Dim numeroFiltrable As Integer = 2
        combinadas.Add(<mergeCell ref="A1:X1"/>)
        Dim numero As Integer = 2
        Dim columnasHist = <cols/>
        Dim cabeceraHist = <row r="2" ht="32" customHeight="1"/>
        Dim nombresHist = {"Proyecto", "Solicitud", "Partida", "Descripción", "Núm. de parte", "Fecha de registro", "Usuario", "Observación", "Próximo seguimiento", "Tipo"}
        Dim anchosHist = {20, 20, 16, 64, 24, 24, 30, 68, 21, 16}
        Dim ultimaColumnaHist = If(diversos, "N", "M")
        If diversos Then
            nombresHist = nombresHist.Concat({"Proveedor"}).ToArray()
            anchosHist = anchosHist.Concat({35}).ToArray()
        End If
        nombresHist = nombresHist.Concat(camposCliente).ToArray()
        anchosHist = anchosHist.Concat(anchosCliente).ToArray()
        For i As Integer = 0 To nombresHist.Length - 1
            columnasHist.Add(<col min=<%= i + 1 %> max=<%= i + 1 %> width=<%= anchosHist(i) %> customWidth="1"/>)
            cabeceraHist.Add(Texto(nombresHist(i), 2))
        Next
        Dim datosHist = <sheetData><%= cabeceraHist %></sheetData>
        Dim numeroHist As Integer = 2
        For Each grupo In grupos
            Dim primera = grupo.First()
            Dim folio = primera("proyecto_id").ToString().Trim()
            If folio = "" Then folio = "ID " & grupo.Key.ToString()
            Dim resumen = String.Format("{0}   |   {1} partidas   |   {2}   •   {3}", folio, grupo.Count(), primera("cliente_nombre"), primera("proyecto_titulo"))
            numero += 1
            datos.Add(<row r=<%= numero %> ht="40" customHeight="1"><%= Texto(resumen, 3) %></row>)
            combinadas.Add(<mergeCell ref=<%= "A" & numero & ":X" & numero %>/>)

            For Each r In grupo.OrderBy(Function(x) x("folio_solicitud").ToString()).ThenBy(Function(x) Convert.ToInt64(x("detalle_id")))
                numero += 1
                Dim fila = <row r=<%= numero %> outlineLevel="1"/>
                fila.Add(Texto(folio), Texto(r("folio_solicitud")))
                If r.IsNull("fecha_solicitud") Then
                    fila.Add(Texto(""), Texto("Sin fecha"))
                Else
                    Dim fechaSolicitud As Date = Convert.ToDateTime(r("fecha_solicitud")).Date
                    Dim dias As Integer = Funciones.CalcularDiasHabiles(fechaSolicitud, fechaCorte)
                    fila.Add(<c s="4"><v><%= fechaSolicitud.ToOADate() %></v></c>, <c s="5"><v><%= dias %></v></c>)
                End If
                fila.Add(Texto(r("partida_num")), Texto(r("num_parte")),
                         <c s="5"><v><%= Convert.ToDecimal(r("cantidad")) %></v></c>, Texto(r("unidad")),
                         Texto(r("descripcion_proveedor"), 6), Texto(r("descripcion_adicional"), 6), Texto(r("proveedor_nombre")),
                         Texto(r(referencia)), Texto(r("codigo_proveedor")), Texto(r("ccvematerial")), Texto(r("clasificacion_nombre")))
                Dim registros = historial.DePartida(r)
                Dim ultimo = registros.FirstOrDefault()
                Dim estado = historial.Estado(ultimo)
                fila.Add(<c s="5"><v><%= registros.Count() %></v></c>)
                If ultimo Is Nothing Then
                    fila.Add(Texto(""), Texto(""), Texto(""), Texto(""))
                Else
                    fila.Add(FechaSeguimiento(ultimo, "fchregistro", 7), Texto(ultimo("usuario")), Texto(ultimo("observacion"), 6),
                             FechaSeguimiento(ultimo, "fecha_proximo_seguimiento", 4))
                End If
                fila.Add(Texto(SeguimientosCotizacion.Estados(estado), 8 + estado))
                For Each registro In registros
                    numeroHist += 1
                    Dim detalle = <row r=<%= numeroHist %>/>
                    detalle.Add(Texto(folio), Texto(r("folio_solicitud")), Texto(r("partida_num")), Texto(r("descripcion_proveedor"), 6), Texto(r("num_parte")),
                                FechaSeguimiento(registro, "fchregistro", 7), Texto(registro("usuario")), Texto(registro("observacion"), 6),
                                FechaSeguimiento(registro, "fecha_proximo_seguimiento", 4), Texto(If(Convert.ToBoolean(registro("masivo")), "Masivo", "Individual")))
                    If diversos Then detalle.Add(Texto(r("proveedor_nombre")))
                    AgregarDatosCliente(detalle, r)
                    datosHist.Add(detalle)
                Next
                AgregarDatosCliente(fila, r)
                datos.Add(fila)
                ' Solo las partidas forman parte del rango ordenable, sin subtotales ni esquemas.
                numeroFiltrable += 1
                datosFiltrables.Add(<row r=<%= numeroFiltrable %>><%= fila.Elements() %></row>)
            Next
        Next

        Dim vistas = <sheetViews><sheetView workbookViewId="0" showGridLines="0">
                         <pane ySplit="2" topLeftCell="A3" activePane="bottomLeft" state="frozen"/>
                     </sheetView></sheetViews>
        Dim hoja = <worksheet>
                       <sheetPr><outlinePr summaryBelow="0"/></sheetPr>
                       <%= vistas %>
                       <%= columnas %>
                       <%= datos %>
                       <%= combinadas %>
                   </worksheet>
        Dim filtrable = <worksheet>
                            <%= vistas %>
                            <%= columnas %>
                            <%= datosFiltrables %>
                            <autoFilter ref=<%= "A2:X" & numeroFiltrable %>/>
                            <mergeCells><mergeCell ref="A1:X1"/></mergeCells>
                        </worksheet>
        Dim tituloHist = String.Format("{0}   |   Historial de seguimiento   •   {1:dd/MM/yyyy}   •   {2} registros", tipoNotificacion.ToUpperInvariant(), fechaCorte, numeroHist - 2)
        datosHist.AddFirst(<row r="1" ht="34" customHeight="1"><%= Texto(tituloHist, 1) %></row>)
        Dim hojaHist = <worksheet>
                           <%= vistas %>
                           <%= columnasHist %>
                           <%= datosHist %>
                           <autoFilter ref=<%= "A2:" & ultimaColumnaHist & numeroHist %>/>
                           <mergeCells><mergeCell ref=<%= "A1:" & ultimaColumnaHist & "1" %>/></mergeCells>
                       </worksheet>
        Using salida As New MemoryStream()
            Using zip As New ZipArchive(salida, ZipArchiveMode.Create, True)
                Escribir(zip, "[Content_Types].xml",
                    <Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
                        <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
                        <Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>
                        <Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>
                        <Override PartName="/xl/worksheets/sheet2.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>
                        <Override PartName="/xl/worksheets/sheet3.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>
                        <Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>
                    </Types>)
                Escribir(zip, "_rels/.rels",
                    <Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
                        <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>
                    </Relationships>)
                Escribir(zip, "xl/workbook.xml",
                    <workbook xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">
                        <sheets>
                            <sheet name="Por proyecto" sheetId="1" r:id="rId1"/>
                            <sheet name="Filtrable" sheetId="2" r:id="rId2"/>
                            <sheet name="Historial de seguimiento" sheetId="3" r:id="rId4"/>
                        </sheets>
                    </workbook>)
                Escribir(zip, "xl/_rels/workbook.xml.rels",
                    <Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
                        <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/>
                        <Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet2.xml"/>
                        <Relationship Id="rId4" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet3.xml"/>
                        <Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>
                    </Relationships>)
                Escribir(zip, "xl/styles.xml", Estilos())
                Escribir(zip, "xl/worksheets/sheet1.xml", hoja)
                Escribir(zip, "xl/worksheets/sheet2.xml", filtrable)
                Escribir(zip, "xl/worksheets/sheet3.xml", hojaHist)
            End Using
            Return salida.ToArray()
        End Using
    End Function

    Private Sub AgregarDatosCliente(fila As XElement, partida As DataRow)
        For Each campo In {"tipo_cliente", "clasificacion_cliente", "entidad_cliente"}
            Dim valor = partida(campo).ToString().Trim()
            fila.Add(Texto(If(valor.Length = 0, "Sin registrar", valor)))
        Next
    End Sub

    Private Function FechaSeguimiento(fila As DataRow, campo As String, estilo As Integer) As XElement
        If fila.IsNull(campo) Then Return Texto("")
        Return <c s=<%= estilo %>><v><%= Convert.ToDateTime(fila(campo)).ToOADate() %></v></c>
    End Function

    Private Function Texto(valor As Object, Optional estilo As Integer = 0) As XElement
        ' Los códigos y folios se conservan como texto, incluidos sus ceros iniciales.
        Dim contenido = System.Text.RegularExpressions.Regex.Replace(valor.ToString(), "[\x00-\x08\x0B\x0C\x0E-\x1F]", "")
        Return <c t="inlineStr" s=<%= estilo %>><is><t xml:space="preserve"><%= contenido %></t></is></c>
    End Function

    Private Sub Escribir(zip As ZipArchive, ruta As String, elemento As XElement)
        Using flujo = zip.CreateEntry(ruta).Open()
            elemento.Save(flujo, SaveOptions.DisableFormatting)
        End Using
    End Sub

    Private Function Estilos() As XElement
        Return <styleSheet>
                   <numFmts count="2"><numFmt numFmtId="164" formatCode="dd/mm/yyyy"/><numFmt numFmtId="165" formatCode="dd/mm/yyyy hh:mm"/></numFmts>
                   <fonts count="4">
                       <font><sz val="10"/><color rgb="FF1E293B"/><name val="Aptos"/></font>
                       <font><b/><sz val="14"/><color rgb="FFFFFFFF"/><name val="Aptos"/></font>
                       <font><b/><sz val="10"/><color rgb="FFFFFFFF"/><name val="Aptos"/></font>
                       <font><b/><sz val="11"/><color rgb="FF17365D"/><name val="Aptos"/></font>
                   </fonts>
                   <fills count="10">
                       <fill><patternFill patternType="none"/></fill>
                       <fill><patternFill patternType="gray125"/></fill>
                       <fill><patternFill patternType="solid"><fgColor rgb="FF17365D"/></patternFill></fill>
                       <fill><patternFill patternType="solid"><fgColor rgb="FF2257A0"/></patternFill></fill>
                       <fill><patternFill patternType="solid"><fgColor rgb="FFDBEAFE"/></patternFill></fill>
                       <%= SeguimientosCotizacion.Fondos.Select(Function(color) <fill><patternFill patternType="solid"><fgColor rgb=<%= "FF" & color %>/></patternFill></fill>) %>
                   </fills>
                   <borders count="2"><border/><border><bottom style="thin"><color rgb="FFE2E8F0"/></bottom></border></borders>
                   <cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs>
                   <cellXfs count="13">
                       <xf fontId="0" fillId="0" borderId="1" xfId="0" applyAlignment="1"><alignment vertical="center" horizontal="center" wrapText="1"/></xf>
                       <xf fontId="1" fillId="2" borderId="0" xfId="0" applyAlignment="1"><alignment vertical="center" indent="1" horizontal="left"/></xf>
                       <xf fontId="2" fillId="3" borderId="0" xfId="0" applyAlignment="1"><alignment vertical="center" horizontal="center" wrapText="1"/></xf>
                       <xf fontId="3" fillId="4" borderId="0" xfId="0" applyAlignment="1"><alignment vertical="center" horizontal="left" indent="1" wrapText="1"/></xf>
                       <xf fontId="0" fillId="0" borderId="1" xfId="0" numFmtId="164" applyNumberFormat="1" applyAlignment="1"><alignment vertical="center" horizontal="center"/></xf>
                       <xf fontId="0" fillId="0" borderId="1" xfId="0" numFmtId="0" applyAlignment="1"><alignment vertical="center" horizontal="center"/></xf>
                       <xf fontId="0" fillId="0" borderId="1" xfId="0" applyAlignment="1"><alignment vertical="center" horizontal="left" wrapText="1"/></xf>
                       <xf fontId="0" fillId="0" borderId="1" xfId="0" numFmtId="165" applyNumberFormat="1" applyAlignment="1"><alignment vertical="center" horizontal="center"/></xf>
                       <%= Enumerable.Range(5, 5).Select(Function(i) <xf fontId="0" fillId=<%= i %> borderId="1" xfId="0" applyFill="1" applyAlignment="1"><alignment vertical="center" horizontal="center" wrapText="1"/></xf>) %>
                   </cellXfs>
                   <cellStyles count="1"><cellStyle name="Normal" xfId="0" builtinId="0"/></cellStyles>
               </styleSheet>
    End Function
End Module
