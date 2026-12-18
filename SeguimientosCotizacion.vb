Imports System.Data
Imports System.Net
Imports System.Text
Imports MySqlConnector

Friend Class SeguimientosCotizacion
    Public ReadOnly Corte As Date = Date.Today
    Private ReadOnly registros As ILookup(Of Long, DataRow)
    Public Shared ReadOnly Estados As String() = {"Sin seguimiento", "Sin programación", "Vencido", "Para hoy", "Programado"}
    Public Shared ReadOnly Fondos As String() = {"E2E8F0", "DBEAFE", "FECACA", "FEF3C7", "BBF7D0"}

    Public Sub New(conexion As MySqlConnection, partidas As DataTable)
        Dim datos As New DataTable()
        Dim ids = partidas.Rows.Cast(Of DataRow)().Select(Function(r) Convert.ToInt64(r("detalle_id"))).Distinct().ToArray()
        For inicio As Integer = 0 To ids.Length - 1 Step 500
            Using cmd As New MySqlCommand()
                cmd.Connection = conexion
                Dim nombres As New List(Of String)()
                For Each id In ids.Skip(inicio).Take(500)
                    Dim parametro = "@d" & nombres.Count
                    nombres.Add(parametro)
                    cmd.Parameters.AddWithValue(parametro, id)
                Next
                cmd.CommandText = "SELECT s.cotizacion_detalle_id,s.fchregistro,s.observacion,s.fecha_proximo_seguimiento,s.masivo," &
                    "COALESCE(NULLIF(TRIM(CONCAT_WS(' ',m.cnombre,m.cpriapellido,m.csegapellido)),''),s.ccveusuario) AS usuario " &
                    "FROM tb_compras_cotizaciones_detalle_seguimiento s LEFT JOIN cat_medico m ON m.ccvemedico=s.ccveusuario " &
                    "WHERE s.confirmado=1 AND s.cotizacion_detalle_id IN (" & String.Join(",", nombres) & ") ORDER BY s.id DESC"
                Using adaptador As New MySqlDataAdapter(cmd)
                    adaptador.Fill(datos)
                End Using
            End Using
        Next
        registros = datos.Rows.Cast(Of DataRow)().ToLookup(Function(r) Convert.ToInt64(r("cotizacion_detalle_id")))
    End Sub

    Public Function DePartida(partida As DataRow) As IEnumerable(Of DataRow)
        Return registros(Convert.ToInt64(partida("detalle_id")))
    End Function

    Public Function Estado(ultimo As DataRow) As Integer
        If ultimo Is Nothing Then Return 0
        If ultimo.IsNull("fecha_proximo_seguimiento") Then Return 1
        Dim fecha = Convert.ToDateTime(ultimo("fecha_proximo_seguimiento")).Date
        Return If(fecha < Corte, 2, If(fecha = Corte, 3, 4))
    End Function

    Public Function ResumenHtml(partidas As DataTable) As String
        Dim totales(4) As Integer
        For Each fila As DataRow In partidas.Rows
            totales(Estado(DePartida(fila).FirstOrDefault())) += 1
        Next
        Dim html As New StringBuilder()
        html.AppendFormat("<div style='padding:12px;color:#17365d'><b>Seguimiento de partidas</b> &nbsp; {0} pendientes &bull; {1} con seguimiento<table width='100%' cellpadding='6'><tr>", partidas.Rows.Count, partidas.Rows.Count - totales(0))
        For i As Integer = 0 To 4
            html.AppendFormat("<td align='center' bgcolor='#{0}' style='font-size:12px;color:#17365d'>{1}<br/><b>{2}</b></td>", Fondos(i), Estados(i), totales(i))
        Next
        Return html.Append("</tr></table></div>").ToString()
    End Function

    Public Function DetalleHtml(partida As DataRow) As String
        Dim filas = DePartida(partida)
        Dim ultimo = filas.FirstOrDefault()
        If ultimo Is Nothing Then Return ""
        Dim indice = Estado(ultimo)
        Dim html As New StringBuilder()
        html.AppendFormat("<tr><td colspan='5' style='padding:8px 14px;color:#17365d;background:#f1f5f9'><b>Historial de seguimiento ({0})</b> &nbsp; <span style='background:#{1};padding:3px 6px'>{2}</span>", filas.Count(), Fondos(indice), Estados(indice))
        html.Append("<table width='100%' cellpadding='5' style='font-size:12px;text-align:left;color:#334155'><tr><th>Fecha</th><th>Usuario</th><th>Observación</th><th>Próximo seguimiento</th></tr>")
        For Each fila In filas
            Dim proxima = If(fila.IsNull("fecha_proximo_seguimiento"), "—", Convert.ToDateTime(fila("fecha_proximo_seguimiento")).ToString("dd/MM/yyyy"))
            Dim nota = WebUtility.HtmlEncode(fila("observacion").ToString()).Replace(vbCrLf, vbLf).Replace(vbLf, "<br/>")
            html.AppendFormat("<tr bgcolor='#ffffff'><td>{0:dd/MM/yyyy HH:mm}</td><td>{1}</td><td style='word-break:break-word'>{2}</td><td>{3}</td></tr>", fila("fchregistro"), WebUtility.HtmlEncode(fila("usuario").ToString()), nota, proxima)
        Next
        Return html.Append("</table></td></tr>").ToString()
    End Function
End Class
