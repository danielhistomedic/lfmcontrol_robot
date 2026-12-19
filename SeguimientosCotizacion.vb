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
        html.AppendFormat("<div style='padding:0 0 20px;color:#103858;font-size:17px;line-height:1.7'><b>Seguimiento de partidas</b> &nbsp; {0} pendientes &bull; {1} con seguimiento<table width='100%' cellpadding='6' cellspacing='2' style='table-layout:fixed;margin-top:8px'><tr>", partidas.Rows.Count, partidas.Rows.Count - totales(0))
        For i As Integer = 0 To 4
            html.AppendFormat("<td align='center' bgcolor='#{0}' style='font-size:13px;line-height:1.35;overflow-wrap:anywhere;color:#123453'>{1}<br/><b style='font-size:23px'>{2}</b></td>", Fondos(i), Estados(i), totales(i))
        Next
        Return html.Append("</tr></table></div>").ToString()
    End Function

    Public Function DetalleHtml(partida As DataRow) As String
        Dim filas = DePartida(partida)
        Dim ultimo = filas.FirstOrDefault()
        If ultimo Is Nothing Then Return ""
        Dim indice = Estado(ultimo)
        Dim html As New StringBuilder()
        html.AppendFormat("<div style='background-color:#e9f9f8;padding:10px 14px;margin:0;color:#064c50;font-size:15px'><b>Historial de seguimiento ({0})</b> &nbsp; <span style='background-color:#{1};color:#122f48;font-weight:bold;padding:4px 9px;border-radius:12px'>{2}</span>", filas.Count(), Fondos(indice), Estados(indice))
        html.Append("<table class='historial' width='100%' cellpadding='0' cellspacing='0' style='margin-top:9px;line-height:1.45;text-align:left;color:#143454'>")
        For Each fila In filas
            Dim proxima = If(fila.IsNull("fecha_proximo_seguimiento"), "—", Convert.ToDateTime(fila("fecha_proximo_seguimiento")).ToString("dd/MM/yyyy"))
            Dim nota = WebUtility.HtmlEncode(fila("observacion").ToString()).Replace(vbCrLf, vbLf).Replace(vbLf, "<br/>")
            html.AppendFormat("<tr><td bgcolor='#ffffff' style='padding:10px 12px;border-bottom:2px solid #bde7e4'><div style='font-size:13px;color:#20546a'><b>Fecha</b> &nbsp;{0:dd/MM/yyyy HH:mm} &nbsp; &bull; &nbsp; <b>Usuario</b> &nbsp;{1}</div>", fila("fchregistro"), WebUtility.HtmlEncode(fila("usuario").ToString()))
            html.AppendFormat("<div class='nota' style='font-size:16px;margin-top:5px;overflow-wrap:anywhere'><span style='font-size:13px;color:#006860'>Observación</span><br/><b>{0}</b></div></td>", nota)
            html.AppendFormat("<td width='25%' align='center' bgcolor='#ffffff' style='padding:10px;border-bottom:2px solid #bde7e4;color:#064c50;font-size:13px'>Próximo seguimiento<br/><b style='font-size:16px'>{0}</b></td></tr>", proxima)
        Next
        Return html.Append("</table></div>").ToString()
    End Function
End Class
