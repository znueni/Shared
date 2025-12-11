Imports System.Collections, System.IO, System.Reflection
Public Class JsonObject
	'  Copyright (c) Sebastian Welter, 2020 
	'  This program is free software: you can redistribute it and/or modify it under the terms of the GNU General Public License as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
	'  This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
#Region "Constants for characters"
	Private Const CURLY_BRACKET_OPEN As Integer = 123  ' AscW("{")
	Private Const CURLY_BRACKET_CLOSE As Integer = 125 ' AscW("}")
	Private Const SQUARE_BRACKET_OPEN As Integer = 91  ' AscW("[")
	Private Const SQUARE_BRACKET_CLOSE As Integer = 93 ' AscW("]")
	Private Const BRACKET_OPEN As Integer = 91 'nicht 40!         ' AscW("(")
	Private Const BRACKET_CLOSE As Integer = 93 ' ncith 41        ' AscW(")")
	Private Const COMMA As Integer = 44                ' AscW(",")
	Private Const DOUBLE_QUOTE As Integer = 34         ' AscW("""")
	Private Const SINGLE_QUOTE As Integer = 39         ' AscW("'")
	Private Const BACKSLASH As Integer = 92            ' AscW("\")
	Private Const FORWARDSLASH As Integer = 47         ' AscW("/")
	Private Const COLON As Integer = 58                ' AscW(":")
	Private Const SPACE As Integer = 32                ' AscW(" ")
	Private Const ASTERIX As Integer = 42              ' AscW("*")
	Private Const CR As Integer = 13                 ' AscW("vbcr")
	Private Const LF As Integer = 10                 ' AscW("vblf")
	Private Const TAB As Integer = 9                 ' AscW("vbTab")
	Private Const CRLF As Integer = 13               ' AscW("vbcrlf")
	Private Const CHR_b As Integer = 98                ' AscW("b")  
	Private Const CHR_f As Integer = 102               ' AscW("f")
	Private Const CHR_n As Integer = 110               ' AscW("n")
	Private Const CHR_r As Integer = 114               ' AscW("r"
	Private Const CHR_t As Integer = 116               ' AscW("t"))
	Private Const CHR_u As Integer = 117               ' AscW("u")
#End Region

	Private ReadOnly json As StreamReader, datastream As Stream
	Public ReadOnly mypath As String 'current location if we are in a nested object, for debugging/exception purposes
	Public ReadOnly objectstartpositioninstream As Integer

	Public ReadOnly Types As New Dictionary(Of String, Typ) 'enhält den Typ jedes Data-Objects
	Public ReadOnly Strings As New Dictionary(Of String, String) 'enthlät alle Datenpunkte
	Private ReadOnly ContainsEscapes As New HashSet(Of String) 'enthält den key wenn der datenpunkt ein Escape chat enthielt
	Public ReadOnly Arrays As New Dictionary(Of String, IList)
	Public ReadOnly Objects As New Dictionary(Of String, JsonObject)
	Public ReadOnly AllObjects As New List(Of JsonObject) 'Zusätzlich nochmal alle Objekte damit mal durch-enumen kann

	Public Sub New(JsonData As Stream, Encoding As Text.Encoding, FirstBraketAlreadyRead As Boolean, Optional Seek As Boolean = False, Optional SeektoPosition As Integer = 0, Optional AcceptMaxBlanksBeforeStart As Byte = 100, Optional AutoLoad As Boolean = True)
		datastream = JsonData
		If Seek Then datastream.Seek(SeektoPosition, SeekOrigin.Begin)
		json = New StreamReader(datastream, Encoding)
		If FirstBraketAlreadyRead = False Then
			Dim stopper As Integer = 0
			Do
				SeektoPosition += 1
				Select Case json.Read()
					Case CURLY_BRACKET_OPEN : Exit Do
					Case BRACKET_OPEN : Throw New ArgumentException("I can only handle JSON objects. Not JSON arrays!")
				End Select
				stopper += 1
				If SeektoPosition > AcceptMaxBlanksBeforeStart Then Throw New Exception("I did not encounter a { char within the first " & AcceptMaxBlanksBeforeStart)
			Loop
		End If
		If AutoLoad Then LoadJson()
	End Sub
	Private Sub New(json As StreamReader, path As String)
		Me.json = json : Me.datastream = json.BaseStream : mypath = path
		objectstartpositioninstream = json.BaseStream.Position
		LoadJson()
	End Sub

	Public Sub LoadJson()
		Dim Stringmode As Boolean = False, c As Integer = -1, key As String = "", Quotation As Integer, IsKey As Boolean = True, Data As String = "", readdata As Boolean = False
		Try
			Do Until json.EndOfStream
				c = json.Read
				If c = -1 Then Exit Do
				'the first char of the object "{" has already been read!

				If Stringmode Then 'wir sind am einlesen eines strings
					If IsKey Then 'wir lesen key-namen ein
						Select Case c
							Case BACKSLASH : json.Read() 'just skip one - we do not expect escaped chars in the key name!
							Case Quotation 'end of key name
								IsKey = False
								Stringmode = False
							Case Else : key &= Char.ConvertFromUtf32(c)
						End Select

					Else 'not key=data
						Select Case c
							Case BACKSLASH 'need to avoid running into \"
								Data &= Char.ConvertFromUtf32(c)
								c = json.Read()
								Data &= Char.ConvertFromUtf32(c)
								If ContainsEscapes.Contains(key) = False Then ContainsEscapes.Add(key)
							Case Quotation 'finished
								Strings.Add(key, Data)
								key = "" : Data = ""
								Stringmode = False
								IsKey = True 'next piece is a key
							Case Else
								Data &= Char.ConvertFromUtf32(c)
						End Select
					End If

				ElseIf c = COMMA Then
					If key > "" Then 'if it was a "string" before, key was nulled after adding it to Values
						Strings.Add(key, Data.Trim)
						key = "" : Data = "" : readdata = False
					End If

				ElseIf readdata Then
					If c = CURLY_BRACKET_CLOSE Then 'reached end of data read and object
						Strings.Add(key, Data.Trim)
						Exit Do
					Else
						Data &= Char.ConvertFromUtf32(c)
					End If

				ElseIf c = DOUBLE_QUOTE Or c = SINGLE_QUOTE Then 'wir encountern den Beginn eines String - und es ist zwingend ein key, denn data holen wir bei COLON
					Stringmode = True
					Quotation = c
					IsKey = True 'brauche ich das?

				ElseIf c = COLON Then ': -> wir fangen einen neuen Datenpunkt an
					IsKey = False 'brauchen wir glaub ich nicht
					Do
						c = json.Read
						Select Case c
							Case SPACE, CR, LF 'loop on, when we on spaces

							Case DOUBLE_QUOTE, SINGLE_QUOTE 'data is a string 
								Types.Add(key, Typ.Stringvalue)
								Quotation = c
								Stringmode = True
								Data = "" 'brauch ich wohl net
								Exit Do

							Case CURLY_BRACKET_OPEN 'data is an object
								'read object in a new class and assign the result directly
								Types.Add(key, Typ.Object)
								Objects.Add(key, New JsonObject(json, mypath & "\" & key))
								AllObjects.Add(Objects(key))
								key = ""
								Exit Do

							Case BRACKET_OPEN
								ReadArray(c, key)
								key = ""
								Exit Do

							Case Else
								Types.Add(key, Typ.Value)
								Data = Char.ConvertFromUtf32(c)
								readdata = True
								Exit Do
						End Select
					Loop

				ElseIf c = CURLY_BRACKET_CLOSE Then '}
					key = "" : Data = ""
					Exit Do

					'elseIf  -- comments handling

				End If
			Loop
		Catch ex As Exception
			Throw New JsonParseException($"Json parsing failed in {mypath}.", ex, mypath, Stringmode, c, Data)
		End Try
		If json.EndOfStream And c <> CURLY_BRACKET_CLOSE Then Throw New Exception("I hit an unexpected END-OF-STREAM ") 'we should never meeting end of stream unless we are at the closing braket
	End Sub

	Private Sub ReadArray(ByRef c As Integer, ByRef key As String)
		Dim subtype As Typ = Typ.ArrayValues, reading As Boolean = False, data As String = "", list As IList = Nothing, Quotation As Integer, StringMode As Boolean = False
		Do
			c = json.Read
			If c = -1 Then Throw New Exception("I hit an unexpected END-OF-STREAM ")

			If reading Then 'we are reading a value
				If (StringMode And c = Quotation) Or (Not StringMode And (c = COMMA Or c = BRACKET_CLOSE)) Then
					'entweder String-Ende mit " oder bei non-string das Komma oder die Braketclose
					If list Is Nothing Then list = New List(Of String)
					list.Add(data)
					reading = False : StringMode = False
					If c = BRACKET_CLOSE Then
						Arrays.Add(key, list)
						Types.Add(key, subtype)
						Exit Sub
					End If
				Else
					data &= Char.ConvertFromUtf32(c)
				End If

			Else 'we are not reading data right now

				If c = CURLY_BRACKET_OPEN Then 'the array contains objects
					If list Is Nothing Then
						list = New List(Of JsonObject)
						subtype = Typ.ArrayObjects
					End If
					list.Add(New JsonObject(json, mypath & "\" & key & "[]"))

				ElseIf c = SINGLE_QUOTE Or c = DOUBLE_QUOTE Then 'we are hitting a begin of a string
					reading = True
					StringMode = True
					Quotation = c
					data = ""
					subtype = Typ.ArrayStrings

				ElseIf c = BRACKET_CLOSE Then
					Arrays.Add(key, list)
					Types.Add(key, subtype)
					Exit Sub

				ElseIf reading = False And StringMode = False And c = COMMA Then

				Else
					Dim s As Char = Char.ConvertFromUtf32(c)
					If Char.IsWhiteSpace(s) = False Then 'wir kommen an das erste inhaltszeichen
						subtype = Typ.ArrayValues
						reading = True
						data = s
						StringMode = False
					End If 'bei whitespace just move on

				End If

			End If
		Loop
	End Sub

	Public ReadOnly Property Data(Keyname As String) As String
		Get
			If ContainsEscapes.Contains(Keyname) Then
				Dim sb As New Text.StringBuilder(Strings(Keyname))
				For i As Integer = 0 To sb.Length - 1
					If sb.Chars(i) = "\" Then
						Dim val As String = ""
						Select Case sb.Chars(i + 1)
							Case "b" : val = vbBack
							Case "f" : val = vbFormFeed
							Case "n" : val = LF
							Case "r" : val = CR
							Case "t" : val = TAB
							Case "\", """", "'", "/" : val = sb.Chars(i + 1)
						End Select
						sb.Remove(i, 2)
						sb.Insert(i, val)
						i += 1
					End If
				Next
				Return sb.ToString()
			Else
				Return Strings(Keyname)
			End If
		End Get
	End Property

	Public Function GetPath(path As String, Optional Path_Seperator As Char = "."c) As String
		If path.Contains(Path_Seperator) = False Then Return Data(path)
		Dim p() As String = path.Split("."), Obj As JsonObject = Me
		For i As Integer = 0 To p.Length - 2
			Obj = Obj.Objects(p(i))
		Next
		Return Obj.Data(p(p.Length - 1))
	End Function

	Public Function HasKey(keyname As String) As Boolean
		Return Types.ContainsKey(keyname)
	End Function

	Public ReadOnly Property LocalKeys As String()
		Get
			Return Types.Keys.ToArray()
		End Get
	End Property

	Public Enum Typ As Byte
		Stringvalue
		Value
		ArrayValues
		ArrayStrings
		ArrayObjects
		[Object]
	End Enum

	Public Class JsonParseException
		Inherits Exception
		Public Path As String, Stringmode As Boolean, C As Integer, LastData As String
		Public Sub New(Msg As String, Ex As Exception, path As String, stringmode As Boolean, c As Integer, LastData As String)
			MyBase.New(Msg, Ex)
			Me.Path = path : Me.Stringmode = stringmode : Me.C = c : Me.LastData = LastData
		End Sub
	End Class
End Class

'Public Function GetPath(Of T As Structure)(path As String, Optional pathseperator As Char = "."c) As T
'    If path.Contains(pathseperator) = False Then Return GetLocal(Of T)(path)
'    Dim p() As String = path.Split("."), Obj As JsonObject = Me
'    For i As Integer = 0 To p.Length - 2
'        Obj = Obj.Objects(p(i))
'    Next
'    Return Obj.GetLocal(Of T)(p(p.Length - 1))
'End Function

'Private ReadOnly type_generic_parsers As New Dictionary(Of Type, Object)(10)
'Public Function GetLocal(Of Typ As Structure)(keyname As String) As Typ
'    Dim t As Type = GetType(Typ), valTyp As JsonObject.Typ
'    Try
'        valTyp = Types(keyname)
'    Catch ex As KeyNotFoundException
'        Throw New Exception($"{keyname} is not present as key in this JSON object.", ex)
'    End Try
'    Select Case valTyp
'        Case JsonObject.Typ.ArrayObjects
'            Return Convert.ChangeType(Me.Arrays(keyname), t)
'        Case JsonObject.Typ.ArrayStrings, JsonObject.Typ.ArrayValues
'            Return Convert.ChangeType(Me.Arrays(keyname), t)
'        Case JsonObject.Typ.Object
'            Return Convert.ChangeType(Me.Objects(keyname), t)
'        Case Else
'            If Not Me.type_generic_parsers.ContainsKey(t) Then
'                Me.type_generic_parsers.Add(t, t.GetMethod("Parse", (New Type() {GetType(String)})))
'            End If
'            Try
'                Return DirectCast(Me.type_generic_parsers(t), Func(Of String, Typ)).Invoke(Me.Strings(keyname))
'            Catch ex As KeyNotFoundException
'                Throw New Exception($"{keyname} cannot be found in the data dictionary", ex)
'            Catch ex As Exception
'                Throw New Exception($"{keyname}'s value ('{Me.Strings(keyname)}') cannot be parse with {t.Name}.Parse(string): {ex.Message}", ex)
'            End Try
'    End Select
'End Function

'Public Function TryGetLocal(Of Typ As Structure)(keyname As String, DefaultReturn As Object) As Typ
'    Try
'        Return GetLocal(Of Typ)(keyname)
'    Catch ex As Exception
'        Return DefaultReturn
'    End Try
'End Function
'Public Function TryGetLocal(keyname As String, DefaultReturn As String) As String
'    If Me.Strings.ContainsKey(keyname) = False Then Return DefaultReturn Else Return Me.Strings(keyname)
'End Function