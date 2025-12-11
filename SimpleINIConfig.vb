Imports System, System.IO, System.Reflection, System.Collections.Generic
'  Copyright (c) Sebastian Welter, 2018-2021 
'  This program is free software: you can redistribute it and/or modify it under the terms of the GNU General Public License as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
'  This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
''' <summary>
''' Simple INI configuration management class
'''
'''  Just parses an INI file as presents it via ENUM or string key/values
'''  Read access only. Write the .ini file youself!
'''  Data will be read in load() and stored in a dictionary.
'''  
''' HOWTO:
'''
'''  1. Create an ENUM with the name of your config keys/params
'''  2. Instanciate an object of this class with your Enum as OF-Type
'''  3. Execute .Load() to load your ini file (either specify file path or else it tries to load %appdata%\exename.ini or %exedir%\exename.ini
'''  4. Use .GetValue(key) to query the config
'''
'''     You can have the returning string automatically casted to the target type by using .GetValue(of [targettype])(key)
'''
'''
'''  The class can only cast very basic data types:
'''   - String (internal data type)
'''   - Any time which support the .Parse(string) method. This is Integer, Byte, Boolean, DateTime, Double, Decimal, ...
'''   - Enumerations
'''
''' You do not need to use an Enum with your config keys, you can also just use [null] as Of-Type and use .GetValue(key as string)
''' </summary>
''' <typeparam name="T">An enumeration of config field names. Each config setting in the ini file should correspond to a enum member by name. Makes lookups easier.</typeparam>
''' 
''' We also have support for encrypting / decrypting values in a veery simple way. Enable SimpleINIConfigEncryptionSupport compiler flag
''' 
<DefaultMember("GetValue")> Public Class SimpleINIConfig(Of T)

    Protected ReadOnly Data As New Dictionary(Of String, String) 'here we hold the data we've read from the ini
    Public Filename As String 'load() sets this value


    'Access you data using the following functions:

    ''' <summary>Returns the config field value</summary>
    ''' <typeparam name="CfgFieldDataType">To which type shall I cast/parse the value data in the ini?</typeparam>
    ''' <param name="ConfigurationKeyName">Member of enum that specifies the ini field name</param>
    <DebuggerNonUserCode()> Public Function GetValue(Of CfgFieldDataType)(ConfigurationKeyName As T) As CfgFieldDataType
        Return GetValue(Of CfgFieldDataType)(ConfigurationKeyName.ToString())
    End Function

    ''' <summary>Returns the config field value</summary>
    ''' <typeparam name="CfgFieldDataType">To which type shall I cast/parse the value data in the ini?</typeparam>
    ''' <param name="ConfigurationKeyName">String specifying the ini field name</param>
    <DebuggerNonUserCode()> Public Function GetValue(Of CfgFieldDataType)(ConfigurationKeyName As String) As CfgFieldDataType
        Dim TT As Type = GetType(CfgFieldDataType)
        Dim val As Object = GetValue(ConfigurationKeyName)
        If val Is Nothing Then Return Nothing

        If GetType(CfgFieldDataType) Is GetType(String) Then
            Return val
        ElseIf TT.IsEnum Then
            Return System.Enum.Parse(TT, val)
        Else
            Dim ParseMethod As MethodInfo = TT.GetMethod("Parse", Reflection.BindingFlags.Static Or Reflection.BindingFlags.Public, Nothing, {GetType(String)}, Nothing)
            If ParseMethod Is Nothing Then Throw New Exception("SimpleINIConfig cannot parse " & GetType(CfgFieldDataType).Name)
            Try
                Return ParseMethod.Invoke(TT, {val})
            Catch ex As Exception
                Throw New Exception($"SimpleINIConfig: Config setting {ConfigurationKeyName} is invalid: {TT.Name}.Parse fails for value {val}")
            End Try
        End If
    End Function

    ''' <summary>Returns the config field value</summary>
    ''' <param name="ConfigurationKeyName">>Member of enum that specifies the ini field name</param>
    <DebuggerNonUserCode()> Public Function GetValue(ConfigurationKeyName As T) As String
        Return GetValue(ConfigurationKeyName.ToString())
    End Function

    ''' <summary>Returns the config field value</summary>
    ''' <param name="ConfigurationKeyName">String specifying the ini field name</param>
    ''' <returns></returns>
    <DebuggerNonUserCode()> Public Function GetValue(ConfigurationKeyName As String) As String
        Try
            Return Data(ConfigurationKeyName)
        Catch ex As KeyNotFoundException
            Return Nothing
        End Try
    End Function

#If NOWIN = False Then
    ''' <summary>Loading function - call to read the ini.
    ''' Looks for Applicationname.ini in Appdata and loads it if found. If not found, look for it in the executable's directory. If both not found, return false
    ''' </summary>
    ''' <param name="ThrowException">If true, errors throw</param>
    ''' <param name="ErrorMsgBox">If true, an msgbox is displayed for an error</param>
    ''' <returns>Returns true if loaded successfully</returns>
    Public Function Load(Optional ThrowException As Boolean = False, Optional ErrorMsgBox As Boolean = True) As Boolean
        If File.Exists(Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.ApplicationData), Path.ChangeExtension(Path.GetFileName(Application.ExecutablePath), ".ini"))) Then
            Return Load(Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.ApplicationData), Path.ChangeExtension(Path.GetFileName(Application.ExecutablePath), ".ini")), ThrowException, ErrorMsgBox)
        ElseIf File.Exists(Path.ChangeExtension(Application.ExecutablePath, ".ini")) Then
            Return Load(Path.ChangeExtension(Application.ExecutablePath, ".ini"), ThrowException, ErrorMsgBox)
        Else : Return False
        End If
    End Function
#End If

    ''' <summary>Loading function - call to read the ini.
    ''' </summary>
    ''' <param name="IniFile">The file to load</param>
    ''' <param name="ThrowException">If true, errors throw</param>
    ''' <param name="ErrorMsgBox">If true, an msgbox is displayed for an error</param>
    ''' <returns>Returns true if loaded successfully</returns>
    Public Function Load(IniFile As String, Optional ThrowException As Boolean = False, Optional ErrorMsgBox As Boolean = True) As Boolean
        Data.Clear()
        Dim SR As StreamReader = Nothing
        Try
            SR = New StreamReader(New FileStream(IniFile, FileMode.Open, FileAccess.Read, FileShare.Read))
            While SR.EndOfStream = False
                Dim line As String = SR.ReadLine()
                If line.StartsWith("#") Then Continue While
                Dim pos As Integer = line.IndexOf("=")
                If pos < 1 Then Continue While
                Try
                    Data.Add(line.Substring(0, pos).Trim(), line.Substring(pos + 1).Trim())
                Catch ex As Exception
                    If ErrorMsgBox Then MsgBox("Loading " & IniFile & " failed in the following line:" & vbCrLf & vbCrLf & line & vbCrLf & vbCrLf & " due to " & ex.GetType().Name & ": " & ex.Message, MsgBoxStyle.Critical Or MsgBoxStyle.OkOnly)
                    If ThrowException Then Throw
                    Return False
                End Try
            End While
            Me.Filename = IniFile
            Return True
        Catch ex As Exception
            If ErrorMsgBox Then MsgBox("Loading " & IniFile & " failed due to " & ex.GetType().Name & ": " & ex.Message, MsgBoxStyle.Critical Or MsgBoxStyle.OkOnly)
            If ThrowException Then Throw
        Finally
            If Not SR Is Nothing Then SR.Close()
        End Try
        Return False
    End Function


    'We also have support for encrypting / decrypting values in a veery simple way. Enable SimpleINIConfigEncryptionSupport compiler flag
    ' 

#If SimpleINIConfigEncryptionSupport Then

    Public Shared SimpleEncryptionAppPassword As Byte() '<-- you need to set this
    Private Const INDICATOR_VALUE_IS_ENCRYPTED As String = "$$*$"
    Private Shared simpleencryption_IV As Byte() = {&H10, &HD7, &H7F, &H73, &H82, &HEE, &H4C, &HEA, &H1, &H8D, &H4D, &H3C, &HDE, &H9B, &H3, &HBF}
    Public Function DecryptValueIfEncrypted(valuestring As String) As String
        If valuestring.StartsWith(INDICATOR_VALUE_IS_ENCRYPTED) Then
            If SimpleEncryptionAppPassword Is Nothing Then Throw New Exception("You need to set SimpleInIConfig.SimpleEncryptionAppPassword key byte array before!")
            Static Dim aes As New System.Security.Cryptography.AesCng With {.Key = SimpleEncryptionAppPassword, .IV = simpleencryption_IV}
            Static Dim dec As System.Security.Cryptography.ICryptoTransform = aes.CreateDecryptor()
            Dim inb As Byte() = System.Convert.FromBase64String(valuestring.Substring(INDICATOR_VALUE_IS_ENCRYPTED.Length))
            Dim outb As Byte() = dec.TransformFinalBlock(inb, 0, inb.Length)
            Return System.Text.Encoding.UTF8.GetString(outb)
        Else : Return valuestring
        End If
    End Function

    Public Shared Function EncryptValue(value As String) As String
        If SimpleEncryptionAppPassword Is Nothing Then Throw New Exception("You need to set SimpleInIConfig.SimpleEncryptionAppPassword key byte array before!")
        Dim aes As New System.Security.Cryptography.AesCng With {.Key = SimpleEncryptionAppPassword, .IV = simpleencryption_IV}
        Dim enc As System.Security.Cryptography.ICryptoTransform = aes.CreateEncryptor()
        Dim inb() As Byte = System.Text.Encoding.UTF8.GetBytes(value)
        Dim outb() As Byte = enc.TransformFinalBlock(inb, 0, inb.Length)
        Return INDICATOR_VALUE_IS_ENCRYPTED & System.Convert.ToBase64String(outb)
    End Function

#End If


    ' Write back :)
    Public Sub WriteSetting(setting As T, value As String)
        Dim lines() As String = IO.File.ReadAllLines(Filename)
        For i As Integer = 0 To lines.Length - 1
            If lines(i).TrimStart().StartsWith(setting.ToString) Then
                lines(i) = setting.ToString & " = " & value
                Exit For
            End If
        Next
        File.WriteAllLines(Filename, lines)
        Load(Filename, True, False)
    End Sub


End Class