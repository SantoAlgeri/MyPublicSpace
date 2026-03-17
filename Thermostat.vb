Imports HomeSeerAPI '@DONOTEXPORT
Public Class Thermostat
    Dim LT As String = "ThermScript"
    Public Sub Main(ByVal Parms As Object)

        Try

            Dim Parm2 As String = CStr(Parms)

            hs.WriteLog(LT, "> Thermostat Name: " & Parm2)

            If hs.DeviceExistsAddress(Parm2 & "Aircon-Root", False) = -1 Then 'check if the route device is there
                CreateDevices(Parm2, 0) 'Create root device
            End If
            If hs.DeviceExistsAddress(Parm2 & "Aircon-SetMode", False) = -1 Then 'check if the set Mode device is there
                CreateDevices(Parm2, 1) 'Create Operating set device = what the air con is set to do (off, heat, cool, auto)
            End If
            'If hs.DeviceExistsAddress(Parm2 & "Aircon-SetMode", False) = -1 Then 'check if the Operating Mode device is there
            'CreateDevices(Parm2, 1) 'Create Operating mode device = what the air con is set to do (off, heat, cool, auto)
            'End If
            'If hs.DeviceExistsAddress(Parm2 & "Aircon-Hold", False) = -1 Then
            'CreateDevices(Parm2, 2) 'Thermostat hold / run function
            'End If
            If hs.DeviceExistsAddress(Parm2 & "Aircon-Status", False) = -1 Then
                CreateDevices(Parm2, 3) 'Aircon compressor operating status idle, heating, cooling
            End If
            'If hs.DeviceExistsAddress(Parm2 & "Aircon-HeatSetpoint", False) = -1 Then 'Heat setpoint
            'CreateDevices(Parm2, 4)
            'End If
            If hs.DeviceExistsAddress(Parm2 & "Aircon-CoolSetpoint", False) = -1 Then 'Cool setpoint
                CreateDevices(Parm2, 5)
            End If
            If hs.DeviceExistsAddress(Parm2 & "IndoorTemp", False) = -1 Then 'Indoor temp
                CreateDevices(Parm2, 6)
            End If

        Catch ex As Exception : hs.WriteLog(LT, "Exception: " & ex.Message.ToString)
        End Try

    End Sub
    Sub CreateDevices(ByVal RoomName As String, ByVal DevType As Byte)

        Dim CurrRef As Integer = 0
        Dim BaseRef As Integer = 0
        Dim dv As Scheduler.Classes.DeviceClass = Nothing
        Dim root_dv As Scheduler.Classes.DeviceClass = Nothing

        Dim i As Byte = DevType

        Try
            hs.WriteLog(LT, "Devices Do Not Exist - Creating")

            Select Case i
                Case 0
                    'Root device
                    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef(RoomName & " Thermostat")), Scheduler.Classes.DeviceClass)
                    dv.Address(hs) = RoomName & "Aircon-Root"
                Case 1
                    'Sets operating mode of the compressor
                    'dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef("Aircon Operating Mode")), Scheduler.Classes.DeviceClass)
                    'dv.Address(hs) = RoomName & "Aircon-SetMode"
                    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef("Aircon Set Mode")), Scheduler.Classes.DeviceClass)
                    dv.Address(hs) = RoomName & "Aircon-SetMode"
                Case 2
                    'Hold / run enable switch
                    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef("Aircon Hold Mode")), Scheduler.Classes.DeviceClass)
                    dv.Address(hs) = RoomName & "Aircon-Hold"
                Case 3
                    'Current run status of compressor
                    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef("Aircon Status")), Scheduler.Classes.DeviceClass)
                    dv.Address(hs) = RoomName & "Aircon-Status"
                Case 4
                    'Set point temperature for thermostat
                    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef("Aircon Heat Setpoint")), Scheduler.Classes.DeviceClass)
                    dv.Address(hs) = RoomName & "Aircon-HeatSetpoint"
                Case 5
                    'Set point temperature for thermostat
                    'dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef("Aircon Cool Setpoint")), Scheduler.Classes.DeviceClass)
                    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef("Aircon Setpoint")), Scheduler.Classes.DeviceClass)
                    dv.Address(hs) = RoomName & "Aircon-CoolSetpoint"
                Case 6
                    'Set point temperature for thermostat
                    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef("Indoor Temperature")), Scheduler.Classes.DeviceClass)
                    dv.Address(hs) = RoomName & "IndoorTemp"
                    'Case 2
                    '    'Aircon mode - off, auto, cool, heat
                    '    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef(RoomName & " Mode")), Scheduler.Classes.DeviceClass)
                    '    dv.Address(hs) = RoomName & "-Mode"
                    'Case 3
                    '    'Ambient room temperature
                    '    dv = CType(hs.GetDeviceByRef(hs.NewDeviceRef(RoomName & " Ambient Temperature")), Scheduler.Classes.DeviceClass)
                    '    dv.Address(hs) = RoomName & "-AmbientTemp"
                    'Case 4
                    '        'dv = hs.GetDeviceByRef(hs.NewDeviceRef(RoomName & " Override"))
                    '        'dv.Address(hs) = RoomName & "-OvRide"
            End Select

            dv.Location(hs) = RoomName
            dv.Location2(hs) = "ActronAir"
            dv.Last_Change(hs) = Now
            dv.Device_Type_String(hs) = "Thermostat Device"

            'Set Relationships
            BaseRef = hs.GetDeviceRefByName(RoomName & " Thermostat") 'Parent root device
            root_dv = CType(hs.GetDeviceByRef(BaseRef), Classes.DeviceClass) 'Parent root device

            If i = 0 Then
                dv.Relationship(hs) = Enums.eRelationship.Parent_Root
            Else
                root_dv.AssociatedDevice_Add(hs, dv.Ref(hs))
                dv.Relationship(hs) = Enums.eRelationship.Child
                dv.AssociatedDevice_Add(hs, BaseRef)
            End If

            Dim DT As New DeviceTypeInfo

            If i = 0 Then
                DT.Device_API = DeviceTypeInfo.eDeviceAPI.Thermostat
                DT.Device_Type = DeviceTypeInfo.eDeviceType_Thermostat.Root
            ElseIf i = 1 Then
                DT.Device_API = DeviceTypeInfo.eDeviceAPI.Thermostat
                DT.Device_Type = DeviceTypeInfo.eDeviceType_Thermostat.Operating_Mode
                DT.Device_API = DeviceTypeInfo.eDeviceAPI.Thermostat
                DT.Device_Type = DeviceTypeInfo.eDeviceType_Thermostat.Mode_Set
            ElseIf i = 2 Then
                DT.Device_API = DeviceTypeInfo.eDeviceAPI.Thermostat
                DT.Device_Type = DeviceTypeInfo.eDeviceType_Thermostat.Hold_Mode
            ElseIf i = 3 Then
                DT.Device_API = DeviceTypeInfo.eDeviceAPI.Thermostat
                DT.Device_Type = DeviceTypeInfo.eDeviceType_Thermostat.Operating_State
            ElseIf i = 4 Then
                DT.Device_API = DeviceTypeInfo.eDeviceAPI.Thermostat
                DT.Device_Type = DeviceTypeInfo.eDeviceType_Thermostat.Setpoint
                DT.Device_SubType = DeviceTypeInfo.eDeviceSubType_Setpoint.Heating_1
            ElseIf i = 5 Then
                DT.Device_API = DeviceTypeInfo.eDeviceAPI.Thermostat
                DT.Device_Type = DeviceTypeInfo.eDeviceType_Thermostat.Setpoint
                DT.Device_SubType = DeviceTypeInfo.eDeviceSubType_Setpoint.Cooling_1
            ElseIf i = 6 Then
                DT.Device_API = DeviceTypeInfo.eDeviceAPI.Thermostat
                DT.Device_Type = DeviceTypeInfo.eDeviceType_Thermostat.Temperature
                DT.Device_SubType = DeviceTypeInfo.eDeviceSubType_Temperature.Temperature
            End If

            dv.DeviceType_Set(hs) = DT

            Select Case i
                Case 0 : hs.SetDeviceString(dv.Ref(hs), "No Status", True)
                Case 1 'Operating Mode
                    'Status Values
                    '0 = Off (VSPair ControlUse = _ThermOff)
                    '1 = Heat (VSPair ControlUse = _ThermHeat)
                    '2 = Cool (VSPair ControlUse = _ThermCool)
                    '3 = Auto (VSPair ControlUse = _ThermAuto)

                    Dim Pair As VSPair

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 0
                    Pair.Status = "OFF"
                    Pair.ControlUse = ePairControlUse._ThermModeOff
                    Pair.Render = Enums.CAPIControlType.Button

                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 1
                    Pair.Status = "HEAT"
                    Pair.ControlUse = ePairControlUse._ThermModeHeat
                    Pair.Render = Enums.CAPIControlType.Button

                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 2
                    Pair.Status = "COOL"
                    Pair.ControlUse = ePairControlUse._ThermModeCool
                    Pair.Render = Enums.CAPIControlType.Button

                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 3
                    Pair.Status = "AUTO"
                    Pair.ControlUse = ePairControlUse._ThermModeAuto
                    Pair.Render = Enums.CAPIControlType.Button

                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 4
                    Pair.Status = "FAN"
                    Pair.ControlUse = ePairControlUse._ThermFanAuto
                    Pair.Render = Enums.CAPIControlType.Button

                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    hs.SetDeviceValueByRef(dv.Ref(hs), 0, True)
                    dv.MISC_Set(hs, Enums.dvMISC.SHOW_VALUES)

                Case 2

                    Dim Pair As VSPair

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 0
                    Pair.Status = "Run"
                    Pair.Render = Enums.CAPIControlType.Button
                    Pair.ControlUse = ePairControlUse.Not_Specified
                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 1
                    Pair.Status = "Hold"
                    Pair.Render = Enums.CAPIControlType.Button
                    Pair.ControlUse = ePairControlUse.Not_Specified
                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    hs.SetDeviceValueByRef(dv.Ref(hs), 0, True)
                    dv.MISC_Set(hs, Enums.dvMISC.SHOW_VALUES)
                Case 3

                    Dim Pair As VSPair

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Status)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 0
                    Pair.Status = "idle"
                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Status)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 1
                    Pair.Status = "heating"
                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Status)
                    Pair.PairType = VSVGPairType.SingleValue
                    Pair.Value = 2
                    Pair.Status = "cooling"
                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                Case 4
                    Dim Pair As VSPair

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.Range
                    Pair.RangeStart = 18
                    Pair.RangeEnd = 26
                    Pair.RangeStatusSuffix = " " & ChrW(176) & "C"
                    Pair.RangeStatusDecimals = 1
                    Pair.Render = Enums.CAPIControlType.TextBox_Number
                    Pair.ControlUse = ePairControlUse._HeatSetPoint

                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    CreateTempDropDown(dv.Ref(hs), 18.0, 26.5, "HEAT")

                    hs.SetDeviceValueByRef(dv.Ref(hs), 23.5, True)
                    dv.MISC_Set(hs, Enums.dvMISC.SHOW_VALUES)
                Case 5
                    Dim Pair As VSPair

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Both)
                    Pair.PairType = VSVGPairType.Range
                    Pair.RangeStart = 18
                    Pair.RangeEnd = 26
                    Pair.RangeStatusSuffix = " " & ChrW(176) & "C"
                    Pair.RangeStatusDecimals = 1
                    Pair.Render = Enums.CAPIControlType.TextBox_Number
                    Pair.ControlUse = ePairControlUse._CoolSetPoint

                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    CreateTempDropDown(dv.Ref(hs), 18.0, 26.5, "COOL")

                    hs.SetDeviceValueByRef(dv.Ref(hs), 23.5, True)
                    dv.MISC_Set(hs, Enums.dvMISC.SHOW_VALUES)

                Case 6
                    Dim Pair As VSPair

                    Pair = New VSPair(HomeSeerAPI.ePairStatusControl.Status)
                    Pair.PairType = VSVGPairType.Range
                    Pair.RangeStart = -10
                    Pair.RangeEnd = 40
                    Pair.RangeStatusSuffix = " " & ChrW(176) & "C"
                    Pair.RangeStatusDecimals = 1

                    hs.DeviceVSP_AddPair(dv.Ref(hs), Pair)

                    hs.SetDeviceValueByRef(dv.Ref(hs), 20, True)
                    dv.MISC_Set(hs, Enums.dvMISC.SHOW_VALUES)
                    dv.MISC_Set(hs, Enums.dvMISC.STATUS_ONLY)
            End Select

            Select Case i
               'This sets the value graphics pairs

                Case 1 'Operating Mode
                    Dim GPair As VGPair
                    GPair = New VGPair

                    GPair.PairType = VSVGPairType.SingleValue
                    GPair.Set_Value = 0
                    GPair.Graphic = "/images/HomeSeer/status/off.gif"

                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair

                    GPair.PairType = VSVGPairType.SingleValue
                    GPair.Set_Value = 1
                    GPair.Graphic = "images/HomeSeer/contemporary/Heat.png"

                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair

                    GPair.PairType = VSVGPairType.SingleValue
                    GPair.Set_Value = 2
                    GPair.Graphic = "images/HomeSeer/contemporary/Cool.png"

                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair

                    GPair.PairType = VSVGPairType.SingleValue
                    GPair.Set_Value = 3
                    GPair.Graphic = "images/HomeSeer/contemporary/auto-mode.png"

                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair

                    GPair.PairType = VSVGPairType.SingleValue
                    GPair.Set_Value = 4
                    GPair.Graphic = "images/HomeSeer/contemporary/fanonly.png"

                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                Case 3 'Status
                    Dim GPair As VGPair
                    GPair = New VGPair

                    GPair.PairType = VSVGPairType.SingleValue
                    GPair.Set_Value = 0
                    GPair.Graphic = "/images/HomeSeer/status/off.gif"

                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair

                    GPair.PairType = VSVGPairType.SingleValue
                    GPair.Set_Value = 1
                    GPair.Graphic = "images/HomeSeer/contemporary/Heat.png"

                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair

                    GPair.PairType = VSVGPairType.SingleValue
                    GPair.Set_Value = 2
                    GPair.Graphic = "images/HomeSeer/contemporary/Cool.png"

                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)
                Case 4, 5 'setpoints
                    Dim GPair As VGPair

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 18
                    GPair.RangeEnd = 18.5
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-00.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 19
                    GPair.RangeEnd = 19.5
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-10.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 20
                    GPair.RangeEnd = 20.5
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-30.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 21
                    GPair.RangeEnd = 21.5
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-40.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 22
                    GPair.RangeEnd = 22.5
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-50.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 23
                    GPair.RangeEnd = 23.5
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-60.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 24
                    GPair.RangeEnd = 24.5
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-90.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 25
                    GPair.RangeEnd = 25.5
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-100.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 26
                    GPair.RangeEnd = 26
                    GPair.Graphic = "/images/HomeSeer/contemporary/Thermometer-110.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)
                Case 6
                    Dim GPair As VGPair

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = -10
                    GPair.RangeEnd = 19.99
                    GPair.Graphic = "/images/HomeSeer/contemporary/blue.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 20
                    GPair.RangeEnd = 21.99
                    GPair.Graphic = "/images/HomeSeer/contemporary/white-cool.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 22
                    GPair.RangeEnd = 23.99
                    GPair.Graphic = "/images/HomeSeer/contemporary/white.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 24
                    GPair.RangeEnd = 25.99
                    GPair.Graphic = "/images/HomeSeer/contemporary/white-warm.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

                    GPair = New VGPair
                    GPair.PairType = VSVGPairType.Range
                    GPair.RangeStart = 26
                    GPair.RangeEnd = 50
                    GPair.Graphic = "/images/HomeSeer/contemporary/red.png"
                    hs.DeviceVGP_AddPair(dv.Ref(hs), GPair)

            End Select

            hs.SaveEventsDevices()

            Main(RoomName)

        Catch ex As Exception
            hs.WriteLog(LT, "Create Devices Exception: " & ex.Message.ToString)
        End Try

    End Sub

    Sub CreateTempDropDown(ByVal dvRef As Integer, t1 As Single, t2 As Single, setmode As String)
        'Create values for temperature setting device
        Dim Pair As VSPair
        'Dim dvRef As Integer = 345
        Dim temp As Single = t1
        'hs.DeviceVSP_ClearAll(dvRef, True)

        While temp < t2
            Pair = New VSPair(ePairStatusControl.Both)
            Pair.PairType = VSVGPairType.SingleValue
            Pair.Value = temp
            Pair.Status = temp.ToString("0.0") & " " & ChrW(176) & "C"
            Pair.Render = Enums.CAPIControlType.Values
            If setmode = "COOL" Then
                Pair.ControlUse = ePairControlUse._CoolSetPoint
            Else
                Pair.ControlUse = ePairControlUse._HeatSetPoint
            End If
            hs.DeviceVSP_AddPair(dvRef, Pair)
            temp += CSng(0.5)
        End While
    End Sub
End Class