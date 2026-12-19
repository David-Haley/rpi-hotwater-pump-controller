--  This package is the implementation of Home_Automation intended for use with
--  Home Assistant but could work with other automation products that have MQTT
--  support. It is highly flexible in that the broker, user name, topic and
--  field name are all specified by a configuration file Home_Automation.json.
--  The password is obfusscated

--  Author    : David Haley
--  Created   : 05/07/2026
--  Last_edit : 19/12/2026

--  20261219 : QoS changed from 2 to 1 for request and acknowledge, repeated
--  boost state messages are harmless and requests are retried until
--  acknowledged.
--  20261219 : Boost_State added. Any pending acknowledgement is discarded
--  before a request is sent so that a stale message is not taken as the reply.
--  20261015 : MQTT keep alive reduced to 60 s.
--  20260808 : Common_Configuration remamed to Common_Automation_Configuration.

with Ada.Real_Time; use Ada.Real_Time;
with GNATCOLL.JSON; use GNATCOLL.JSON;
with Common_Automation_Configuration; use Common_Automation_Configuration;
with DJH.JSON_Configuration;
with MQTT_Client; use MQTT_Client;
with DJH.Events_and_Errors; use DJH.Events_and_Errors;

package body Home_Automation is

   package Configuration is new
      DJH.JSON_Configuration (Parameters, Configuration_File, Encrypted);
   use Configuration;

   Valid_Configuration : Boolean;
   Request_Handle, Acknowledge_Handle : MQTT_Handle;

   function Acknowledge (Request : in Boolean) return Boolean is

      Rx_String : constant String :=
        Receive_Blocking (Acknowledge_Handle, Seconds (59), Seconds (58));
      --  It is assumed that repeated messages will be sent every 60 s until
      --  the automation responds with the boost state matches the requested
      --  state.

      Parsed : Read_Result;

   begin -- Acknowledge
      if Rx_String'Length = 0 then
         --  Timed out or stale data
         return False;
      else
         Parsed := Read (Rx_String);
         if Parsed.Success then
            return Get (Parsed.Value, Get_Value (Acknowledge_Field))
              = Request;
         else
            return False;
         end if; -- Parsed.Success
      end if; -- Rx_String'Length = 0
   end Acknowledge;

   procedure Discard_Pending is
      --  Clears any message received before a request is sent.

      Discard : constant String := Receive (Acknowledge_Handle);
      pragma Unreferenced (Discard);

   begin -- Discard_Pending
      null;
   end Discard_Pending;

   function Request_Boost_On return Boolean is
      --  Turns boost element on via home automation

      Automation_JSON : constant JSON_Value := Create_Object;

   begin -- Request_Boost_On
      if Valid_Configuration then
         Set_Field (Automation_JSON, Get_Value (Request_Field), True);
         Discard_Pending;
         Send (Request_Handle, Write (Automation_JSON));
         return Acknowledge (True);
      else
         return False;
      end if; -- Valid_Configuration
      exception
         when Event : others =>
            Put_Error ("Request_Boost_On", Event);
            return False;
   end Request_Boost_On;

   function Request_Boost_Off return Boolean is
      --  Turns boost element off via home automation

      Automation_JSON : constant JSON_Value := Create_Object;

   begin -- Request_Boost_Off
      if Valid_Configuration then
         Set_Field (Automation_JSON, Get_Value (Request_Field), False);
         Discard_Pending;
         Send (Request_Handle, Write (Automation_JSON));
         return Acknowledge (False);
      else
         return False;
      end if; -- Valid_Configuration
      exception
         when Event : others =>
            Put_Error ("Request_Boost_Off", Event);
            return False;
   end Request_Boost_Off;

   function Boost_State (Is_On : out Boolean) return Boolean is

      Parsed : Read_Result;

   begin -- Boost_State
      Is_On := False;
      if not Valid_Configuration then
         return False;
      end if; -- not Valid_Configuration
      declare
         Rx_String : constant String :=
           Receive (Acknowledge_Handle, Time_Span_Last);
      begin
         if Rx_String'Length = 0 then
            return False;
         end if; -- Rx_String'Length = 0
         Parsed := Read (Rx_String);
         if Parsed.Success and then
           Has_Field (Parsed.Value, Get_Value (Acknowledge_Field))
         then
            Is_On := Get (Parsed.Value, Get_Value (Acknowledge_Field));
            return True;
         else
            return False;
         end if; -- Parsed.Success and then ...
      end;
   exception
      when Event : others =>
         Put_Error ("Boost_State", Event);
         Is_On := False;
         return False;
   end Boost_State;

begin -- Home_Automation
   Valid_Configuration := Configuration_File_Exists;
   if Valid_Configuration then
      Read_Configuration;
      Connect_Tx (Get_Value (Broker),
                  Get_Value (User),
                  Get_Value (Password),
                  Get_Value (Request_Topic),
                  Request_Handle,
                  1,
                  60);
      Connect_Rx (Get_Value (Broker),
                  Get_Value (User),
                  Get_Value (Password),
                  Get_Value (Acknowledge_Topic),
                  Acknowledge_Handle,
                  1,
                  60);
   else
      raise JSON_Configuration_Error with Configuration_File & " missing";
   end if; -- Valid_Configuration
exception
   when Event: others =>
      Put_Error ("Home_Automation", Event);
      Valid_Configuration := False;
end Home_Automation;
