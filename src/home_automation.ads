-- This package provides a level of abstraction for the home automation
-- interface. If there is no home automation interface this package may do
-- nothing or something else, for example, send an email. If the request
-- transmission is successful the (or intentionally does nothing) True should be
-- returned. Returning False indicates that there was a failure
-- Author    : David Haley
-- Created   : 04/04/2019
-- Last Edit : 19/12/2026

--  20261219 : Boost_State added.

package Home_Automation is

   function Request_Boost_On return Boolean;
   -- Turns boost element on via home automation

   function Request_Boost_Off return Boolean;
   -- Turns boost element off via home automation

   function Boost_State (Is_On : out Boolean) return Boolean;
   --  Returns True if the boost element state is known, in which case Is_On
   --  is the most recent state reported by the home automation, for example
   --  a retained message received at startup. Does not block.

end Home_Automation;
