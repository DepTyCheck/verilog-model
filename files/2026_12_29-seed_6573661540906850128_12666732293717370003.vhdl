-- Seed: 6573661540906850128,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity ec is
  port (qaptprzgn : inout std_logic; tderix : buffer string(1 to 1); phrctl : inout boolean);
end ec;

architecture dt of ec is
  
begin
  -- Single-driven assignments
  phrctl <= TRUE;
  tderix <= tderix;
  
  -- Multi-driven assignments
  qaptprzgn <= 'W';
  qaptprzgn <= qaptprzgn;
  qaptprzgn <= qaptprzgn;
end dt;



-- Seed after: 8078343734194348316,12666732293717370003
