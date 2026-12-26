-- Seed: 5375652370729147722,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity akukiu is
  port (ytnkxm : in std_logic; awsdy : linkage time; mybzvpqyvo : buffer time);
end akukiu;

architecture mxwa of akukiu is
  
begin
  -- Single-driven assignments
  mybzvpqyvo <= 34 fs;
end mxwa;

library ieee;
use ieee.std_logic_1164.all;

entity xqm is
  port (fwbkwmj : inout time; ckot : out bit; ebogdmpxv : buffer std_logic);
end xqm;

architecture b of xqm is
  signal indg : time;
  signal s : time;
  signal yvzz : time;
begin
  agajwpsysp : entity work.akukiu
    port map (ytnkxm => ebogdmpxv, awsdy => yvzz, mybzvpqyvo => s);
  jxxgajyvs : entity work.akukiu
    port map (ytnkxm => ebogdmpxv, awsdy => fwbkwmj, mybzvpqyvo => indg);
  
  -- Single-driven assignments
  ckot <= ckot;
  
  -- Multi-driven assignments
  ebogdmpxv <= '1';
end b;



-- Seed after: 13203935858182497826,4483133019030050441
