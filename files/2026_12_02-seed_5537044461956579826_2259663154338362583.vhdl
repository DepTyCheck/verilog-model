-- Seed: 5537044461956579826,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity n is
  port (cz : linkage integer; e : inout std_logic_vector(3 downto 0); rdneo : out real);
end n;

architecture aemo of n is
  
begin
  -- Single-driven assignments
  rdneo <= 2#1.1_0_0_1#;
  
  -- Multi-driven assignments
  e <= "ZX-U";
  e <= "110Z";
  e <= e;
  e <= e;
end aemo;

library ieee;
use ieee.std_logic_1164.all;

entity kaaitsg is
  port (zxohzsu : out std_logic);
end kaaitsg;

library ieee;
use ieee.std_logic_1164.all;

architecture rqfykojew of kaaitsg is
  signal xxcukrtfh : real;
  signal vsht : std_logic_vector(3 downto 0);
  signal zzftlbmgu : integer;
begin
  clzto : entity work.n
    port map (cz => zzftlbmgu, e => vsht, rdneo => xxcukrtfh);
  
  -- Multi-driven assignments
  zxohzsu <= zxohzsu;
  vsht <= vsht;
  zxohzsu <= 'Z';
end rqfykojew;



-- Seed after: 1074315863830628014,2259663154338362583
