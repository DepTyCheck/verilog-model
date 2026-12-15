-- Seed: 17437978967083674626,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity lstf is
  port (wakukk : out std_logic);
end lstf;

architecture uenc of lstf is
  
begin
  -- Multi-driven assignments
  wakukk <= wakukk;
  wakukk <= 'Z';
  wakukk <= '-';
  wakukk <= 'H';
end uenc;

library ieee;
use ieee.std_logic_1164.all;

entity nmoalca is
  port (gcy : inout integer; rijxrwhdoj : out std_logic; isvs : out std_logic; jle : out std_logic_vector(3 to 0));
end nmoalca;

library ieee;
use ieee.std_logic_1164.all;

architecture ixisfkutkm of nmoalca is
  signal cbckrl : std_logic;
  signal axylhy : std_logic;
begin
  gzmgyn : entity work.lstf
    port map (wakukk => axylhy);
  duqthutqqf : entity work.lstf
    port map (wakukk => rijxrwhdoj);
  upisi : entity work.lstf
    port map (wakukk => cbckrl);
  tlwybdyrww : entity work.lstf
    port map (wakukk => isvs);
  
  -- Multi-driven assignments
  isvs <= '0';
  jle <= "";
  rijxrwhdoj <= 'W';
end ixisfkutkm;

entity fu is
  port (xymp : buffer integer);
end fu;

library ieee;
use ieee.std_logic_1164.all;

architecture gbad of fu is
  signal skxnojiuad : std_logic_vector(3 to 0);
  signal ijsfqi : std_logic;
  signal vdyi : std_logic;
  signal mu : integer;
  signal gocw : std_logic;
  signal di : std_logic_vector(3 to 0);
  signal ffkggduutd : std_logic;
  signal dygbpc : integer;
begin
  iiw : entity work.nmoalca
    port map (gcy => dygbpc, rijxrwhdoj => ffkggduutd, isvs => ffkggduutd, jle => di);
  aidjcgkvlq : entity work.nmoalca
    port map (gcy => xymp, rijxrwhdoj => gocw, isvs => gocw, jle => di);
  xoywrollfi : entity work.nmoalca
    port map (gcy => mu, rijxrwhdoj => vdyi, isvs => ijsfqi, jle => skxnojiuad);
  
  -- Multi-driven assignments
  ffkggduutd <= 'H';
end gbad;



-- Seed after: 2281765237023717978,5055548114047852695
