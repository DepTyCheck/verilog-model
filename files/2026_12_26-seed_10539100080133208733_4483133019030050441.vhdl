-- Seed: 10539100080133208733,4483133019030050441

entity ptlcra is
  port (zvihkhy : inout severity_level; iidvxnqi : in integer; s : in real_vector(4 to 1));
end ptlcra;

architecture rg of ptlcra is
  
begin
  -- Single-driven assignments
  zvihkhy <= zvihkhy;
end rg;

library ieee;
use ieee.std_logic_1164.all;

entity keaonn is
  port (ydwntvx : buffer real; qwxfgmp : linkage std_logic; pkutwpajp : inout std_logic_vector(1 downto 2));
end keaonn;

architecture h of keaonn is
  signal sfnok : real_vector(4 to 1);
  signal zlwzso : integer;
  signal glk : severity_level;
begin
  rdy : entity work.ptlcra
    port map (zvihkhy => glk, iidvxnqi => zlwzso, s => sfnok);
  
  -- Single-driven assignments
  ydwntvx <= ydwntvx;
  sfnok <= (others => 0.0);
  zlwzso <= zlwzso;
end h;

entity io is
  port (mlwcc : inout boolean);
end io;

architecture xfmty of io is
  signal ygdpzjj : real_vector(4 to 1);
  signal tmedfzi : integer;
  signal mwlx : severity_level;
begin
  dmczfzxhx : entity work.ptlcra
    port map (zvihkhy => mwlx, iidvxnqi => tmedfzi, s => ygdpzjj);
  
  -- Single-driven assignments
  mlwcc <= TRUE;
  ygdpzjj <= (others => 0.0);
  tmedfzi <= 2#0_1_1_0#;
end xfmty;

library ieee;
use ieee.std_logic_1164.all;

entity epbmjs is
  port (zw : buffer std_logic; gnqnftlkco : in string(5 to 1));
end epbmjs;

library ieee;
use ieee.std_logic_1164.all;

architecture kzshhvpg of epbmjs is
  signal kgdkm : real_vector(4 to 1);
  signal atfgzrqo : integer;
  signal fh : severity_level;
  signal zbjiyjulzl : std_logic_vector(1 downto 2);
  signal uuigrm : real;
  signal ey : std_logic_vector(1 downto 2);
  signal elnnoymt : real;
begin
  ep : entity work.keaonn
    port map (ydwntvx => elnnoymt, qwxfgmp => zw, pkutwpajp => ey);
  ukhvfacpty : entity work.keaonn
    port map (ydwntvx => uuigrm, qwxfgmp => zw, pkutwpajp => zbjiyjulzl);
  k : entity work.ptlcra
    port map (zvihkhy => fh, iidvxnqi => atfgzrqo, s => kgdkm);
  
  -- Single-driven assignments
  kgdkm <= (others => 0.0);
  atfgzrqo <= atfgzrqo;
  
  -- Multi-driven assignments
  zw <= 'W';
end kzshhvpg;



-- Seed after: 16630411181156408440,4483133019030050441
