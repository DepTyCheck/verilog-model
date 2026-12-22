-- Seed: 5987580443966000078,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity ceexp is
  port (jznkadei : in std_logic; raobnt : inout std_logic_vector(1 to 4); djz : in time);
end ceexp;

architecture naqrxojkim of ceexp is
  
begin
  -- Multi-driven assignments
  raobnt <= raobnt;
  raobnt <= raobnt;
  raobnt <= ('L', '-', 'L', 'X');
end naqrxojkim;

entity tc is
  port (hhgwr : inout time; pdzauctj : buffer real; lwcpuxb : out character);
end tc;

library ieee;
use ieee.std_logic_1164.all;

architecture uceh of tc is
  signal v : time;
  signal tdojntcu : std_logic_vector(1 to 4);
  signal iitbm : std_logic;
  signal dakwo : time;
  signal krpu : std_logic_vector(1 to 4);
  signal unxpcvpuec : std_logic;
begin
  tlxxx : entity work.ceexp
    port map (jznkadei => unxpcvpuec, raobnt => krpu, djz => dakwo);
  jdyv : entity work.ceexp
    port map (jznkadei => iitbm, raobnt => tdojntcu, djz => v);
  
  -- Single-driven assignments
  pdzauctj <= 8#3_6_6_6.3#;
  
  -- Multi-driven assignments
  unxpcvpuec <= 'X';
  tdojntcu <= krpu;
end uceh;

library ieee;
use ieee.std_logic_1164.all;

entity aeyroyk is
  port (xwwuqugpqa : inout integer; vtov : in integer; vauqsjic : out std_logic_vector(2 to 3));
end aeyroyk;

library ieee;
use ieee.std_logic_1164.all;

architecture ibnyzpt of aeyroyk is
  signal mttdfg : time;
  signal yghsy : std_logic_vector(1 to 4);
  signal sfaagd : std_logic;
begin
  btgrr : entity work.ceexp
    port map (jznkadei => sfaagd, raobnt => yghsy, djz => mttdfg);
  
  -- Multi-driven assignments
  vauqsjic <= vauqsjic;
  sfaagd <= sfaagd;
  vauqsjic <= "UL";
  yghsy <= ('L', 'H', 'U', 'W');
end ibnyzpt;



-- Seed after: 7254748453485996914,413211961850910359
