-- Seed: 8845626840713904720,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity hgghscosyr is
  port (tfkgcnn : in std_logic; qo : inout std_logic_vector(3 downto 1));
end hgghscosyr;

architecture resllnx of hgghscosyr is
  
begin
  -- Multi-driven assignments
  qo <= "100";
  qo <= qo;
end resllnx;

library ieee;
use ieee.std_logic_1164.all;

entity jftdc is
  port (oyf : inout bit; bx : out std_logic; pvoqfshepn : in time; ylv : in std_logic_vector(0 downto 0));
end jftdc;

library ieee;
use ieee.std_logic_1164.all;

architecture pvpuysdb of jftdc is
  signal okrbdt : std_logic_vector(3 downto 1);
  signal clkoh : std_logic;
  signal ifewdqh : std_logic;
  signal en : std_logic;
  signal ddsjsmyovo : std_logic_vector(3 downto 1);
begin
  eprvsdl : entity work.hgghscosyr
    port map (tfkgcnn => bx, qo => ddsjsmyovo);
  ramhnygrji : entity work.hgghscosyr
    port map (tfkgcnn => en, qo => ddsjsmyovo);
  gyhzkmv : entity work.hgghscosyr
    port map (tfkgcnn => ifewdqh, qo => ddsjsmyovo);
  vjphc : entity work.hgghscosyr
    port map (tfkgcnn => clkoh, qo => okrbdt);
  
  -- Single-driven assignments
  oyf <= '0';
  
  -- Multi-driven assignments
  okrbdt <= ddsjsmyovo;
end pvpuysdb;



-- Seed after: 14008018501615574929,12666732293717370003
