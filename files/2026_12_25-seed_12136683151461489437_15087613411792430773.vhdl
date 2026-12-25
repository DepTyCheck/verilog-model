-- Seed: 12136683151461489437,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity a is
  port (nj : buffer std_logic_vector(2 downto 4));
end a;

architecture c of a is
  
begin
  -- Multi-driven assignments
  nj <= nj;
  nj <= (others => '0');
  nj <= (others => '0');
  nj <= (others => '0');
end c;

entity mgb is
  port (z : out boolean_vector(1 to 4); jo : in real; qnazduwogz : out time; btyyktf : inout time);
end mgb;

library ieee;
use ieee.std_logic_1164.all;

architecture rt of mgb is
  signal vc : std_logic_vector(2 downto 4);
  signal xbzvuwgnq : std_logic_vector(2 downto 4);
begin
  szjm : entity work.a
    port map (nj => xbzvuwgnq);
  ujukwkko : entity work.a
    port map (nj => vc);
  
  -- Single-driven assignments
  btyyktf <= 4.223 ns;
  
  -- Multi-driven assignments
  vc <= xbzvuwgnq;
  xbzvuwgnq <= "";
end rt;

entity keacjcyscy is
  port (qqffci : in time_vector(4 downto 3); htjdkxqcbn : buffer time; wulirxykup : inout integer);
end keacjcyscy;

library ieee;
use ieee.std_logic_1164.all;

architecture wpj of keacjcyscy is
  signal zgklk : std_logic_vector(2 downto 4);
  signal jgvgdrd : std_logic_vector(2 downto 4);
begin
  qwlebbcaqb : entity work.a
    port map (nj => jgvgdrd);
  b : entity work.a
    port map (nj => zgklk);
  lkttbr : entity work.a
    port map (nj => jgvgdrd);
  
  -- Single-driven assignments
  wulirxykup <= 121;
  htjdkxqcbn <= htjdkxqcbn;
  
  -- Multi-driven assignments
  zgklk <= (others => '0');
  zgklk <= (others => '0');
  jgvgdrd <= (others => '0');
  jgvgdrd <= (others => '0');
end wpj;

library ieee;
use ieee.std_logic_1164.all;

entity bfx is
  port (erqtz : in std_logic; uoiacldi : out real_vector(0 to 0));
end bfx;

library ieee;
use ieee.std_logic_1164.all;

architecture drds of bfx is
  signal qxwfvftaoz : std_logic_vector(2 downto 4);
begin
  statuyu : entity work.a
    port map (nj => qxwfvftaoz);
  uecoces : entity work.a
    port map (nj => qxwfvftaoz);
  
  -- Single-driven assignments
  uoiacldi <= uoiacldi;
  
  -- Multi-driven assignments
  qxwfvftaoz <= qxwfvftaoz;
end drds;



-- Seed after: 2449252855722553435,15087613411792430773
