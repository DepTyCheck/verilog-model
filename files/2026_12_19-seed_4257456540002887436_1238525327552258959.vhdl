-- Seed: 4257456540002887436,1238525327552258959

entity tpla is
  port (juglcqulev : linkage character; hzpmxi : inout character);
end tpla;

architecture dgbshndfth of tpla is
  
begin
  -- Single-driven assignments
  hzpmxi <= 's';
end dgbshndfth;

library ieee;
use ieee.std_logic_1164.all;

entity m is
  port (nihmfyukpj : inout std_logic);
end m;

architecture yks of m is
  
begin
  -- Multi-driven assignments
  nihmfyukpj <= nihmfyukpj;
  nihmfyukpj <= '0';
  nihmfyukpj <= 'H';
end yks;

library ieee;
use ieee.std_logic_1164.all;

entity mjhjziick is
  port (ciijixk : out bit; kmhodoeqf : out std_logic);
end mjhjziick;

architecture nnh of mjhjziick is
  
begin
  -- Single-driven assignments
  ciijixk <= ciijixk;
end nnh;

library ieee;
use ieee.std_logic_1164.all;

entity cml is
  port (oiskbtn : inout std_logic_vector(4 downto 1); t : in boolean);
end cml;

library ieee;
use ieee.std_logic_1164.all;

architecture wg of cml is
  signal afh : bit;
  signal lt : std_logic;
  signal lcadj : bit;
begin
  iclix : entity work.mjhjziick
    port map (ciijixk => lcadj, kmhodoeqf => lt);
  iduzk : entity work.mjhjziick
    port map (ciijixk => afh, kmhodoeqf => lt);
  
  -- Multi-driven assignments
  oiskbtn <= ('U', '0', '0', 'L');
  oiskbtn <= oiskbtn;
end wg;



-- Seed after: 10274630111158254319,1238525327552258959
