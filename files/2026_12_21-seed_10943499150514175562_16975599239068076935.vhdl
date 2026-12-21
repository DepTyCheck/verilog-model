-- Seed: 10943499150514175562,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity qsq is
  port (u : buffer boolean_vector(4 to 4); es : in std_logic_vector(1 downto 1); log : out bit_vector(1 downto 2); f : out std_logic_vector(1 to 2));
end qsq;

architecture i of qsq is
  
begin
  -- Single-driven assignments
  log <= (others => '0');
  u <= (others => TRUE);
  
  -- Multi-driven assignments
  f <= f;
  f <= "ZL";
  f <= f;
end i;

entity atfzkl is
  port (gntklcetc : linkage real; yiterqe : out time);
end atfzkl;

library ieee;
use ieee.std_logic_1164.all;

architecture ycdon of atfzkl is
  signal frkgbrlzqb : std_logic_vector(1 to 2);
  signal pywlife : bit_vector(1 downto 2);
  signal zoitecpg : std_logic_vector(1 downto 1);
  signal ilzixo : boolean_vector(4 to 4);
begin
  bspzcski : entity work.qsq
    port map (u => ilzixo, es => zoitecpg, log => pywlife, f => frkgbrlzqb);
  
  -- Multi-driven assignments
  frkgbrlzqb <= "0W";
  zoitecpg <= (others => '0');
end ycdon;

library ieee;
use ieee.std_logic_1164.all;

entity c is
  port (auuqhnudp : in time; vytowzmf : out std_logic; x : linkage real);
end c;

library ieee;
use ieee.std_logic_1164.all;

architecture dxyqq of c is
  signal sweoi : std_logic_vector(1 to 2);
  signal gmkklbh : bit_vector(1 downto 2);
  signal abjlcxkiu : std_logic_vector(1 downto 1);
  signal lsihoexab : boolean_vector(4 to 4);
begin
  oam : entity work.qsq
    port map (u => lsihoexab, es => abjlcxkiu, log => gmkklbh, f => sweoi);
  
  -- Multi-driven assignments
  vytowzmf <= vytowzmf;
  vytowzmf <= 'Z';
  sweoi <= ('0', 'X');
  vytowzmf <= 'Z';
end dxyqq;



-- Seed after: 4086184418821372366,16975599239068076935
