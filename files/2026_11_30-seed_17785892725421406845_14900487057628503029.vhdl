-- Seed: 17785892725421406845,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity dzainttqqr is
  port (wqca : in real_vector(4 downto 2); oks : in std_logic_vector(4 downto 4));
end dzainttqqr;

architecture zlietyrmxv of dzainttqqr is
  
begin
  
end zlietyrmxv;

library ieee;
use ieee.std_logic_1164.all;

entity ywtbyz is
  port (rlmwrtzy : buffer time; knkvx : in std_logic);
end ywtbyz;

library ieee;
use ieee.std_logic_1164.all;

architecture raqk of ywtbyz is
  signal swpu : std_logic_vector(4 downto 4);
  signal gdr : real_vector(4 downto 2);
  signal gwkhacajql : std_logic_vector(4 downto 4);
  signal dmmefn : real_vector(4 downto 2);
begin
  sdxc : entity work.dzainttqqr
    port map (wqca => dmmefn, oks => gwkhacajql);
  jrbu : entity work.dzainttqqr
    port map (wqca => gdr, oks => swpu);
  
  -- Multi-driven assignments
  gwkhacajql <= gwkhacajql;
  swpu <= "0";
end raqk;

library ieee;
use ieee.std_logic_1164.all;

entity asyhvrvu is
  port (ov : out std_logic_vector(0 to 3); ladnmqptu : out bit; sixkaziv : in std_logic);
end asyhvrvu;

architecture bzpzxhdxd of asyhvrvu is
  
begin
  -- Single-driven assignments
  ladnmqptu <= '1';
end bzpzxhdxd;

library ieee;
use ieee.std_logic_1164.all;

entity fep is
  port (mztxmeafft : buffer boolean; hgvcx : buffer std_logic; g : in std_logic_vector(4 to 0); sequsy : buffer std_logic);
end fep;

library ieee;
use ieee.std_logic_1164.all;

architecture pel of fep is
  signal nqcsibnh : std_logic_vector(4 downto 4);
  signal rsfupkn : real_vector(4 downto 2);
  signal mpmbyuw : std_logic;
  signal ptdmfvt : time;
begin
  pxqskgiouz : entity work.ywtbyz
    port map (rlmwrtzy => ptdmfvt, knkvx => mpmbyuw);
  u : entity work.dzainttqqr
    port map (wqca => rsfupkn, oks => nqcsibnh);
  
  -- Single-driven assignments
  mztxmeafft <= mztxmeafft;
  rsfupkn <= rsfupkn;
  
  -- Multi-driven assignments
  mpmbyuw <= 'H';
  mpmbyuw <= 'W';
end pel;



-- Seed after: 7655733236591538586,14900487057628503029
