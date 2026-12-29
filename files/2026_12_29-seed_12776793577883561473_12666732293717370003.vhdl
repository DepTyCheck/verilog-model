-- Seed: 12776793577883561473,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity lzlkjhoz is
  port (dswhli : buffer boolean_vector(4 to 0); uvgpjlnno : out std_logic_vector(0 downto 4); idiyraictd : out bit);
end lzlkjhoz;

architecture r of lzlkjhoz is
  
begin
  -- Single-driven assignments
  idiyraictd <= idiyraictd;
  dswhli <= (others => TRUE);
  
  -- Multi-driven assignments
  uvgpjlnno <= "";
end r;

library ieee;
use ieee.std_logic_1164.all;

entity nfphso is
  port (s : inout bit; bcwpgnbon : in std_logic_vector(0 downto 0); drak : out std_logic_vector(1 to 3));
end nfphso;

library ieee;
use ieee.std_logic_1164.all;

architecture g of nfphso is
  signal gxjhsiu : bit;
  signal szho : std_logic_vector(0 downto 4);
  signal f : boolean_vector(4 to 0);
  signal i : boolean_vector(4 to 0);
  signal pcvcfjndiu : bit;
  signal zjj : std_logic_vector(0 downto 4);
  signal hsmbbylel : boolean_vector(4 to 0);
  signal k : bit;
  signal fq : std_logic_vector(0 downto 4);
  signal pr : boolean_vector(4 to 0);
begin
  ikv : entity work.lzlkjhoz
    port map (dswhli => pr, uvgpjlnno => fq, idiyraictd => k);
  mzmzjw : entity work.lzlkjhoz
    port map (dswhli => hsmbbylel, uvgpjlnno => zjj, idiyraictd => pcvcfjndiu);
  mm : entity work.lzlkjhoz
    port map (dswhli => i, uvgpjlnno => fq, idiyraictd => s);
  sswiag : entity work.lzlkjhoz
    port map (dswhli => f, uvgpjlnno => szho, idiyraictd => gxjhsiu);
  
  -- Multi-driven assignments
  zjj <= "";
end g;

entity viwodzsel is
  port (sdznm : buffer time_vector(0 downto 2); v : in severity_level; uwgtrwtye : linkage time);
end viwodzsel;

architecture eiawdfsrjq of viwodzsel is
  
begin
  -- Single-driven assignments
  sdznm <= sdznm;
end eiawdfsrjq;

library ieee;
use ieee.std_logic_1164.all;

entity alehik is
  port (ysc : buffer boolean_vector(2 to 2); ouzwzhmik : out std_logic; moavco : out time; zgmwbi : linkage std_logic_vector(3 downto 3));
end alehik;

library ieee;
use ieee.std_logic_1164.all;

architecture ooa of alehik is
  signal c : std_logic_vector(1 to 3);
  signal qqtbehhefx : std_logic_vector(0 downto 0);
  signal oflyuz : bit;
  signal hnderpm : bit;
  signal jxvz : std_logic_vector(0 downto 4);
  signal jbkqjft : boolean_vector(4 to 0);
  signal a : severity_level;
  signal qgsgk : time_vector(0 downto 2);
begin
  krhwb : entity work.viwodzsel
    port map (sdznm => qgsgk, v => a, uwgtrwtye => moavco);
  azn : entity work.lzlkjhoz
    port map (dswhli => jbkqjft, uvgpjlnno => jxvz, idiyraictd => hnderpm);
  vzqxn : entity work.nfphso
    port map (s => oflyuz, bcwpgnbon => qqtbehhefx, drak => c);
  
  -- Single-driven assignments
  ysc <= ysc;
  a <= NOTE;
  
  -- Multi-driven assignments
  jxvz <= jxvz;
  ouzwzhmik <= ouzwzhmik;
  qqtbehhefx <= qqtbehhefx;
  jxvz <= (others => '0');
end ooa;



-- Seed after: 1086286758372413963,12666732293717370003
