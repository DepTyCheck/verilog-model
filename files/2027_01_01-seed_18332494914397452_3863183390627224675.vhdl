-- Seed: 18332494914397452,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity fmxckf is
  port (pzkucxffwb : inout integer_vector(4 downto 3); dvcmohm : linkage std_logic_vector(0 downto 1));
end fmxckf;

architecture h of fmxckf is
  
begin
  
end h;

entity fhlthek is
  port (q : inout real);
end fhlthek;

library ieee;
use ieee.std_logic_1164.all;

architecture ixv of fhlthek is
  signal bhxd : std_logic_vector(0 downto 1);
  signal aruezlvcqy : integer_vector(4 downto 3);
begin
  yjos : entity work.fmxckf
    port map (pzkucxffwb => aruezlvcqy, dvcmohm => bhxd);
  
  -- Single-driven assignments
  q <= 2#000.11#;
  
  -- Multi-driven assignments
  bhxd <= bhxd;
  bhxd <= (others => '0');
end ixv;

entity vqc is
  port (oqrdjnq : inout time; vxwhaw : in real; xwap : linkage boolean_vector(3 to 2));
end vqc;

library ieee;
use ieee.std_logic_1164.all;

architecture uq of vqc is
  signal llthxwfapa : real;
  signal fdjmze : real;
  signal foww : std_logic_vector(0 downto 1);
  signal kxuplq : integer_vector(4 downto 3);
  signal bzdh : std_logic_vector(0 downto 1);
  signal rtqdazq : integer_vector(4 downto 3);
begin
  uy : entity work.fmxckf
    port map (pzkucxffwb => rtqdazq, dvcmohm => bzdh);
  ysp : entity work.fmxckf
    port map (pzkucxffwb => kxuplq, dvcmohm => foww);
  jxauhbneow : entity work.fhlthek
    port map (q => fdjmze);
  xs : entity work.fhlthek
    port map (q => llthxwfapa);
  
  -- Single-driven assignments
  oqrdjnq <= 2_2_4_1.4_4_2_2 ms;
  
  -- Multi-driven assignments
  bzdh <= (others => '0');
end uq;



-- Seed after: 4121493805995463550,3863183390627224675
