-- Seed: 2330978799562076420,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity trdusbsdi is
  port (shbfsdxe : buffer real_vector(0 to 4); rt : buffer std_logic; ehynvucg : in time);
end trdusbsdi;

architecture wvbm of trdusbsdi is
  
begin
  -- Single-driven assignments
  shbfsdxe <= (1420.3_0, 2#1_0.1#, 8#65007.464#, 00214.2, 2#0.111#);
end wvbm;

entity sbjj is
  port (ldnz : out boolean_vector(1 downto 4));
end sbjj;

library ieee;
use ieee.std_logic_1164.all;

architecture ftbcrf of sbjj is
  signal qzrgklsggg : real_vector(0 to 4);
  signal rz : time;
  signal wkguwuvwj : real_vector(0 to 4);
  signal dvfxejp : time;
  signal vgwu : std_logic;
  signal zesc : real_vector(0 to 4);
begin
  ebrwzwovnv : entity work.trdusbsdi
    port map (shbfsdxe => zesc, rt => vgwu, ehynvucg => dvfxejp);
  qu : entity work.trdusbsdi
    port map (shbfsdxe => wkguwuvwj, rt => vgwu, ehynvucg => rz);
  hxy : entity work.trdusbsdi
    port map (shbfsdxe => qzrgklsggg, rt => vgwu, ehynvucg => rz);
  
  -- Single-driven assignments
  dvfxejp <= 16#9E# ps;
  rz <= 34204 ns;
  ldnz <= (others => TRUE);
  
  -- Multi-driven assignments
  vgwu <= 'Z';
  vgwu <= 'Z';
  vgwu <= vgwu;
  vgwu <= 'X';
end ftbcrf;

library ieee;
use ieee.std_logic_1164.all;

entity x is
  port (jofo : out time_vector(3 to 4); c : inout boolean; wvxxotvvqq : linkage std_logic_vector(2 downto 1));
end x;

library ieee;
use ieee.std_logic_1164.all;

architecture ennwaa of x is
  signal euqhpk : boolean_vector(1 downto 4);
  signal j : time;
  signal maxlwfrg : std_logic;
  signal jixqmnbkn : real_vector(0 to 4);
begin
  ds : entity work.trdusbsdi
    port map (shbfsdxe => jixqmnbkn, rt => maxlwfrg, ehynvucg => j);
  fwjpt : entity work.sbjj
    port map (ldnz => euqhpk);
  
  -- Single-driven assignments
  c <= c;
  
  -- Multi-driven assignments
  maxlwfrg <= '-';
  maxlwfrg <= 'L';
end ennwaa;

library ieee;
use ieee.std_logic_1164.all;

entity jsqvgiqygc is
  port (bkddmm : inout std_logic; anhpxyrhvv : in real);
end jsqvgiqygc;

architecture rujlmll of jsqvgiqygc is
  
begin
  -- Multi-driven assignments
  bkddmm <= bkddmm;
  bkddmm <= 'X';
end rujlmll;



-- Seed after: 13790089075115411636,7483803100266808925
