-- Seed: 4402823011889074892,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity kvltmidt is
  port (kif : in std_logic; vt : inout time_vector(4 downto 2); mxiotytvrs : buffer real);
end kvltmidt;

architecture irmqye of kvltmidt is
  
begin
  -- Single-driven assignments
  mxiotytvrs <= 2_4_3.1_2_4_4;
  vt <= vt;
end irmqye;

library ieee;
use ieee.std_logic_1164.all;

entity chjurrsopl is
  port (suk : linkage boolean_vector(0 to 1); rdcbzhwkdj : out std_logic);
end chjurrsopl;

library ieee;
use ieee.std_logic_1164.all;

architecture hgftuu of chjurrsopl is
  signal b : real;
  signal cftmk : time_vector(4 downto 2);
  signal boj : real;
  signal jwytopjse : time_vector(4 downto 2);
  signal z : std_logic;
  signal qwbx : real;
  signal bmeoat : time_vector(4 downto 2);
begin
  g : entity work.kvltmidt
    port map (kif => rdcbzhwkdj, vt => bmeoat, mxiotytvrs => qwbx);
  mtuofghi : entity work.kvltmidt
    port map (kif => z, vt => jwytopjse, mxiotytvrs => boj);
  biso : entity work.kvltmidt
    port map (kif => rdcbzhwkdj, vt => cftmk, mxiotytvrs => b);
  
  -- Multi-driven assignments
  rdcbzhwkdj <= '0';
end hgftuu;



-- Seed after: 11001976720981571040,15087613411792430773
