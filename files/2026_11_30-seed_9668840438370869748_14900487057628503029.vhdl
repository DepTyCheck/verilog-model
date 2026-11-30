-- Seed: 9668840438370869748,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity oajpvk is
  port (rr : in std_logic_vector(1 downto 4));
end oajpvk;

architecture lle of oajpvk is
  
begin
  
end lle;

library ieee;
use ieee.std_logic_1164.all;

entity mxilgtxbm is
  port (qcxnikgw : out std_logic);
end mxilgtxbm;

library ieee;
use ieee.std_logic_1164.all;

architecture c of mxilgtxbm is
  signal lfuro : std_logic_vector(1 downto 4);
begin
  fk : entity work.oajpvk
    port map (rr => lfuro);
end c;

library ieee;
use ieee.std_logic_1164.all;

entity ngoqz is
  port (igwyhq : buffer boolean_vector(3 downto 3); buhenqvbda : linkage std_logic);
end ngoqz;

library ieee;
use ieee.std_logic_1164.all;

architecture rnq of ngoqz is
  signal q : std_logic_vector(1 downto 4);
  signal myxqikodgm : std_logic_vector(1 downto 4);
  signal sjsncvyqwc : std_logic;
begin
  frdcynyje : entity work.mxilgtxbm
    port map (qcxnikgw => sjsncvyqwc);
  drgq : entity work.oajpvk
    port map (rr => myxqikodgm);
  waxmwauyen : entity work.oajpvk
    port map (rr => myxqikodgm);
  wduvsvfnt : entity work.oajpvk
    port map (rr => q);
  
  -- Single-driven assignments
  igwyhq <= igwyhq;
end rnq;



-- Seed after: 16372353020499687914,14900487057628503029
