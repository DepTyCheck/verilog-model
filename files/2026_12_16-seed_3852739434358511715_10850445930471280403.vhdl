-- Seed: 3852739434358511715,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity htmac is
  port (xi : inout boolean; uahjpofe : linkage std_logic; fgvhknxavx : inout std_logic_vector(3 to 0); bcngqxvcd : in time);
end htmac;

architecture zjg of htmac is
  
begin
  -- Single-driven assignments
  xi <= FALSE;
  
  -- Multi-driven assignments
  fgvhknxavx <= fgvhknxavx;
  fgvhknxavx <= fgvhknxavx;
  fgvhknxavx <= (others => '0');
end zjg;

library ieee;
use ieee.std_logic_1164.all;

entity pbcwfwdj is
  port (mgs : linkage std_logic; c : in real; m : in std_logic_vector(4 downto 2));
end pbcwfwdj;

library ieee;
use ieee.std_logic_1164.all;

architecture gkwf of pbcwfwdj is
  signal rw : time;
  signal cbroyjxem : std_logic;
  signal md : boolean;
  signal ihvnzvk : time;
  signal qozs : std_logic;
  signal vqbeoppnnj : boolean;
  signal ggxirawz : boolean;
  signal dwjiihbs : time;
  signal oonm : std_logic_vector(3 to 0);
  signal kofcszwy : std_logic;
  signal xifou : boolean;
begin
  evcdbawpvw : entity work.htmac
    port map (xi => xifou, uahjpofe => kofcszwy, fgvhknxavx => oonm, bcngqxvcd => dwjiihbs);
  aggkowsplh : entity work.htmac
    port map (xi => ggxirawz, uahjpofe => mgs, fgvhknxavx => oonm, bcngqxvcd => dwjiihbs);
  rpn : entity work.htmac
    port map (xi => vqbeoppnnj, uahjpofe => qozs, fgvhknxavx => oonm, bcngqxvcd => ihvnzvk);
  oqxmyknhx : entity work.htmac
    port map (xi => md, uahjpofe => cbroyjxem, fgvhknxavx => oonm, bcngqxvcd => rw);
  
  -- Single-driven assignments
  dwjiihbs <= 4_0_3 ns;
  
  -- Multi-driven assignments
  kofcszwy <= 'U';
  kofcszwy <= 'L';
end gkwf;



-- Seed after: 11370532714522525676,10850445930471280403
