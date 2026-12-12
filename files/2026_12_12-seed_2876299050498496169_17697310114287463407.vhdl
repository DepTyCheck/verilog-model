-- Seed: 2876299050498496169,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (mawmudghi : linkage std_logic; m : inout time_vector(4 downto 3); rinereaaw : inout integer_vector(3 to 1); zjyok : in time);
end l;

architecture vbeyw of l is
  
begin
  -- Single-driven assignments
  rinereaaw <= rinereaaw;
  m <= (16#A_B# fs, 1 us);
end vbeyw;

library ieee;
use ieee.std_logic_1164.all;

entity hrf is
  port (wtddxsfc : out std_logic_vector(3 to 0); bnawm : linkage real; pxnvpm : inout time);
end hrf;

library ieee;
use ieee.std_logic_1164.all;

architecture vphhg of hrf is
  signal lgutn : time;
  signal tvkky : integer_vector(3 to 1);
  signal ahccm : time_vector(4 downto 3);
  signal ghsocuwsy : std_logic;
  signal sizlxzqmk : integer_vector(3 to 1);
  signal qzjb : time_vector(4 downto 3);
  signal vzyhzwf : std_logic;
  signal xbcafyv : time;
  signal kybyli : integer_vector(3 to 1);
  signal qcobs : time_vector(4 downto 3);
  signal ahbfxfj : std_logic;
begin
  mdskx : entity work.l
    port map (mawmudghi => ahbfxfj, m => qcobs, rinereaaw => kybyli, zjyok => xbcafyv);
  akp : entity work.l
    port map (mawmudghi => vzyhzwf, m => qzjb, rinereaaw => sizlxzqmk, zjyok => pxnvpm);
  gye : entity work.l
    port map (mawmudghi => ghsocuwsy, m => ahccm, rinereaaw => tvkky, zjyok => lgutn);
  
  -- Single-driven assignments
  pxnvpm <= pxnvpm;
  xbcafyv <= 1 hr;
  
  -- Multi-driven assignments
  wtddxsfc <= "";
end vphhg;

entity rznmosn is
  port (rgqkaz : linkage character);
end rznmosn;

library ieee;
use ieee.std_logic_1164.all;

architecture oavjanzo of rznmosn is
  signal pes : integer_vector(3 to 1);
  signal xsjvznec : time_vector(4 downto 3);
  signal vvk : std_logic;
  signal nomohsqz : integer_vector(3 to 1);
  signal rdhvikh : time_vector(4 downto 3);
  signal uaun : std_logic;
  signal fdg : time;
  signal f : real;
  signal dxkwzibqm : std_logic_vector(3 to 0);
begin
  xydcgw : entity work.hrf
    port map (wtddxsfc => dxkwzibqm, bnawm => f, pxnvpm => fdg);
  ncbbmk : entity work.l
    port map (mawmudghi => uaun, m => rdhvikh, rinereaaw => nomohsqz, zjyok => fdg);
  flsrz : entity work.l
    port map (mawmudghi => vvk, m => xsjvznec, rinereaaw => pes, zjyok => fdg);
  
  -- Multi-driven assignments
  vvk <= '-';
end oavjanzo;



-- Seed after: 4586599841763507016,17697310114287463407
