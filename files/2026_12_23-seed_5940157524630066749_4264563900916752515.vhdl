-- Seed: 5940157524630066749,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity do is
  port (zlk : buffer std_logic_vector(1 downto 0));
end do;

architecture shyffnin of do is
  
begin
  -- Multi-driven assignments
  zlk <= ('1', '0');
  zlk <= ('1', 'X');
  zlk <= zlk;
  zlk <= "1L";
end shyffnin;

library ieee;
use ieee.std_logic_1164.all;

entity ytttbmmvgh is
  port (vwrldyrjsh : buffer std_logic; hr : inout std_logic);
end ytttbmmvgh;

library ieee;
use ieee.std_logic_1164.all;

architecture ojg of ytttbmmvgh is
  signal csqqqwhn : std_logic_vector(1 downto 0);
  signal sbejou : std_logic_vector(1 downto 0);
begin
  pdsghynj : entity work.do
    port map (zlk => sbejou);
  su : entity work.do
    port map (zlk => csqqqwhn);
  
  -- Multi-driven assignments
  hr <= vwrldyrjsh;
  hr <= vwrldyrjsh;
end ojg;

entity miaqondpm is
  port (svti : in real_vector(4 downto 3));
end miaqondpm;

architecture yvf of miaqondpm is
  
begin
  
end yvf;

library ieee;
use ieee.std_logic_1164.all;

entity vtu is
  port (t : inout boolean; ffz : out string(5 downto 4); cnl : buffer std_logic);
end vtu;

library ieee;
use ieee.std_logic_1164.all;

architecture ilyapin of vtu is
  signal cqmzsl : std_logic_vector(1 downto 0);
  signal ikd : std_logic;
  signal rshgqj : std_logic_vector(1 downto 0);
begin
  umuhyelsy : entity work.do
    port map (zlk => rshgqj);
  fghnruqcxt : entity work.do
    port map (zlk => rshgqj);
  yjnkjgj : entity work.ytttbmmvgh
    port map (vwrldyrjsh => ikd, hr => ikd);
  cegbrhsenw : entity work.do
    port map (zlk => cqmzsl);
  
  -- Single-driven assignments
  ffz <= ffz;
  t <= t;
end ilyapin;



-- Seed after: 16023792407236569787,4264563900916752515
