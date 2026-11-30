-- Seed: 12977372137912434426,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity adjlnxz is
  port (ostc : buffer std_logic; rnz : in std_logic_vector(3 to 0); ie : inout integer);
end adjlnxz;

architecture ipnjsvcc of adjlnxz is
  
begin
  -- Single-driven assignments
  ie <= 8#4#;
  
  -- Multi-driven assignments
  ostc <= ostc;
  ostc <= 'X';
  ostc <= 'H';
  ostc <= ostc;
end ipnjsvcc;

library ieee;
use ieee.std_logic_1164.all;

entity co is
  port (yf : in severity_level; nxyxgnwilp : inout std_logic_vector(2 downto 2); kgphfres : in time);
end co;

library ieee;
use ieee.std_logic_1164.all;

architecture rzanz of co is
  signal rnzmncujg : integer;
  signal z : std_logic;
  signal dlvzchyl : integer;
  signal zxqnvcu : std_logic;
  signal naapayj : integer;
  signal nqs : std_logic_vector(3 to 0);
  signal oyxnlpxzcr : std_logic;
begin
  jsu : entity work.adjlnxz
    port map (ostc => oyxnlpxzcr, rnz => nqs, ie => naapayj);
  veffc : entity work.adjlnxz
    port map (ostc => zxqnvcu, rnz => nqs, ie => dlvzchyl);
  pepzctj : entity work.adjlnxz
    port map (ostc => z, rnz => nqs, ie => rnzmncujg);
  
  -- Multi-driven assignments
  nxyxgnwilp <= (others => 'Z');
  oyxnlpxzcr <= zxqnvcu;
  z <= oyxnlpxzcr;
  nqs <= nqs;
end rzanz;

entity ccfokngom is
  port (xojrimow : in time_vector(1 downto 4));
end ccfokngom;

library ieee;
use ieee.std_logic_1164.all;

architecture xajqb of ccfokngom is
  signal mkzypo : integer;
  signal ylqzoihzb : std_logic_vector(3 to 0);
  signal thgjy : std_logic;
  signal vsnoire : time;
  signal ayjtaqmgfl : std_logic_vector(2 downto 2);
  signal kvwedfsev : severity_level;
begin
  vtx : entity work.co
    port map (yf => kvwedfsev, nxyxgnwilp => ayjtaqmgfl, kgphfres => vsnoire);
  xmzpxvono : entity work.adjlnxz
    port map (ostc => thgjy, rnz => ylqzoihzb, ie => mkzypo);
  
  -- Single-driven assignments
  kvwedfsev <= kvwedfsev;
  vsnoire <= vsnoire;
  
  -- Multi-driven assignments
  ayjtaqmgfl <= ayjtaqmgfl;
  ayjtaqmgfl <= ayjtaqmgfl;
  ayjtaqmgfl <= "-";
  ayjtaqmgfl <= ayjtaqmgfl;
end xajqb;

library ieee;
use ieee.std_logic_1164.all;

entity ruciexgpyk is
  port (wnclzwdxql : buffer std_logic; iy : out std_logic_vector(1 downto 4); ghrktmos : in integer);
end ruciexgpyk;

architecture hzyg of ruciexgpyk is
  signal fjjlv : time_vector(1 downto 4);
begin
  wrhokik : entity work.ccfokngom
    port map (xojrimow => fjjlv);
  
  -- Single-driven assignments
  fjjlv <= (others => 0 ns);
end hzyg;



-- Seed after: 16745573996074812587,7238686350823622105
