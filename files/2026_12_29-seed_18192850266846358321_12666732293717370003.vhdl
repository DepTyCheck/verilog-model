-- Seed: 18192850266846358321,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity dr is
  port (wtoet : out std_logic_vector(2 to 2); zgx : out real; icbhd : in std_logic_vector(0 to 1));
end dr;

architecture nmzpwmlzh of dr is
  
begin
  -- Single-driven assignments
  zgx <= 344.10224;
  
  -- Multi-driven assignments
  wtoet <= (others => 'W');
  wtoet <= (others => 'W');
  wtoet <= (others => '-');
end nmzpwmlzh;

entity tbxeqal is
  port (ugq : out severity_level; jacxyv : inout time_vector(2 downto 2); cstm : in boolean; awxcakxora : inout integer);
end tbxeqal;

library ieee;
use ieee.std_logic_1164.all;

architecture krtyac of tbxeqal is
  signal flpfh : std_logic_vector(0 to 1);
  signal crxvqr : real;
  signal iaqivdxssy : std_logic_vector(2 to 2);
  signal khzro : std_logic_vector(0 to 1);
  signal toxpei : real;
  signal gxqqcj : std_logic_vector(2 to 2);
begin
  afkp : entity work.dr
    port map (wtoet => gxqqcj, zgx => toxpei, icbhd => khzro);
  bbq : entity work.dr
    port map (wtoet => iaqivdxssy, zgx => crxvqr, icbhd => flpfh);
  
  -- Single-driven assignments
  awxcakxora <= awxcakxora;
  ugq <= ERROR;
  jacxyv <= jacxyv;
  
  -- Multi-driven assignments
  gxqqcj <= "U";
  flpfh <= khzro;
  gxqqcj <= iaqivdxssy;
end krtyac;

entity tkb is
  port (sbnef : inout integer; gmrhpmq : linkage integer; qa : out character);
end tkb;

library ieee;
use ieee.std_logic_1164.all;

architecture ejgcld of tkb is
  signal gxsty : std_logic_vector(0 to 1);
  signal ojlhkkbph : real;
  signal ye : std_logic_vector(2 to 2);
begin
  yqr : entity work.dr
    port map (wtoet => ye, zgx => ojlhkkbph, icbhd => gxsty);
  
  -- Single-driven assignments
  qa <= qa;
  sbnef <= sbnef;
  
  -- Multi-driven assignments
  ye <= ye;
  ye <= (others => 'X');
  ye <= (others => 'L');
end ejgcld;

library ieee;
use ieee.std_logic_1164.all;

entity vfwmvkpg is
  port (rotmqvbu : out time; jdepvpmyj : buffer std_logic; usqjsprdip : inout integer; ftpl : linkage std_logic_vector(2 downto 3));
end vfwmvkpg;

library ieee;
use ieee.std_logic_1164.all;

architecture q of vfwmvkpg is
  signal ew : integer;
  signal wq : boolean;
  signal buukrvllxg : time_vector(2 downto 2);
  signal abyeqyre : severity_level;
  signal mvsgzfou : std_logic_vector(0 to 1);
  signal trbflab : real;
  signal fxhvwoqbt : std_logic_vector(2 to 2);
  signal gyvmism : character;
  signal fvhksss : integer;
begin
  gocznmodt : entity work.tkb
    port map (sbnef => fvhksss, gmrhpmq => usqjsprdip, qa => gyvmism);
  gjcpgj : entity work.dr
    port map (wtoet => fxhvwoqbt, zgx => trbflab, icbhd => mvsgzfou);
  hdbwsdhjq : entity work.tbxeqal
    port map (ugq => abyeqyre, jacxyv => buukrvllxg, cstm => wq, awxcakxora => ew);
  
  -- Single-driven assignments
  wq <= TRUE;
  
  -- Multi-driven assignments
  jdepvpmyj <= jdepvpmyj;
  mvsgzfou <= mvsgzfou;
  jdepvpmyj <= jdepvpmyj;
end q;



-- Seed after: 6567585077098602953,12666732293717370003
