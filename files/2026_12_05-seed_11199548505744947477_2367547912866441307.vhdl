-- Seed: 11199548505744947477,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity dcfmo is
  port (c : in time; fuyqknemje : buffer real_vector(2 downto 2); o : inout std_logic_vector(4 downto 4); dysxqxatyp : in integer);
end dcfmo;

architecture rqzbyswj of dcfmo is
  
begin
  -- Single-driven assignments
  fuyqknemje <= (others => 8#23735.7_1_4#);
  
  -- Multi-driven assignments
  o <= o;
  o <= (others => 'Z');
end rqzbyswj;

entity ggkt is
  port (iptzds : out integer; zfhyxit : inout real_vector(3 downto 4));
end ggkt;

library ieee;
use ieee.std_logic_1164.all;

architecture hmwjwfrhm of ggkt is
  signal tixft : std_logic_vector(4 downto 4);
  signal tuafdnvnsq : real_vector(2 downto 2);
  signal ddxuldxp : time;
  signal vlgfblmfwx : integer;
  signal zizymnz : std_logic_vector(4 downto 4);
  signal a : real_vector(2 downto 2);
  signal ogj : real_vector(2 downto 2);
  signal dqp : time;
  signal uekbggrib : integer;
  signal zxekmoh : std_logic_vector(4 downto 4);
  signal qz : real_vector(2 downto 2);
  signal hsdjqvtw : time;
begin
  rpy : entity work.dcfmo
    port map (c => hsdjqvtw, fuyqknemje => qz, o => zxekmoh, dysxqxatyp => uekbggrib);
  cdeh : entity work.dcfmo
    port map (c => dqp, fuyqknemje => ogj, o => zxekmoh, dysxqxatyp => iptzds);
  gk : entity work.dcfmo
    port map (c => hsdjqvtw, fuyqknemje => a, o => zizymnz, dysxqxatyp => vlgfblmfwx);
  oxsshkuzz : entity work.dcfmo
    port map (c => ddxuldxp, fuyqknemje => tuafdnvnsq, o => tixft, dysxqxatyp => iptzds);
  
  -- Single-driven assignments
  zfhyxit <= (others => 0.0);
  iptzds <= 2#1_1_1_1#;
  vlgfblmfwx <= 2#01#;
end hmwjwfrhm;

library ieee;
use ieee.std_logic_1164.all;

entity fyynxe is
  port (nfwbbhmxx : inout std_logic; afwijnxay : buffer time);
end fyynxe;

library ieee;
use ieee.std_logic_1164.all;

architecture eogxcxuxy of fyynxe is
  signal ls : real_vector(2 downto 2);
  signal woamam : integer;
  signal duvechwrp : std_logic_vector(4 downto 4);
  signal xggvxy : real_vector(2 downto 2);
begin
  jkgmympxj : entity work.dcfmo
    port map (c => afwijnxay, fuyqknemje => xggvxy, o => duvechwrp, dysxqxatyp => woamam);
  ckgpzro : entity work.dcfmo
    port map (c => afwijnxay, fuyqknemje => ls, o => duvechwrp, dysxqxatyp => woamam);
  
  -- Single-driven assignments
  afwijnxay <= 1_2_1_2.3_3 ms;
  woamam <= 16#B#;
  
  -- Multi-driven assignments
  duvechwrp <= "H";
  duvechwrp <= (others => '0');
  duvechwrp <= (others => 'H');
  duvechwrp <= (others => 'X');
end eogxcxuxy;



-- Seed after: 10213302678543266814,2367547912866441307
