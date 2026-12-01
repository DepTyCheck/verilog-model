-- Seed: 18073027418054668915,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity bqedfcgn is
  port (wircltpgq : in std_logic; lfrlkd : in boolean; geqfodf : out bit_vector(3 downto 0));
end bqedfcgn;

architecture pk of bqedfcgn is
  
begin
  
end pk;

entity wmpqoxhi is
  port (ufg : linkage integer_vector(0 to 1); hyp : inout integer);
end wmpqoxhi;

architecture gmbwookqj of wmpqoxhi is
  
begin
  -- Single-driven assignments
  hyp <= 1;
end gmbwookqj;

library ieee;
use ieee.std_logic_1164.all;

entity jtmv is
  port (kyoummazli : linkage real; net : in std_logic; sfm : out real);
end jtmv;

library ieee;
use ieee.std_logic_1164.all;

architecture dvj of jtmv is
  signal kluj : integer;
  signal cv : integer_vector(0 to 1);
  signal tbhfdmgxh : integer;
  signal hdqbtrdry : integer_vector(0 to 1);
  signal ssxkyh : bit_vector(3 downto 0);
  signal xyc : boolean;
  signal rrrkimu : std_logic;
begin
  ay : entity work.bqedfcgn
    port map (wircltpgq => rrrkimu, lfrlkd => xyc, geqfodf => ssxkyh);
  dxtaktwjha : entity work.wmpqoxhi
    port map (ufg => hdqbtrdry, hyp => tbhfdmgxh);
  zmvbo : entity work.wmpqoxhi
    port map (ufg => cv, hyp => kluj);
  
  -- Multi-driven assignments
  rrrkimu <= '1';
  rrrkimu <= net;
end dvj;



-- Seed after: 3815494559900962726,11309814752796497745
