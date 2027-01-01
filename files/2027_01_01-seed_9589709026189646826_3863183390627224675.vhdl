-- Seed: 9589709026189646826,3863183390627224675

entity xdmkmvoh is
  port (gxnkohn : inout integer);
end xdmkmvoh;

architecture blkymabvqe of xdmkmvoh is
  
begin
  -- Single-driven assignments
  gxnkohn <= 16#0_E_2#;
end blkymabvqe;

entity me is
  port (lchcot : in time);
end me;

architecture i of me is
  signal dfu : integer;
  signal ryv : integer;
begin
  odemvibo : entity work.xdmkmvoh
    port map (gxnkohn => ryv);
  ibvhjxr : entity work.xdmkmvoh
    port map (gxnkohn => dfu);
end i;

library ieee;
use ieee.std_logic_1164.all;

entity xra is
  port (cvk : inout integer; iumisyz : out std_logic_vector(2 to 4); rymgqwp : buffer severity_level; p : buffer real);
end xra;

architecture rjwtuixxm of xra is
  signal dqxxlbeq : time;
begin
  xhlvp : entity work.me
    port map (lchcot => dqxxlbeq);
  dtua : entity work.xdmkmvoh
    port map (gxnkohn => cvk);
  
  -- Single-driven assignments
  dqxxlbeq <= 8#3# ns;
  rymgqwp <= ERROR;
  p <= 0_4_2_2.1_4;
  
  -- Multi-driven assignments
  iumisyz <= ('W', 'H', 'U');
  iumisyz <= iumisyz;
end rjwtuixxm;



-- Seed after: 7316622103366317738,3863183390627224675
