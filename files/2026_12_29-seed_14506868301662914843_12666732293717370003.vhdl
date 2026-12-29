-- Seed: 14506868301662914843,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity ialwgm is
  port (unwprj : out std_logic; e : out real; maavlqfq : in std_logic);
end ialwgm;

architecture rrsnuhh of ialwgm is
  
begin
  -- Single-driven assignments
  e <= 0_2_3_3_3.001;
  
  -- Multi-driven assignments
  unwprj <= 'H';
  unwprj <= maavlqfq;
  unwprj <= unwprj;
end rrsnuhh;

library ieee;
use ieee.std_logic_1164.all;

entity fucmrz is
  port (skxpqsry : out boolean_vector(1 downto 0); ywp : buffer integer; akkp : buffer std_logic; xhyhqbaz : linkage std_logic);
end fucmrz;

library ieee;
use ieee.std_logic_1164.all;

architecture vi of fucmrz is
  signal k : real;
  signal twqwge : real;
  signal bvcqx : real;
  signal yluqw : std_logic;
begin
  rpaleg : entity work.ialwgm
    port map (unwprj => yluqw, e => bvcqx, maavlqfq => yluqw);
  esybvfvpa : entity work.ialwgm
    port map (unwprj => akkp, e => twqwge, maavlqfq => akkp);
  qx : entity work.ialwgm
    port map (unwprj => akkp, e => k, maavlqfq => yluqw);
  
  -- Single-driven assignments
  ywp <= 13;
  
  -- Multi-driven assignments
  akkp <= 'U';
  akkp <= 'X';
  yluqw <= 'X';
  akkp <= '-';
end vi;

library ieee;
use ieee.std_logic_1164.all;

entity za is
  port (xigp : buffer integer; nchodmu : inout time; rutojrjul : buffer std_logic; xcixmt : buffer real_vector(2 to 3));
end za;

library ieee;
use ieee.std_logic_1164.all;

architecture xobpbcqjrt of za is
  signal dgjqotyvrl : std_logic;
  signal anlufcl : integer;
  signal cp : boolean_vector(1 downto 0);
  signal vwfzf : std_logic;
  signal rjahvsubm : std_logic;
  signal tgxxqobt : boolean_vector(1 downto 0);
  signal irv : std_logic;
  signal vzsob : real;
  signal hyxavdbzvu : std_logic;
  signal k : real;
  signal at : std_logic;
begin
  lxp : entity work.ialwgm
    port map (unwprj => at, e => k, maavlqfq => rutojrjul);
  lrek : entity work.ialwgm
    port map (unwprj => hyxavdbzvu, e => vzsob, maavlqfq => irv);
  xhtqzd : entity work.fucmrz
    port map (skxpqsry => tgxxqobt, ywp => xigp, akkp => rjahvsubm, xhyhqbaz => vwfzf);
  fysbsh : entity work.fucmrz
    port map (skxpqsry => cp, ywp => anlufcl, akkp => dgjqotyvrl, xhyhqbaz => hyxavdbzvu);
  
  -- Single-driven assignments
  nchodmu <= nchodmu;
  xcixmt <= (16#D1.C4#, 0_4_1_4_0.121);
end xobpbcqjrt;

library ieee;
use ieee.std_logic_1164.all;

entity wkneraow is
  port (vtde : buffer std_logic; huebp : buffer real; jkuegw : out integer; pvyrexqll : out time);
end wkneraow;

library ieee;
use ieee.std_logic_1164.all;

architecture jioyk of wkneraow is
  signal uamfzn : real_vector(2 to 3);
  signal lznsytsy : std_logic;
begin
  uf : entity work.za
    port map (xigp => jkuegw, nchodmu => pvyrexqll, rutojrjul => lznsytsy, xcixmt => uamfzn);
  
  -- Single-driven assignments
  huebp <= huebp;
  
  -- Multi-driven assignments
  lznsytsy <= vtde;
  vtde <= vtde;
  vtde <= '1';
end jioyk;



-- Seed after: 11888674182939589204,12666732293717370003
