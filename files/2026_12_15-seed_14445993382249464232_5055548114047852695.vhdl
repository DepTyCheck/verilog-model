-- Seed: 14445993382249464232,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity ryzhrxb is
  port (awbt : buffer time; kkx : in std_logic_vector(3 downto 3); ppzdk : out integer; bkurrs : inout time);
end ryzhrxb;

architecture ul of ryzhrxb is
  
begin
  -- Single-driven assignments
  awbt <= 8#20.32# ps;
end ul;

entity s is
  port (zzctp : inout real; m : buffer real; mojje : in integer; oke : linkage real);
end s;

library ieee;
use ieee.std_logic_1164.all;

architecture ljw of s is
  signal miuxfx : time;
  signal za : integer;
  signal htla : time;
  signal ad : time;
  signal ovn : integer;
  signal vzyhjdx : time;
  signal iwytalx : time;
  signal bkajgb : integer;
  signal xwb : time;
  signal octv : time;
  signal qrigiiyxtf : integer;
  signal sezqyvy : std_logic_vector(3 downto 3);
  signal korivqvol : time;
begin
  sjkz : entity work.ryzhrxb
    port map (awbt => korivqvol, kkx => sezqyvy, ppzdk => qrigiiyxtf, bkurrs => octv);
  eneexc : entity work.ryzhrxb
    port map (awbt => xwb, kkx => sezqyvy, ppzdk => bkajgb, bkurrs => iwytalx);
  lpaiox : entity work.ryzhrxb
    port map (awbt => vzyhjdx, kkx => sezqyvy, ppzdk => ovn, bkurrs => ad);
  mw : entity work.ryzhrxb
    port map (awbt => htla, kkx => sezqyvy, ppzdk => za, bkurrs => miuxfx);
  
  -- Single-driven assignments
  m <= 16#3_D_6_3_D.F6#;
end ljw;

library ieee;
use ieee.std_logic_1164.all;

entity rrdaqsqd is
  port (bsumxxfrsc : inout character; h : inout std_logic_vector(4 to 4));
end rrdaqsqd;

architecture wdtt of rrdaqsqd is
  signal idliij : time;
  signal uukujgd : integer;
  signal qc : time;
begin
  sun : entity work.ryzhrxb
    port map (awbt => qc, kkx => h, ppzdk => uukujgd, bkurrs => idliij);
  
  -- Single-driven assignments
  bsumxxfrsc <= 'w';
  
  -- Multi-driven assignments
  h <= h;
  h <= "1";
end wdtt;

entity lrxvcnwrp is
  port (hmwfztwx : buffer real; eqazhgqg : inout time; wol : buffer integer; xckblo : buffer time);
end lrxvcnwrp;

architecture zwefeluzw of lrxvcnwrp is
  signal mdkxej : real;
  signal dlhgaoeafr : real;
  signal xneki : real;
  signal kics : real;
  signal fqyeu : real;
begin
  bypcwf : entity work.s
    port map (zzctp => fqyeu, m => kics, mojje => wol, oke => xneki);
  zwx : entity work.s
    port map (zzctp => hmwfztwx, m => dlhgaoeafr, mojje => wol, oke => mdkxej);
end zwefeluzw;



-- Seed after: 9325731915601834869,5055548114047852695
