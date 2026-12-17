-- Seed: 15332503314352578518,14000770986744136287

entity zlitfm is
  port (fgmzb : linkage time; vujpxgb : out integer; rrq : out real; qp : inout real);
end zlitfm;

architecture ercdxq of zlitfm is
  
begin
  -- Single-driven assignments
  qp <= qp;
  rrq <= rrq;
  vujpxgb <= vujpxgb;
end ercdxq;

entity mgzotufjkc is
  port (lrrmsrgnv : buffer time_vector(4 to 0); ilnpuidp : in bit; vyechz : inout boolean_vector(1 to 1));
end mgzotufjkc;

architecture za of mgzotufjkc is
  signal h : real;
  signal lxrzyvywas : real;
  signal vhwzfqnr : integer;
  signal yick : time;
  signal phnutxnv : real;
  signal vklxjtyh : real;
  signal w : integer;
  signal hq : time;
begin
  q : entity work.zlitfm
    port map (fgmzb => hq, vujpxgb => w, rrq => vklxjtyh, qp => phnutxnv);
  qtefx : entity work.zlitfm
    port map (fgmzb => yick, vujpxgb => vhwzfqnr, rrq => lxrzyvywas, qp => h);
end za;

library ieee;
use ieee.std_logic_1164.all;

entity pyvyjqna is
  port (w : linkage severity_level; i : out std_logic_vector(3 downto 0); pxwymxcyv : inout integer);
end pyvyjqna;

architecture j of pyvyjqna is
  signal iukrnqb : boolean_vector(1 to 1);
  signal dycrgzck : bit;
  signal sis : time_vector(4 to 0);
begin
  o : entity work.mgzotufjkc
    port map (lrrmsrgnv => sis, ilnpuidp => dycrgzck, vyechz => iukrnqb);
  
  -- Single-driven assignments
  pxwymxcyv <= 16#F035#;
  dycrgzck <= dycrgzck;
  
  -- Multi-driven assignments
  i <= i;
end j;



-- Seed after: 12095097684578391071,14000770986744136287
