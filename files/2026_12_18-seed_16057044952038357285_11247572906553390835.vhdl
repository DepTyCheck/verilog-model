-- Seed: 16057044952038357285,11247572906553390835

entity b is
  port (gzmcnn : inout integer_vector(2 to 1); ixdclxxre : out integer; vytw : out integer; vcivxi : buffer time);
end b;

architecture iaym of b is
  
begin
  -- Single-driven assignments
  vytw <= vytw;
  vcivxi <= vcivxi;
  gzmcnn <= gzmcnn;
end iaym;

entity zhgfnwqtfr is
  port (mfevjfnul : in time_vector(0 to 4));
end zhgfnwqtfr;

architecture gaqwu of zhgfnwqtfr is
  signal auh : time;
  signal dvqhjcnypz : integer;
  signal rarwxmuf : integer;
  signal mvppw : integer_vector(2 to 1);
begin
  dw : entity work.b
    port map (gzmcnn => mvppw, ixdclxxre => rarwxmuf, vytw => dvqhjcnypz, vcivxi => auh);
end gaqwu;

library ieee;
use ieee.std_logic_1164.all;

entity cvubwwqt is
  port (blhdw : out severity_level; cfjtcaqm : buffer std_logic_vector(2 to 0); szwrel : linkage boolean);
end cvubwwqt;

architecture yrbklxf of cvubwwqt is
  signal duybyrwd : time_vector(0 to 4);
  signal ulqkrake : time;
  signal ovsfukup : integer;
  signal wldznht : integer;
  signal o : integer_vector(2 to 1);
  signal kcch : time;
  signal tlf : integer;
  signal kjcnkcsw : integer;
  signal rbcngna : integer_vector(2 to 1);
  signal wxiiwwynxt : time;
  signal rduuzstq : integer;
  signal kurbj : integer;
  signal oww : integer_vector(2 to 1);
begin
  cp : entity work.b
    port map (gzmcnn => oww, ixdclxxre => kurbj, vytw => rduuzstq, vcivxi => wxiiwwynxt);
  ab : entity work.b
    port map (gzmcnn => rbcngna, ixdclxxre => kjcnkcsw, vytw => tlf, vcivxi => kcch);
  fuuhpno : entity work.b
    port map (gzmcnn => o, ixdclxxre => wldznht, vytw => ovsfukup, vcivxi => ulqkrake);
  cfekvnj : entity work.zhgfnwqtfr
    port map (mfevjfnul => duybyrwd);
  
  -- Multi-driven assignments
  cfjtcaqm <= cfjtcaqm;
  cfjtcaqm <= cfjtcaqm;
  cfjtcaqm <= (others => '0');
  cfjtcaqm <= cfjtcaqm;
end yrbklxf;



-- Seed after: 14043592383264182668,11247572906553390835
