-- Seed: 601621196991608999,9127757137519758991

entity zcfxpdmrii is
  port (vfd : inout boolean; frlaoxervl : linkage severity_level; ihfbtsxfeq : inout bit_vector(0 downto 2); gsueqhrkib : buffer real);
end zcfxpdmrii;

architecture e of zcfxpdmrii is
  
begin
  -- Single-driven assignments
  gsueqhrkib <= 2#0.01#;
  ihfbtsxfeq <= ihfbtsxfeq;
  vfd <= vfd;
end e;

entity umfmcbzi is
  port (rmipifo : buffer integer; fhtbfumga : buffer character; xjnbrj : inout time_vector(4 downto 1));
end umfmcbzi;

architecture qeqwzuf of umfmcbzi is
  signal albfhhk : real;
  signal scmyel : bit_vector(0 downto 2);
  signal dyaxf : severity_level;
  signal hggfrl : boolean;
  signal a : real;
  signal zyejighan : bit_vector(0 downto 2);
  signal djl : severity_level;
  signal mbkbxyoape : boolean;
begin
  xbzfk : entity work.zcfxpdmrii
    port map (vfd => mbkbxyoape, frlaoxervl => djl, ihfbtsxfeq => zyejighan, gsueqhrkib => a);
  fcjgyej : entity work.zcfxpdmrii
    port map (vfd => hggfrl, frlaoxervl => dyaxf, ihfbtsxfeq => scmyel, gsueqhrkib => albfhhk);
  
  -- Single-driven assignments
  rmipifo <= 0_2;
  fhtbfumga <= fhtbfumga;
  xjnbrj <= xjnbrj;
end qeqwzuf;



-- Seed after: 11386636969056724018,9127757137519758991
