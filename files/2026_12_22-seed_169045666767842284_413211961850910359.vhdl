-- Seed: 169045666767842284,413211961850910359

entity zifsc is
  port (jufny : buffer integer; hytrhwuwj : inout integer);
end zifsc;

architecture x of zifsc is
  
begin
  -- Single-driven assignments
  jufny <= 16#E#;
  hytrhwuwj <= 8#3_2_2_1#;
end x;

entity gocxwxia is
  port (v : buffer integer; jwaeaauz : out time);
end gocxwxia;

architecture pma of gocxwxia is
  signal cltk : integer;
  signal yifbmfle : integer;
  signal gjubjk : integer;
  signal tvwcmaos : integer;
  signal bzsie : integer;
begin
  qwwkxfjvd : entity work.zifsc
    port map (jufny => bzsie, hytrhwuwj => tvwcmaos);
  hqirr : entity work.zifsc
    port map (jufny => gjubjk, hytrhwuwj => yifbmfle);
  nquwumoksy : entity work.zifsc
    port map (jufny => cltk, hytrhwuwj => v);
end pma;



-- Seed after: 5888394713041785796,413211961850910359
