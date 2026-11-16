{-#LANGUAGE GADTs #-}
{-# OPTIONS_GHC -fno-warn-tabs #-}

module FS where 

import Prelude

-- Nombre: José Gabriel Erramuspe Rodríguez
-- Número: 353422

-- Nombre: Damián Agustín Torres Aramburu
-- Número: 371643

---------
--DATAS--
---------

type Nombre = String 

data Ext where { Txt::Ext ; Mp3::Ext ; Jar::Ext ; Doc::Ext ; Hs::Ext }
  deriving (Eq, Show)


data FS where {  A :: (Nombre,Ext) -> FS;
                 C :: Nombre -> [FS] -> FS }
  deriving (Eq, Show)
	
  
--------------
--EJERCICIOS--
--------------

-- 1
cjazz :: FS 
cjazz = C "jazz" [A ("mumbles", Mp3)]

crock :: FS 
crock = C "rock" [ A ("clones", Mp3), A ("bajan", Mp3), A ("clara", Mp3)]

cmusica :: FS
cmusica = C "musica" [cjazz, crock, A ("clara", Mp3)]

cort :: FS
cort = C "ort" [cobls, A ("notas",Txt)]

cobls :: FS
cobls = C "obls" [A ("p2",Txt),A ("p2",Jar), A ("fc",Hs)]

csys :: FS
csys = C "sys" [A ("sys",Txt), C "sys" []]

craiz :: FS
craiz = C "raíz" [cmusica, A ("notas",Txt), cort, csys]

----
-- 2
nombre :: FS -> Nombre
nombre = \t -> case t of {
  C nom l -> nom;
  A (nom,ext) -> nom ++ (extension ext);
}

extension :: Ext -> String
extension = \e -> case e of {
  Txt -> ".txt";
  Mp3 -> ".mp3";
  Jar -> ".jar";
  Doc -> ".doc";
  Hs -> ".hs";
}
----
-- 3
contenido :: FS -> [Nombre]
contenido = \t -> case t of {
  C nom l -> case l of {
    [] -> [];
    f:fs -> (nombre f):(contenido (C nom fs))
  };
  A (nom,ext) -> error "no es una carpeta"
}
----
-- 4
cantA :: FS -> Int 
cantA = \t -> case t of {
  C nom l -> case l of {
    [] -> 0;
    f:fs -> case f of {
      A (nom1,ext1) -> cantA (C nom fs) + 1;
      C nom2 l2 -> cantA (C nom2 l2) + cantA (C nom fs)
    }
  };
  A (nom,ext) -> 1
}
----
-- 5
pertenece :: Nombre -> FS -> Bool 
pertenece = \n t -> case t of {
  C nom l -> case n==nom of {
    True -> True;
    False -> case l of {
      [] -> False;
      f:fs -> case f of {
        A (nom2,ext) -> n==nom2 || pertenece n (C nom fs);
        C nom2 l2 -> n==nom2 || pertenece n (C nom2 l2) || pertenece n (C nom fs)
      }
    }
  };
  A (nom,ext) -> n==nom
}
----
-- 6
valido :: FS -> Bool
valido = \t -> case t of {
  C nom l -> case l of {
    [] -> True;
    f:fs -> case f of {
      C nom2 l2 -> noEsta (nombre f) fs && valido (C nom fs) && valido (C nom2 l2);
      A (nom2, ext2) -> (noEsta (nombre f) fs) && (valido (C nom fs))
    }
  };
  A (nom, ext) -> True
}

noEsta :: Nombre -> [FS] -> Bool
noEsta = \n l -> case l of {
  [] -> True;
  s:ss -> ((nombre s)/=n) && (noEsta n ss) 
}
----
-- 7
archivosExt :: Ext -> FS -> [Nombre]
archivosExt = \e t -> case t of {
  A (nom,ext) -> case ext==e of {
    True -> [nom];
    False -> []
  };
  C nom l -> case l of {
    [] -> [];
    f:fs -> case f of {
      A (nom2, ext2) -> case ext2==e of {
        True -> nom2:(archivosExt e (C nom fs));
        False -> (archivosExt e (C nom fs))
      };
      C nom2 l2 -> (archivosExt e (C nom fs)) ++ (archivosExt e (C nom2 l2))
    }
  }
}
---- C n2 (cambiarNom n1 n2 f):fs
-- 8
cambiarNom :: Nombre -> Nombre -> FS -> FS 
cambiarNom = \n1 n2 t -> case t of {
  A (nom, ext) -> case nom == n1 of {
    True -> A (n2, ext);
    False -> A (nom, ext)
  };
  C nom l -> case nom == n1 of {
    True -> case l of {
      [] -> C n2 [];
      f:fs -> case cambiarNom n1 n2 (C n2 fs) of {
        C n2 l2 -> C n2 ((cambiarNom n1 n2 f):l2)
      }
    };
    False -> case l of {
      [] -> C nom [];
      f:fs -> case cambiarNom n1 n2 (C nom fs) of {
        C nom l2 -> C nom ((cambiarNom n1 n2 f):l2)
      }
    }
  }
}		
----
-- 9
nivelesC :: FS -> Int
nivelesC = \t -> case t of {
  A (nom,ext) -> 0;
  C nom l -> case l of {
    [] -> 1;
    f:fs -> case f of {
      A (nom,ext) -> nivelesC (C nom fs);
      C nom2 l2 -> max (1 + nivelesC (C nom2 l2)) (nivelesC (C nom fs))
    }
  }
}	
----
-- 10
borrar :: Nombre -> FS -> FS 
borrar = \n t -> case t of {
  A (nom, ext) -> A (nom, ext);
  C nom l -> case l of {
    [] -> C nom l;
    f:fs -> case f of {
      A (nom2, ext2) -> case n==nom2 of {
        True -> borrar n (C nom fs);
        False -> case borrar n (C nom fs) of {
          C nom l2 -> C nom (f:l2)
        }
      };
      C nom2 l2 -> case n==nom2 of {
        True -> borrar n (C nom fs);
        False -> case borrar n (C nom fs) of {
          C nom l3 -> C nom ((borrar n (C nom2 l2)):l3)
        }
      }
    }
  }
}
----
-- 11
ordenar :: FS-> FS
ordenar = undefined

-------
--FIN--
-------
