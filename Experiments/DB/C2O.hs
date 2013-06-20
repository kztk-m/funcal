{-# LANGUAGE NoMonomorphismRestriction #-}
module DB.C2O where 

import Language.FUnCAL

import Data.List
import Control.Monad 
import Util

                           
db = 
    (\ t157 ->
       (return . (!! 7)) =<< (gfixG 8 (\ t156 ->
                                         sequence
                                           [unionsG [(LConst "type") >: ((LConst "shipping") >: end),
                                                     (LConst "code") >: ((LString "200-777") >: end),
                                                     (LConst "info") >: ((LString "BiG office of Tokyo") >: end)],
                                            unionsG [(LConst "type") >: ((LConst "contractual") >: end),
                                                     (LConst "code") >: ((LString "100-888") >: end),
                                                     (LConst "info") >: ((LString "IPL of Tokyo") >: end)],
                                            unionsG [(LConst "name") >: ((LString "Tanaka") >: end),
                                                     (LConst "email") >: ((LString "tanaka@biglab") >: end),
                                                     (LConst "email") >: ((LString "tanaka@gmail") >: end),
                                                     (LConst "add") >: (return (t156 !! 0)),
                                                     (LConst "order") >: (return (t156 !! 4)),
                                                     (LConst "order") >: (return (t156 !! 5))],
                                            unionsG [(LConst "name") >: ((LString "Kato") >: end),
                                                     (LConst "email") >: ((LString "kato@biglab") >: end),
                                                     (LConst "add") >: (return (t156 !! 0)),
                                                     (LConst "add") >: (return (t156 !! 1)),
                                                     (LConst "order") >: (return (t156 !! 6))],
                                            unionsG [(LConst "date") >: ((LString "16/07/2008") >: end),
                                                     (LConst "no") >: ((LInt 1001) >: end),
                                                     (LConst "order_of") >: (return (t156 !! 2))],
                                            unionsG [(LConst "date") >: ((LString "16/10/2008") >: end),
                                                     (LConst "no") >: ((LInt 1002) >: end),
                                                     (LConst "order_of") >: (return (t156 !! 2))],
                                            unionsG [(LConst "date") >: ((LString "16/12/2008") >: end),
                                                     (LConst "no") >: ((LInt 1003) >: end),
                                                     (LConst "order_of") >: (return (t156 !! 3))],
                                            unionsG [(LConst "customer") >: (return (t156 !! 2)),
                                                     (LConst "customer") >: (return (t156 !! 3))]])))


query xdb = 
    (\ t140 ->
       (paraG (\ xL t137 ->
                 (\ xg t139 ->
                    if xL == (LConst "order") then
                      (paraG (\ xL t15 t17 ->
                                if xL == (LConst "customer_name") then
                                  (paraG (\ xnameL t6 t8 ->
                                            if xnameL == (LString "Tanaka") then
                                              (LConst "order") >: (xg [])
                                            else
                                              end)) t15
                                else
                                  end)) =<<
                        (xg [])
                    else
                      end) (\ t138 -> return t137))) =<<
         ((paraG (\ xL t131 t133 ->
                    if xL == (LConst "customer") then
                      (paraG (\ xL t122 ->
                                (\ xo t124 ->
                                   if xL == (LConst "order") then
                                     (paraG (\ xL t113 ->
                                               (\ xc t115 ->
                                                  if xL == (LConst "order_of") then
                                                    (paraG (\ xL t104 t106 ->
                                                              if xL == (LConst "date") then
                                                                (paraG (\ xL t95 t97 ->
                                                                          if xL == (LConst "no") then
                                                                            (paraG (\ xL t86 ->
                                                                                      (\ xa t88 ->
                                                                                         if xL == (LConst "add") then
                                                                                           (paraG (\ xL t77 t79 ->
                                                                                                     if xL == (LConst "name") then
                                                                                                       (paraG (\ xL t68 t70 ->
                                                                                                                 if xL == (LConst "code") then
                                                                                                                   (paraG (\ xL t59 t61 ->
                                                                                                                             if xL == (LConst "info") then
                                                                                                                               (paraG (\ xL t50 t52 ->
                                                                                                                                         if xL == (LConst "type") then
                                                                                                                                           (paraG (\ xL t41 t43 ->
                                                                                                                                                     if xL == (LConst "shipping") then
                                                                                                                                                       (LConst "order") >: (unionsG [(LConst "date") >: (return t104),
                                                                                                                                                                                     (LConst "no") >: (return t95),
                                                                                                                                                                                     (LConst "customer_name") >: (return t77),
                                                                                                                                                                                     (LConst "addr") >: (xa [])])
                                                                                                                                                     else
                                                                                                                                                       end)) t50
                                                                                                                                         else
                                                                                                                                           end)) =<<
                                                                                                                                 (xa [])
                                                                                                                             else
                                                                                                                               end)) =<<
                                                                                                                     (xa [])
                                                                                                                 else
                                                                                                                   end)) =<<
                                                                                                         (xa [])
                                                                                                     else
                                                                                                       end)) =<<
                                                                                             (xc [])
                                                                                         else
                                                                                           end) (\ t87 ->
                                                                                                   return t86))) =<<
                                                                              (xc [])
                                                                          else
                                                                            end)) =<<
                                                                  (xo [])
                                                              else
                                                                end)) =<<
                                                      (xo [])
                                                  else
                                                    end) (\ t114 -> return t113))) =<<
                                       (xo [])
                                   else
                                     end) (\ t123 -> return t122))) t131
                    else
                      end)) =<<
            (xdb t140)))


query2 xdb =
    (\ t140 ->
       (paraG (\ xL t137 ->
                 (\ xg t139 ->
                    if xL == (LConst "order") then
                      (paraG (\ xL t15 t17 ->
                                if xL == (LConst "customer_name") then
                                  (paraG (\ xnameL t6 t8 ->
                                            if xnameL == (LString "Tanaka") then
                                              (LConst "order") >: (xg =<< (return []))
                                            else
                                              end)) t15
                                else
                                  end)) =<< (xg =<< (return []))
                    else
                      end) (\ t138 -> return t137))) =<< ((paraG (\ xL t131 t133 ->
                                                                    if xL == (LConst "customer") then
                                                                      (paraG (\ xL t122 ->
                                                                                (\ xo t124 ->
                                                                                   if xL == (LConst "order") then
                                                                                     (paraG (\ xL t113 ->
                                                                                               (\ xc t115 ->
                                                                                                  if xL == (LConst "order_of") then
                                                                                                    (paraG (\ xL t104 t106 ->
                                                                                                              if xL == (LConst "date") then
                                                                                                                (paraG (\ xL t95 t97 ->
                                                                                                                          if xL == (LConst "no") then
                                                                                                                            (paraG (\ xL t86 ->
                                                                                                                                      (\ xa t88 ->
                                                                                                                                         if xL == (LConst "add") then
                                                                                                                                           (paraG (\ xL t77 t79 ->
                                                                                                                                                     if xL == (LConst "name") then
                                                                                                                                                       (paraG (\ xL t68 t70 ->
                                                                                                                                                                 if xL == (LConst "code") then
                                                                                                                                                                   (paraG (\ xL t59 t61 ->
                                                                                                                                                                             if xL == (LConst "info") then
                                                                                                                                                                               (paraG (\ xL t50 t52 ->
                                                                                                                                                                                         if xL == (LConst "type") then
                                                                                                                                                                                           (paraG (\ xL t41 t43 ->
                                                                                                                                                                                                     if xL == (LConst "shipping") then
                                                                                                                                                                                                       (LConst "order") >: (unionsG [(LConst "date") >: (return t104),
                                                                                                                                                                                                                                     (LConst "no") >: (return t95),
                                                                                                                                                                                                                                     (LConst "customer_name") >: (return t77),
                                                                                                                                                                                                                                     (LConst "addr") >: (xa =<< (return []))])
                                                                                                                                                                                                     else
                                                                                                                                                                                                       end)) t50
                                                                                                                                                                                         else
                                                                                                                                                                                           end)) =<< (xa =<< (return []))
                                                                                                                                                                             else
                                                                                                                                                                               end)) =<< (xa =<< (return []))
                                                                                                                                                                 else
                                                                                                                                                                   end)) =<< (xa =<< (return []))
                                                                                                                                                     else
                                                                                                                                                       end)) =<< (xc =<< (return []))
                                                                                                                                         else
                                                                                                                                           end) (\ t87 ->
                                                                                                                                                   return t86))) =<< (xc =<< (return []))
                                                                                                                          else
                                                                                                                            end)) =<< (xo =<< (return []))
                                                                                                              else
                                                                                                                end)) =<< (xo =<< (return []))
                                                                                                  else
                                                                                                    end) (\ t114 ->
                                                                                                            return t113))) =<< (xo =<< (return []))
                                                                                   else
                                                                                     end) (\ t123 ->
                                                                                             return t122))) t131
                                                                    else
                                                                      end)) =<< (xdb t140)))
